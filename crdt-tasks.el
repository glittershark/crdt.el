;;; crdt-tasks.el --- Let other programs use the TODOs in shared Org files  -*- lexical-binding: t; -*-

;; This file is part of a fork of crdt.el, see README.org.

;;; Commentary:

;; A server can offer the TODOs in its Org files on a Unix socket, for programs
;; which want to show a list of them, and maybe check some off. They don't have to
;; know anything about Org or CRDTs: Org itself changes a copy of the text, and the
;; difference is applied as an ordinary edit, like when importing a file.
;;
;; Every request and every reply is a JSON object on a line of its own. See
;; README.org for what's in them.
;;
;; A task is identified by the CRDT ID of its heading's last star, so it stays the
;; same when the heading is edited or moves because of other edits, and nothing has
;; to be added to the file.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'crdt)
(require 'crdt-org-merge)

(declare-function org-add-log-note "org")
(declare-function org-back-to-heading "org")
(declare-function org-end-of-subtree "org")
(declare-function org-mode "org")
(declare-function org-todo "org")
(declare-function crdt-durable--buffers "crdt-durable")
(declare-function crdt-durable--change-text "crdt-durable")
(declare-function crdt-durable--flush "crdt-durable")
(declare-function crdt-durable--org-p "crdt-durable")
(defvar org-auto-align-tags)
(defvar org-complex-heading-regexp)
(defvar org-done-keywords)
(defvar org-element-use-cache)
(defvar org-log-done)
(defvar org-log-note-how)
(defvar org-log-setup)
(defvar org-mode-hook)
(defvar org-todo-keywords)
(defvar org-todo-keywords-1)
(defvar org-todo-repeat-to-state)

(defcustom crdt-tasks-todo-keywords '((sequence "TODO" "|" "DONE"))
  "TODO keywords of tasks, in the format of `org-todo-keywords'.
Files can have their own. Doesn't affect anything else, so this can also be used
to treat a keyword as not done for other programs."
  :type '(repeat sexp)
  :group 'crdt)

(defcustom crdt-tasks-done-days 7
  "For how many days to list a task after it was closed."
  :type 'number
  :group 'crdt)

(defcustom crdt-tasks-heading "tasks"
  "Title of the top level heading which new tasks are put below.
They're put at the end of files which don't have one."
  :type 'string
  :group 'crdt)

(defconst crdt-tasks--max-request 100000
  "Close the connection if a request is longer than this.")

;;; Reading

(defun crdt-tasks--without-cookies (title)
  "Return TITLE without statistics like [1/2] or [50%]."
  (string-trim (replace-regexp-in-string "[ \t]*\\[[0-9]*\\(?:%\\|/[0-9]*\\)\\]" "" title)))

(defun crdt-tasks--text ()
  "Return the text of the current buffer, with CRDT IDs."
  (save-restriction
    (widen)
    (buffer-substring (point-min) (point-max))))

(defun crdt-tasks--keywords (text)
  "Return (TODO-KEYWORDS . DONE-KEYWORDS) for the Org file TEXT."
  (let ((crdt-org-merge-todo-keywords nil))
    (cl-letf (((default-value 'org-todo-keywords) crdt-tasks-todo-keywords))
      (crdt-org-merge--keywords text))))

(defun crdt-tasks--file-tags (text)
  "Return the tags which all headings in the Org file TEXT have."
  (let ((case-fold-search t) (start 0) tags)
    (while (string-match "^#\\+filetags:\\(.*\\)$" text start)
      (setq start (match-end 0)
            tags (append tags (split-string (substring-no-properties (match-string 1 text))
                                            "[: \t]+" t))))
    tags))

(defun crdt-tasks--hash (&rest strings)
  (substring (secure-hash 'sha256 (encode-coding-string (string-join strings "\0")
                                                        'utf-8-unix))
             0 20))

(defun crdt-tasks--date (timestamp)
  "Convert an Org TIMESTAMP to YYYY-MM-DD, or YYYY-MM-DDTHH:MM if it has a time."
  (when (and timestamp
             (string-match (concat "\\`[[<]\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)"
                                   "\\(?:[^]>0-9\n]* \\([0-9]\\{1,2\\}\\):\\([0-9]\\{2\\}\\)\\)?")
                           timestamp))
    (let ((date (match-string 1 timestamp)) (hour (match-string 2 timestamp)))
      (if hour
          (format "%sT%02d:%s" date (string-to-number hour) (match-string 3 timestamp))
        date))))

(defun crdt-tasks--parse (text)
  "Return the tasks in TEXT, which has CRDT IDs, as a list of plists."
  (cl-remove-if-not (lambda (heading) (plist-get heading :state))
                    (crdt-tasks--headings text)))

(defun crdt-tasks--headings (text)
  "Return all headings in TEXT, which has CRDT IDs, as a list of plists."
  (let* ((keywords (crdt-tasks--keywords text))
         (parsed (crdt-org-merge--parse text))
         (file-tags (crdt-tasks--file-tags text))
         ;; (LEVEL TITLE TAGS), closest first. The tags include inherited ones.
         ancestors headings)
    (unwind-protect
        (dolist (node (cdr parsed))
          (let ((level (crdt-org-merge--level node)))
            (when (> level 0)
              (while (and ancestors (>= (caar ancestors) level)) (pop ancestors))
              (let* ((headline (crdt-org-merge--headline node))
                     (parts (crdt-org-merge--parse-headline headline keywords))
                     (title (plist-get parts :title))
                     (state (plist-get parts :todo))
                     (tags (delete-dups
                            (append (if ancestors (nth 2 (car ancestors)) file-tags)
                                    (plist-get parts :tags) nil)))
                     (id (crdt-org-merge--id node)))
                (when id
                  (let* ((section (crdt-org-merge--parse-section
                                   (crdt-org-merge--section node)))
                         (planning (plist-get section :planning))
                         (kind (cl-find-if (lambda (kind) (assoc kind planning))
                                           '("DEADLINE" "SCHEDULED"))))
                    (push (list :id (crdt-tasks--hash id)
                                :version (crdt-tasks--hash
                                          headline (plist-get section :planning-text))
                                :level level :title title :state state
                                :done (and (member state (cdr keywords)) t)
                                :parents (reverse (mapcar #'cadr ancestors))
                                :tags tags
                                :due-kind kind
                                :due (crdt-tasks--date (cdr (assoc kind planning)))
                                :closed (crdt-tasks--date (cdr (assoc "CLOSED" planning))))
                          headings)))
                (push (list level (crdt-tasks--without-cookies title) tags)
                      ancestors)))))
      (kill-buffer (car parsed)))
    (nreverse headings)))

(defun crdt-tasks--top-headings (text)
  "Return the top level headings in TEXT which have a title."
  (cl-remove-if-not (lambda (heading)
                      (and (= (plist-get heading :level) 1)
                           (not (string-empty-p (crdt-tasks--without-cookies
                                                 (plist-get heading :title))))))
                    (crdt-tasks--headings text)))

(defun crdt-tasks--listed-p (task)
  "Whether to tell other programs about TASK."
  (or (not (plist-get task :done))
      (let ((closed (plist-get task :closed)))
        (and closed
             ;; these sort like the dates they stand for
             (not (string< closed
                           (format-time-string
                            "%FT%H:%M"
                            (time-subtract nil (* crdt-tasks-done-days 24 60 60)))))))))

(defun crdt-tasks--buffers (session)
  "Return the Org buffers of SESSION."
  (cl-remove-if-not (lambda (buffer) (with-current-buffer buffer (crdt-durable--org-p)))
                    (crdt-durable--buffers session)))

(defun crdt-tasks--list (session)
  "Return all tasks in SESSION, for `json-serialize'."
  (vconcat
   (mapcar
    (lambda (buffer)
      (with-current-buffer buffer
        `(:file ,(substring-no-properties crdt--buffer-network-name)
          :headings
          ,(vconcat
            (mapcar
             (lambda (heading)
               `(:title ,(crdt-tasks--without-cookies (plist-get heading :title))
                 :tags ,(vconcat (plist-get heading :tags))))
             (crdt-tasks--top-headings (crdt-tasks--text))))
          :tasks
          ,(vconcat
            (mapcar
             (lambda (task)
               `(:id ,(plist-get task :id)
                 :version ,(plist-get task :version)
                 :title ,(plist-get task :title)
                 :state ,(plist-get task :state)
                 :done ,(or (plist-get task :done) :false)
                 :parents ,(vconcat (plist-get task :parents))
                 :tags ,(vconcat (plist-get task :tags))
                 :due ,(or (plist-get task :due) :null)
                 :closed ,(or (plist-get task :closed) :null)))
             (cl-remove-if-not #'crdt-tasks--listed-p
                               (crdt-tasks--parse (crdt-tasks--text))))))))
    (sort (crdt-tasks--buffers session)
          (lambda (a b)
            (string< (buffer-local-value 'crdt--buffer-network-name a)
                     (buffer-local-value 'crdt--buffer-network-name b)))))))

;;; Changing

(defun crdt-tasks--one-line (title)
  "Return TITLE, which has to fit into a heading."
  (let ((title (and (stringp title)
                    (string-trim (replace-regexp-in-string "[[:space:]\n\r\v\f[:cntrl:]]+"
                                                           " " title)))))
    (when (or (null title) (string-empty-p title))
      (user-error "A task needs a title"))
    title))

(defun crdt-tasks--timestamp (due &optional old)
  "Return an Org timestamp for DUE, in the format of `crdt-tasks--date'.
Keep the repeater and the warning period of the timestamp OLD."
  (unless (and (stringp due)
               (string-match (concat "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)"
                                     "\\(?:T\\([0-9]\\{2\\}:[0-9]\\{2\\}\\)\\)?\\'")
                             due))
    (user-error "Not a date: %s" due))
  (let* ((clock (match-string 4 due))
         (time (encode-time (list 0 0 12
                                  (string-to-number (match-string 3 due))
                                  (string-to-number (match-string 2 due))
                                  (string-to-number (match-string 1 due))
                                  nil -1 nil)))
         (system-time-locale "C"))
    (unless (string-prefix-p (format-time-string "%F" time) due)
      (user-error "Not a date: %s" due))
    (concat "<" (format-time-string "%F %a" time)
            (and clock (concat " " clock))
            (and old
                 (mapconcat (lambda (word) (concat " " word))
                            (cl-remove-if-not
                             (lambda (word)
                               (string-match-p "\\`\\(?:[.+]?\\+\\|--?\\)[0-9]+[hdwmy]" word))
                             (split-string (substring old 1 -1)))
                            ""))
            ">")))

(defmacro crdt-tasks--with-org (text &rest body)
  "Evaluate BODY in an Org buffer containing TEXT, and return what it becomes."
  (declare (indent 1) (debug (form def-body)))
  `(crdt-tasks--call-with-org ,text (lambda () ,@body)))

(defun crdt-tasks--call-with-org (text function)
  "Call FUNCTION in an Org buffer containing TEXT, and return what it becomes."
  (require 'org)
  (let ((buffer (generate-new-buffer " *crdt-tasks*")))
    (unwind-protect
        (save-window-excursion
          (with-current-buffer buffer
            (insert (substring-no-properties text))
            (let ((org-todo-keywords crdt-tasks-todo-keywords)
                  (org-element-use-cache nil)
                  (org-log-done 'time)
                  ;; everybody may have them in a different column
                  (org-auto-align-tags nil)
                  (org-mode-hook nil)
                  (text-mode-hook nil)
                  (inhibit-message t))
              ;; there's nobody to answer
              (cl-letf (((symbol-function 'y-or-n-p) #'always)
                        ((symbol-function 'yes-or-no-p) #'always))
                (org-mode)
                (goto-char (point-min))
                (funcall function)))
            (with-current-buffer buffer
              (buffer-substring-no-properties (point-min) (point-max)))))
      (kill-buffer buffer))))

(defun crdt-tasks--set-title (title)
  "Change the title of the heading at point to TITLE."
  (org-back-to-heading t)
  (let ((case-fold-search nil))
    (looking-at org-complex-heading-regexp))
  (if (match-beginning 4)
      (replace-match title t t nil 4)
    (goto-char (or (match-end 3) (match-end 2)))
    (delete-horizontal-space)
    (insert " " title)
    (when (looking-at ":") (insert " "))))

(defun crdt-tasks--set-due (kind due)
  "Set the date of type KIND of the heading at point to DUE, or remove it if nil."
  (org-back-to-heading t)
  (forward-line)
  (unless (bolp) (insert "\n"))
  (let* ((case-fold-search nil)
         (planning (looking-at-p "[ \t]*\\(?:SCHEDULED\\|DEADLINE\\|CLOSED\\):"))
         (regexp (concat kind ":[ \t]*\\(" crdt-org-merge--timestamp "\\)")))
    (cond
     ((and planning (re-search-forward regexp (line-end-position) t))
      (if due
          (let ((new (save-match-data (crdt-tasks--timestamp due (match-string 1)))))
            (replace-match new t t nil 1))
        (delete-region (match-beginning 0) (match-end 0))
        (if (string-blank-p (buffer-substring (line-beginning-position) (line-end-position)))
            (delete-region (line-beginning-position) (min (point-max) (1+ (line-end-position))))
          (just-one-space)
          (when (looking-at "$") (delete-horizontal-space))
          (beginning-of-line)
          (when (looking-at " ") (delete-char 1)))))
     (due
      (let ((text (concat kind ": " (crdt-tasks--timestamp due))))
        (if planning
            (progn (back-to-indentation) (insert text " "))
          (insert text "\n")))))))

(defun crdt-tasks--set-done (done)
  "Mark the heading at point as done if DONE is non-nil, and as not done otherwise.
Org moves the date of a repeating task instead."
  (org-back-to-heading t)
  (let* ((open (cl-set-difference org-todo-keywords-1 org-done-keywords :test #'equal))
         (pick (lambda (preferred keywords)
                 (if (member preferred keywords) preferred (car keywords))))
         (org-todo-repeat-to-state (funcall pick "TODO" open)))
    (setq org-log-setup nil)
    (unwind-protect
        (progn
          (org-todo (if done (funcall pick "DONE" org-done-keywords)
                      (funcall pick "TODO" open)))
          (when org-log-setup
            ;; Normally happens after the command. Only write down the time, even if
            ;; the file asks for a note.
            (setq org-log-note-how 'time)
            (save-current-buffer (org-add-log-note))))
      (remove-hook 'post-command-hook 'org-add-log-note)
      (setq org-log-setup nil))))

(defun crdt-tasks--find-buffer (session file)
  "Return the buffer of SESSION which is shared as FILE."
  (or (cl-find file (crdt-tasks--buffers session)
               :key (lambda (buffer) (buffer-local-value 'crdt--buffer-network-name buffer))
               :test #'equal)
      (user-error "There's no file called %s" file)))

(defun crdt-tasks--replace-text (old new)
  "Change the current buffer's text from OLD to NEW, and make sure it's on disk."
  ;; Org doesn't wait for anything, but an edit would be lost if it did
  (unless (string= old (crdt-tasks--text))
    (error "The file changed in the meantime"))
  (crdt-durable--change-text new)
  (crdt-durable--flush))

(defun crdt-tasks--update (session request)
  "Change a task in SESSION as described by REQUEST, a hash table."
  (with-current-buffer (crdt-tasks--find-buffer session (gethash "file" request))
    (let* ((text (crdt-tasks--text))
           (task (cl-find (gethash "id" request) (crdt-tasks--parse text)
                          :key (lambda (task) (plist-get task :id)) :test #'equal))
           (title (gethash "title" request))
           (due (gethash "due" request 'same))
           (done (gethash "done" request 'same)))
      (unless task (user-error "This task doesn't exist any more"))
      ;; Otherwise, checking off a repeating task twice would skip a date
      (unless (equal (gethash "version" request) (plist-get task :version))
        (user-error "This task was changed in the meantime"))
      (crdt-tasks--replace-text
       text
       (let ((position (crdt-tasks--position text (plist-get task :id))))
         (crdt-tasks--with-org text
           (goto-char position)
           (when title (crdt-tasks--set-title (crdt-tasks--one-line title)))
           (unless (eq due 'same)
             (goto-char position)
             (crdt-tasks--set-due (or (plist-get task :due-kind) "SCHEDULED")
                                  (and (not (eq due :null)) due)))
           (unless (or (eq done 'same) (eq (eq done t) (plist-get task :done)))
             (goto-char position)
             (crdt-tasks--set-done (eq done t)))))))))

(defun crdt-tasks--position (text id)
  "Return the position of the heading of the task ID in TEXT, in a buffer."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (cl-loop while (re-search-forward "^\\*+ " nil t)
             for star = (crdt-org-merge--id-at (- (point) 2))
             when (and star (equal (crdt-tasks--hash star) id))
             return (line-beginning-position))))

(defun crdt-tasks--new-heading (request inherited)
  "Return the heading, without stars, of the new task in REQUEST.
INHERITED are the tags it's going to have anyway. Must be called in an Org buffer."
  (let* ((open (cl-set-difference org-todo-keywords-1 org-done-keywords :test #'equal))
         (state (gethash "state" request
                         (if (member "TODO" open) "TODO" (car org-todo-keywords-1))))
         (tags (append (gethash "tags" request) nil)))
    (unless (member state open)
      (user-error "New tasks can't be %s" state))
    (dolist (tag tags)
      (unless (and (stringp tag) (string-match-p "\\`[[:alnum:]_@#%]+\\'" tag))
        (user-error "Not a tag: %s" tag)))
    (setq tags (cl-set-difference tags inherited :test #'equal))
    (concat state " " (crdt-tasks--one-line (gethash "title" request))
            (and tags (concat " :" (string-join tags ":") ":")))))

(defun crdt-tasks--add (session request)
  "Add a task to SESSION as described by REQUEST, a hash table."
  (let* ((due (gethash "due" request :null))
         (planning (if (eq due :null) ""
                     (concat "SCHEDULED: " (crdt-tasks--timestamp due) "\n")))
         (title (gethash "heading" request)))
    (with-current-buffer (crdt-tasks--find-buffer session (gethash "file" request))
      (let* ((text (crdt-tasks--text))
             (below (cl-find (downcase (or title crdt-tasks-heading))
                             (crdt-tasks--top-headings text)
                             :key (lambda (heading)
                                    (downcase (crdt-tasks--without-cookies
                                               (plist-get heading :title))))
                             :test #'equal)))
        (when (and title (not below))
          (user-error "There's no top level heading called %s" title))
        (crdt-tasks--replace-text
         text
         (let ((position (and below (crdt-tasks--position text (plist-get below :id)))))
           (crdt-tasks--with-org text
             (let ((heading (crdt-tasks--new-heading
                             request (if below (plist-get below :tags)
                                       (crdt-tasks--file-tags text)))))
               (goto-char (or position (point-max)))
               (when below (org-end-of-subtree t t))
               ;; keep blank lines between this and what follows
               (skip-chars-backward " \t\n")
               (unless (bobp)
                 (end-of-line)
                 (if (eobp) (insert "\n") (forward-line)))
               (insert (if below "** " "* ") heading "\n" planning)))))))))

;;; The socket

(defun crdt-tasks--handle (session line)
  "Return the reply to the request LINE, for `json-serialize'."
  (condition-case err
      (let ((request (json-parse-string line :false-object :false :null-object :null)))
        (unless (hash-table-p request) (user-error "Not a request"))
        (pcase (gethash "op" request)
          ("list" (list :files (crdt-tasks--list session)))
          ("add" (crdt-tasks--add session request) (list :ok t))
          ("update" (crdt-tasks--update session request) (list :ok t))
          (op (user-error "Unknown operation: %s" op))))
    (user-error (list :error (error-message-string err)))
    (error (message "CRDT: a request for tasks failed: %S" err)
           (list :error (format "Internal error: %s" (error-message-string err))))))

(defun crdt-tasks--filter (session process string)
  "Handle requests to SESSION in STRING, which was received from PROCESS."
  (let* ((input (concat (process-get process 'crdt-tasks-input) string))
         (lines (split-string input "\n")))
    (process-put process 'crdt-tasks-input (car (last lines)))
    (if (> (length (car (last lines))) crdt-tasks--max-request)
        (delete-process process)
      (dolist (line (butlast lines))
        (let ((reply (crdt-tasks--handle session (decode-coding-string line 'utf-8-unix t))))
          ;; it may be gone already
          (ignore-errors
            (process-send-string process (concat (json-serialize reply) "\n"))))))))

(defun crdt-tasks-serve (session socket)
  "Let programs list and change the tasks in SESSION, a durable server session.
SOCKET is the path of the Unix socket to create. Whoever can open it may change
all files."
  (setq socket (expand-file-name socket))
  (when (file-exists-p socket) (delete-file socket))
  (with-file-modes #o600
    (make-network-process
     :name "crdt-tasks" :family 'local :service socket :server t
     :coding 'binary :noquery t
     :filter (lambda (process string) (crdt-tasks--filter session process string))
     :sentinel #'ignore)))

(provide 'crdt-tasks)
;;; crdt-tasks.el ends here
