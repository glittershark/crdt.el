;;; crdt-org-merge.el --- Three-way merge for Org files  -*- lexical-binding: t; -*-

;; This file is part of a fork of crdt.el, and is distributed under the same
;; terms: GPL-3.0-or-later. See COPYING.

;;; Commentary:

;; Merging two sets of offline edits character by character always works, but
;; doesn't always make sense: if two people change TODO to DONE, the result is
;; DONEDONE. This merges Org files the way a person would, by comparing both
;; versions of every heading to the version they started with.
;;
;; `crdt-org-merge' doesn't change any buffers, and knows nothing about the
;; network. crdt-durable.el decides when to use it.
;;
;; In all of this, "theirs" is the version on the server, and "mine" is the one
;; being merged into it. If there's no good way to combine them, theirs stays
;; where it is, and mine is put below a CONFLICT heading at the end of the file.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'crdt)

(declare-function crdt-durable--diff "crdt-durable")
(declare-function crdt-durable--split "crdt-durable")
(defvar org-todo-keywords)

(defcustom crdt-org-merge-todo-keywords '((sequence "TODO" "|" "DONE"))
  "TODO keywords to recognize when merging, in the format of `org-todo-keywords'.
These are used in addition to that variable, and to those set in the file."
  :type '(repeat sexp)
  :group 'crdt)

;;; Parsing

(cl-defstruct (crdt-org-merge--node (:constructor crdt-org-merge--make-node)
                                    (:conc-name crdt-org-merge--))
  "A heading and the text below it, but not its children.
The text before the first heading is also one of these, with level 0."
  key                       ; same for all versions of a heading
  level headline            ; the headline is nil for level 0
  section                   ; all the text after the headline
  parent                    ; key of the parent, nil at the top level
  id id-function)           ; for finding out which headings are the same

(defun crdt-org-merge--keywords (text)
  "Return (TODO-KEYWORDS . DONE-KEYWORDS) for the Org file TEXT."
  (let ((sequences (append (and (boundp 'org-todo-keywords)
                                (mapcar #'cdr-safe (default-value 'org-todo-keywords)))
                           (mapcar #'cdr crdt-org-merge-todo-keywords)))
        (case-fold-search t) (start 0) todo done)
    (while (string-match "^#\\+\\(?:seq_\\|typ_\\)?todo:\\(.*\\)$" text start)
      (setq start (match-end 0))
      (push (split-string (match-string 1 text)) sequences))
    (dolist (sequence sequences)
      (let* ((names (mapcar (lambda (word) (replace-regexp-in-string "(.*" "" word))
                            (cl-remove-if-not #'stringp sequence)))
             (bar (cl-position "|" names :test #'equal)))
        ;; without a bar, only the last one means that it's done
        (setq todo (append (cl-subseq names 0 (or bar (max 0 (1- (length names))))) todo)
              done (append (if bar (nthcdr (1+ bar) names) (last names)) done))))
    (cons (delete-dups todo) (delete-dups done))))

(defun crdt-org-merge--parse (text)
  "Split TEXT into a list of nodes, in order.
TEXT may have CRDT IDs, which help to recognize headings in other versions."
  (let ((buffer (generate-new-buffer " *crdt-org-merge*" t)))
    (with-current-buffer buffer
      (insert text)
      (unless (or (bobp) (eq (char-before) ?\n)) (insert "\n"))
      (goto-char (point-min))
      (let (nodes (position (point-min)) headline level title-beg stars)
        (cl-flet
            ((finish (end)
               (push (crdt-org-merge--make-node
                      :level (or level 0) :headline headline
                      :section (buffer-substring-no-properties position end)
                      :id (if stars (crdt-org-merge--id-at (1- stars)) 'preamble)
                      :id-function
                      (when title-beg
                        (let ((beg title-beg) (end (1- position)))
                          (lambda ()
                            (with-current-buffer buffer
                              (cl-loop for pos from beg below end
                                       for id = (crdt-org-merge--id-at pos)
                                       when id collect id))))))
                     nodes)))
          (while (re-search-forward "^\\(\\*+\\) \\(.*\\)\n" nil t)
            (let ((beg (match-beginning 0)) (end (match-end 0))
                  (data (match-data)))
              (finish beg)
              (set-match-data data)
              (setq headline (match-string-no-properties 2)
                    level (- (match-end 1) (match-beginning 1))
                    stars (match-end 1)
                    title-beg (match-beginning 2)
                    position end)
              (goto-char end)))
          (finish (point-max)))
        (cons buffer (nreverse nodes))))))

(defun crdt-org-merge--id-at (pos)
  (and (get-text-property pos 'crdt-id) (crdt--get-id pos)))

(defun crdt-org-merge--set-parents (nodes)
  "Fill in the parents of NODES, which need to have keys."
  (let (ancestors)
    (dolist (node nodes)
      (let ((level (crdt-org-merge--level node)))
        (while (and ancestors (>= (crdt-org-merge--level (car ancestors)) level))
          (pop ancestors))
        (setf (crdt-org-merge--parent node)
              (and ancestors (crdt-org-merge--key (car ancestors))))
        (when (> level 0) (push node ancestors))))))

(defun crdt-org-merge--parse-headline (headline keywords)
  "Return the parts of HEADLINE as a plist. See `crdt-org-merge--keywords'."
  (let ((case-fold-search nil) (rest headline) todo priority tags separator)
    (when (and (string-match "\\`\\([^ \t]+\\)\\(?:[ \t]+\\|\\'\\)" rest)
               (or (member (match-string 1 rest) (car keywords))
                   (member (match-string 1 rest) (cdr keywords))))
      (setq todo (match-string 1 rest) rest (substring rest (match-end 0))))
    (when (string-match "\\`\\[#\\([A-Z0-9]+\\)\\][ \t]*" rest)
      (setq priority (match-string 1 rest) rest (substring rest (match-end 0))))
    (when (string-match "\\(?:\\`\\|\\([ \t]+\\)\\)\\(:[[:alnum:]_@#%:]+:\\)[ \t]*\\'" rest)
      (let ((tag-string (match-string 2 rest)))
        (setq separator (match-string 1 rest)
              rest (substring rest 0 (match-beginning 0))
              ;; this changes the match data
              tags (split-string tag-string ":" t))))
    (list :todo todo :priority priority :title (string-trim-right rest)
          :tags tags :separator separator)))

(defconst crdt-org-merge--timestamp "[[<][^]>\n]+[]>]\\(?:--[[<][^]>\n]+[]>]\\)?")

(defun crdt-org-merge--parse-section (section)
  "Split SECTION into its planning line, properties and body.
Return a plist. :planning and :properties are alists. The -text versions are the
unchanged text, and are empty if there's none."
  (let ((case-fold-search t) planning properties (planning-text "") (properties-text ""))
    (when (string-match (concat "\\`[ \t]*\\(?:\\(?:SCHEDULED\\|DEADLINE\\|CLOSED\\):[ \t]*"
                                crdt-org-merge--timestamp "[ \t]*\\)+\n")
                        section)
      (setq planning-text (match-string 0 section)
            section (substring section (match-end 0)))
      (let ((start 0))
        (while (string-match (concat "\\([A-Z]+\\):[ \t]*\\(" crdt-org-merge--timestamp "\\)")
                             planning-text start)
          (setq start (match-end 0))
          (push (cons (upcase (match-string 1 planning-text)) (match-string 2 planning-text))
                planning))))
    (when (string-match (concat "\\`[ \t]*:PROPERTIES:[ \t]*\n"
                                "\\(\\(?:[ \t]*:[^: \t\n]+:\\(?:[ \t].*\\)?\n\\)*?\\)"
                                "[ \t]*:END:[ \t]*\n")
                        section)
      (let ((lines (match-string 1 section)) (start 0))
        (setq properties-text (match-string 0 section)
              section (substring section (match-end 0)))
        (while (string-match "^[ \t]*:\\([^: \t\n]+\\):[ \t]*\\(.*\\)\n" lines start)
          (setq start (match-end 0))
          (push (cons (match-string 1 lines) (match-string 2 lines)) properties))))
    (list :planning (nreverse planning) :planning-text planning-text
          :properties (nreverse properties) :properties-text properties-text
          :body section)))

;;; Finding out which headings are the same

(defun crdt-org-merge--title-words (node keywords)
  "Return the words in the title of NODE."
  (split-string (downcase (or (plist-get (crdt-org-merge--parse-headline
                                          (or (crdt-org-merge--headline node) "") keywords)
                                         :title)
                              ""))
                "[^[:alnum:]]+" t))

(defun crdt-org-merge--similar-p (a b keywords)
  "Whether nodes A and B probably have the same title with a few changes."
  (let* ((a (crdt-org-merge--title-words a keywords))
         (b (crdt-org-merge--title-words b keywords))
         (common (length (cl-intersection a b :test #'equal))))
    (and (> common 0)
         (or (= common (min (length a) (length b)))
             (> (* 2 common) (max (length a) (length b)))))))

(defun crdt-org-merge--same-body-p (node base-node)
  "Whether NODE contains all the text below BASE-NODE, if there's any."
  (cl-flet ((lines (node)
              (cl-remove-if #'string-blank-p
                            (split-string (plist-get (crdt-org-merge--parse-section
                                                      (crdt-org-merge--section node))
                                                     :body)
                                          "\n"))))
    (let ((lines (lines base-node)))
      (and lines (cl-subsetp lines (lines node) :test #'equal)))))

(defun crdt-org-merge--match (base version prefix keywords)
  "Give every node in VERSION the key of the corresponding node in BASE.
BASE needs to have keys already. New nodes get unique ones starting with PREFIX."
  (let ((by-id (make-hash-table :test 'equal))
        (by-character (make-hash-table :test 'equal))
        (taken (make-hash-table :test 'equal)))
    (cl-labels
        ((take (node base-node)
           (when (and base-node
                      (not (gethash (crdt-org-merge--key base-node) taken)))
             (puthash (crdt-org-merge--key base-node) t taken)
             (setf (crdt-org-merge--key node) (crdt-org-merge--key base-node))))
         (unmatched ()
           (cl-remove-if (lambda (node) (gethash (crdt-org-merge--key node) taken)) base))
         (try (function)
           ;; match nodes to what FUNCTION returns for them
           (dolist (node version)
             (unless (crdt-org-merge--key node) (take node (funcall function node)))))
         (find-by-id (node)
           (and (crdt-org-merge--id node) (gethash (crdt-org-merge--id node) by-id))))
      (dolist (node version) (setf (crdt-org-merge--key node) nil))
      (dolist (node base)
        (when (crdt-org-merge--id node)
          (puthash (crdt-org-merge--id node) node by-id)))
      ;; If this comes from comparing plain text, then the stars of a deleted
      ;; heading may have ended up at the next one. Look for a similar title before
      ;; believing that all of it was replaced.
      (try (lambda (node)
             (let ((other (find-by-id node)))
               (and other
                    (or (equal (crdt-org-merge--headline node) (crdt-org-merge--headline other))
                        (crdt-org-merge--similar-p node other keywords))
                    other))))
      (when (cl-some (lambda (node) (not (crdt-org-merge--key node))) version)
        ;; The stars may have been replaced, for example to change the level. See if
        ;; any of the title is still there.
        (dolist (node (unmatched))
          (when (crdt-org-merge--id-function node)
            (dolist (id (funcall (crdt-org-merge--id-function node)))
              (puthash id node by-character))))
        (try (lambda (node)
               (let ((other (and (crdt-org-merge--id-function node)
                                 (cl-some (lambda (id) (gethash id by-character))
                                          (funcall (crdt-org-merge--id-function node))))))
                 (and other (crdt-org-merge--similar-p node other keywords) other))))
        ;; Moving a heading deletes it, and inserts the same text somewhere else
        (let ((rest (unmatched)))
          (try (lambda (node)
                 (cl-find-if (lambda (other)
                               (and (not (gethash (crdt-org-merge--key other) taken))
                                    (equal (crdt-org-merge--headline node)
                                           (crdt-org-merge--headline other))))
                             rest)))
          (try (lambda (node)
                 (cl-find-if (lambda (other)
                               (and (not (gethash (crdt-org-merge--key other) taken))
                                    (crdt-org-merge--similar-p node other keywords)))
                             rest)))
          (try (lambda (node)
                 (cl-find-if (lambda (other)
                               (and (not (gethash (crdt-org-merge--key other) taken))
                                    (crdt-org-merge--same-body-p node other)))
                             rest))))
        (try #'find-by-id))
      (cl-loop for node in version for i from 0
               unless (crdt-org-merge--key node)
               do (setf (crdt-org-merge--key node) (cons prefix i))))))

;;; Merging text

(defun crdt-org-merge--diff3 (base mine theirs)
  "Compare vectors MINE and THEIRS to BASE.
Return a list of (KIND BASE-PART MINE-PART THEIRS-PART), all but the first
being vectors. KIND is `same', `mine' or `theirs' if at most one side changed
that part, and `both' otherwise."
  (let ((mine-hunks (crdt-durable--diff base mine))
        (their-hunks (crdt-durable--diff base theirs))
        (position 0) (mine-delta 0) (their-delta 0) result)
    (cl-flet ((emit (kind end new-mine-delta new-their-delta)
                (push (list kind (cl-subseq base position end)
                            (cl-subseq mine (+ position mine-delta) (+ end new-mine-delta))
                            (cl-subseq theirs (+ position their-delta) (+ end new-their-delta)))
                      result)
                (setq position end mine-delta new-mine-delta their-delta new-their-delta))
              (before (a b)
                (or (not b)
                    (and a (or (< (nth 0 a) (nth 0 b))
                               (and (= (nth 0 a) (nth 0 b)) (<= (nth 1 a) (nth 1 b)))))))
              (growth (hunk) (- (- (nth 3 hunk) (nth 2 hunk)) (- (nth 1 hunk) (nth 0 hunk)))))
      (while (or mine-hunks their-hunks)
        (let* ((first (if (and mine-hunks (before (car mine-hunks) (car their-hunks)))
                          (car mine-hunks)
                        (car their-hunks)))
               (beg (nth 0 first)) (end (nth 1 first))
               (new-mine-delta mine-delta) (new-their-delta their-delta)
               in-mine in-theirs)
          (cl-flet ((touches (hunk)
                      (and hunk
                           (or (eq hunk first)
                               (and (< (nth 0 hunk) end) (> (nth 1 hunk) beg))
                               ;; both inserted something in the same place
                               (= beg end (nth 0 hunk) (nth 1 hunk))))))
            (while (or (touches (car mine-hunks)) (touches (car their-hunks)))
              (let (hunk)
                (if (touches (car mine-hunks))
                    (progn (setq hunk (pop mine-hunks) in-mine t)
                           (cl-incf new-mine-delta (growth hunk)))
                  (setq hunk (pop their-hunks) in-theirs t)
                  (cl-incf new-their-delta (growth hunk)))
                (setq end (max end (nth 1 hunk))))))
          (when (< position beg) (emit 'same beg mine-delta their-delta))
          (emit (cond ((and in-mine in-theirs) 'both) (in-mine 'mine) (t 'theirs))
                end new-mine-delta new-their-delta)))
      (when (< position (length base))
        (emit 'same (length base) mine-delta their-delta)))
    (nreverse result)))

(defun crdt-org-merge--join (parts) (apply #'concat (append parts nil)))

(defun crdt-org-merge--words (base mine theirs)
  "Merge strings MINE and THEIRS, both based on BASE, word by word.
Return nil if they changed the same words in different ways."
  (cl-flet ((split (text)
              (crdt-durable--split text "[[:alnum:]]+\\|[ \t]+\\|\\(?:.\\|\n\\)")))
    (catch 'conflict
      (mapconcat
       (pcase-lambda (`(,kind ,_ ,mine ,theirs))
         (cond ((memq kind '(same theirs)) (crdt-org-merge--join theirs))
               ((or (eq kind 'mine) (equal mine theirs)) (crdt-org-merge--join mine))
               (t (throw 'conflict nil))))
       (crdt-org-merge--diff3 (split base) (split mine) (split theirs))
       ""))))

(defun crdt-org-merge--text (base mine theirs conflict)
  "Merge strings MINE and THEIRS, both based on BASE, line by line.
Call CONFLICT with nil, and their and my version of whatever can't be merged. It
returns the one to use."
  (cl-flet ((split (text) (crdt-durable--split text ".*\n\\|.+")))
    (mapconcat
     (pcase-lambda (`(,kind ,base ,mine ,theirs))
       (let ((base (crdt-org-merge--join base))
             (mine (crdt-org-merge--join mine))
             (theirs (crdt-org-merge--join theirs)))
         (cond ((memq kind '(same theirs)) theirs)
               ((or (eq kind 'mine) (equal mine theirs)) mine)
               ;; both added something
               ((equal base "") (concat theirs mine))
               ;; one deleted what the other changed
               ((equal mine "") theirs)
               ((equal theirs "") mine)
               ((crdt-org-merge--words base mine theirs))
               (t (funcall conflict nil theirs mine)))))
     (crdt-org-merge--diff3 (split base) (split mine) (split theirs))
     "")))

;;; Merging headings

(defun crdt-org-merge--value (base mine theirs resolve)
  "Return MINE or THEIRS, whichever is different from BASE.
If both are, and also differ from each other, return what RESOLVE does."
  (cond ((equal mine theirs) theirs)
        ((equal mine base) theirs)
        ((equal theirs base) mine)
        (t (funcall resolve))))

(defun crdt-org-merge--set (base mine theirs)
  "Apply additions and removals made in list MINE, compared to BASE, to THEIRS."
  (append (cl-remove-if (lambda (item) (and (member item base) (not (member item mine))))
                        theirs)
          (cl-remove-if (lambda (item) (or (member item base) (member item theirs)))
                        mine)))

(defun crdt-org-merge--without-cookies (title)
  "Remove statistics cookies like [1/2] from TITLE."
  (replace-regexp-in-string "\\[[0-9]*\\(?:%\\|/[0-9]*\\)\\]" "[]" title))

(defun crdt-org-merge--headlines (base mine theirs keywords conflict)
  "Merge headlines MINE and THEIRS, both based on BASE."
  (crdt-org-merge--value
   base mine theirs
   (lambda ()
     (let ((b (crdt-org-merge--parse-headline base keywords))
           (m (crdt-org-merge--parse-headline mine keywords))
           (o (crdt-org-merge--parse-headline theirs keywords)))
       (cl-flet ((field (key name &optional resolve)
                   (let ((mine (plist-get m key)) (theirs (plist-get o key)))
                     (crdt-org-merge--value
                      (plist-get b key) mine theirs
                      (lambda ()
                        (or (and resolve (funcall resolve mine theirs))
                            (funcall conflict name theirs mine)))))))
         (let ((todo (field :todo "TODO state"
                            (lambda (mine theirs)
                              (car (or (member theirs (cdr keywords))
                                       (member mine (cdr keywords)))))))
               (priority (field :priority "Priority"))
               (title (field :title "Title"
                             (lambda (mine theirs)
                               (and (equal (crdt-org-merge--without-cookies mine)
                                           (crdt-org-merge--without-cookies theirs))
                                    theirs))))
               (tags (crdt-org-merge--set (plist-get b :tags) (plist-get m :tags)
                                          (plist-get o :tags))))
           (concat (and todo (concat todo " "))
                   (and priority (format "[#%s] " priority))
                   title
                   (and tags
                        (concat (or (plist-get o :separator) (plist-get m :separator) " ")
                                ":" (string-join tags ":") ":")))))))))

(defun crdt-org-merge--alists (base mine theirs resolve)
  "Merge alists MINE and THEIRS, both based on BASE.
Call RESOLVE with a key and both values if they changed in different ways."
  (cl-loop for key in (delete-dups (append (mapcar #'car theirs) (mapcar #'car mine)))
           for my-value = (cdr (assoc key mine))
           for their-value = (cdr (assoc key theirs))
           for value = (crdt-org-merge--value (cdr (assoc key base)) my-value their-value
                                              (lambda () (funcall resolve key my-value their-value)))
           when value collect (cons key value)))

(defun crdt-org-merge--timestamp< (a b)
  "Whether timestamp A is earlier than B, ignoring what kind they are."
  (string< (substring a 1) (substring b 1)))

(defun crdt-org-merge--sections (base mine theirs conflict)
  "Merge sections MINE and THEIRS, both based on BASE."
  (crdt-org-merge--value
   base mine theirs
   (lambda ()
     (let* ((b (crdt-org-merge--parse-section base))
            (m (crdt-org-merge--parse-section mine))
            (o (crdt-org-merge--parse-section theirs))
            (indentation (let ((text (concat (plist-get o :planning-text)
                                             (plist-get o :properties-text)
                                             (plist-get m :planning-text)
                                             (plist-get m :properties-text))))
                           (string-match "\\`[ \t]*" text)
                           (match-string 0 text))))
       (concat
        (crdt-org-merge--value
         (plist-get b :planning-text) (plist-get m :planning-text) (plist-get o :planning-text)
         (lambda ()
           (let ((planning
                  (crdt-org-merge--alists
                   (plist-get b :planning) (plist-get m :planning) (plist-get o :planning)
                   (lambda (key mine theirs)
                     (cond ((not mine) theirs) ; one removed it, the other changed it
                           ((not theirs) mine)
                           ((equal key "CLOSED")
                            (if (crdt-org-merge--timestamp< mine theirs) mine theirs))
                           (t (funcall conflict key theirs mine)))))))
             (if planning
                 (concat indentation
                         (mapconcat (lambda (item) (concat (car item) ": " (cdr item)))
                                    planning " ")
                         "\n")
               ""))))
        (crdt-org-merge--value
         (plist-get b :properties-text) (plist-get m :properties-text)
         (plist-get o :properties-text)
         (lambda ()
           (let ((properties
                  (crdt-org-merge--alists
                   (plist-get b :properties) (plist-get m :properties) (plist-get o :properties)
                   (lambda (key mine theirs)
                     (cond ((not mine) theirs)
                           ((not theirs) mine)
                           ((string-equal-ignore-case key "LAST_REPEAT")
                            (if (crdt-org-merge--timestamp< mine theirs) theirs mine))
                           (t (funcall conflict key theirs mine)))))))
             (if properties
                 (concat indentation ":PROPERTIES:\n"
                         (mapconcat (lambda (item)
                                      (concat indentation
                                              (string-trim-right (format ":%s: %s" (car item) (cdr item)))
                                              "\n"))
                                    properties "")
                         indentation ":END:\n")
               ""))))
        (crdt-org-merge--text (plist-get b :body) (plist-get m :body) (plist-get o :body)
                              conflict))))))

;;; Merging the structure

(defun crdt-org-merge--moved (base version)
  "Return a hash table of the keys which are in a different order in VERSION.
Both are lists of keys. Only consider those also in BASE."
  (let* ((in-base (make-hash-table :test 'equal))
         (in-version (make-hash-table :test 'equal))
         (moved (make-hash-table :test 'equal)))
    (dolist (key base) (puthash key t in-base))
    (dolist (key version) (puthash key t in-version))
    (let ((a (vconcat (cl-remove-if-not (lambda (key) (gethash key in-version)) base)))
          (b (vconcat (cl-remove-if-not (lambda (key) (gethash key in-base)) version))))
      (pcase-dolist (`(,_ ,_ ,beg ,end) (crdt-durable--diff a b))
        (cl-loop for i from beg below end do (puthash (aref b i) t moved))))
    moved))

(defun crdt-org-merge--order (base mine theirs keep)
  "Return the keys of the result in order.
BASE, MINE and THEIRS are lists of nodes. KEEP is a function which says whether
a key is in the result."
  (cl-flet ((keys (nodes) (mapcar #'crdt-org-merge--key nodes)))
    (let* ((levels (make-hash-table :test 'equal))
           (in-mine (make-hash-table :test 'equal))
           (in-theirs (make-hash-table :test 'equal))
           (moved-by-me (crdt-org-merge--moved (keys base) (keys mine)))
           (moved-by-them (crdt-org-merge--moved (keys base) (keys theirs)))
           (result (list 'start))
           (cells (make-hash-table :test 'equal))
           (later (make-hash-table :test 'equal))
           (last result)
           ;; parents in my version
           (parents (make-hash-table :test 'equal))
           last-key added)
      (dolist (node mine)
        (puthash (crdt-org-merge--key node) (crdt-org-merge--level node) levels)
        (puthash (crdt-org-merge--key node) (crdt-org-merge--parent node) parents)
        (puthash (crdt-org-merge--key node) t in-mine))
      (dolist (node theirs)
        (puthash (crdt-org-merge--key node) (crdt-org-merge--level node) levels)
        (puthash (crdt-org-merge--key node) t in-theirs))
      (cl-flet ((follow-mine-p (key)
                  (or (not (gethash key in-theirs))
                      (and (gethash key moved-by-me) (not (gethash key moved-by-them))))))
        ;; start with their order, leaving out what I moved
        (dolist (node theirs)
          (let ((key (crdt-org-merge--key node))
                (previous-key last-key))
            (when (funcall keep key)
              (setq last-key key)
              (cond ((gethash key in-mine)
                     (unless (follow-mine-p key)
                       (setcdr last (list key))
                       (setq last (cdr last))
                       (puthash key last cells)))
                    ;; something they added below a heading I moved
                    ((let ((parent (crdt-org-merge--parent node)))
                       (and parent (or (gethash parent later)
                                       (and (gethash parent in-mine) (follow-mine-p parent)))))
                     (puthash key t later)
                     (push (cons node previous-key) added))
                    (t (setcdr last (list key))
                       (setq last (cdr last))
                       (puthash key last cells))))))
        ;; put everything else after whatever comes before it in my version
        (let ((previous result))
          (dolist (key (keys mine))
            (when (funcall keep key)
              (unless (gethash key cells)
                ;; they may have added something below the previous heading
                (while (and (cadr previous)
                            (not (gethash (cadr previous) in-mine))
                            (> (gethash (cadr previous) levels) (gethash key levels)))
                  (setq previous (cdr previous)))
                (setcdr previous (cons key (cdr previous)))
                (puthash key (cdr previous) cells))
              (setq previous (gethash key cells)))))
        ;; These go below a heading I moved, if possible after the same text
        (pcase-dolist (`(,node . ,previous) (nreverse added))
          (let* ((key (crdt-org-merge--key node))
                 (parent (crdt-org-merge--parent node))
                 (ancestor previous))
            ;; I may have moved the previous one to yet another place
            (while (and ancestor (not (equal ancestor parent)))
              (setq ancestor (gethash ancestor parents)))
            (let ((cell (gethash (if ancestor previous parent) cells)))
              (setcdr cell (cons key (cdr cell)))
              (puthash key (cdr cell) cells)
              (puthash key parent parents)))))
      (cdr result))))

(defun crdt-org-merge--kept (base mine theirs)
  "Return a hash table with the keys of all nodes which should be in the result.
The arguments are hash tables mapping keys to nodes."
  (let ((kept (make-hash-table :test 'equal)))
    (cl-labels
        ((same-p (a b) (and (equal (crdt-org-merge--headline a) (crdt-org-merge--headline b))
                            (equal (crdt-org-merge--level a) (crdt-org-merge--level b))
                            (equal (crdt-org-merge--section a) (crdt-org-merge--section b))))
         (keep (key version)
           ;; if this only exists in VERSION, then it needs its parents as well
           (unless (gethash key kept)
             (puthash key t kept)
             (let ((parent (crdt-org-merge--parent (gethash key version))))
               (when parent (keep parent version)))))
         (check (version other)
           (maphash (lambda (key node)
                      (cond ((gethash key other) (puthash key t kept))
                            ;; it's either new, or was changed here and deleted there
                            ((let ((old (gethash key base))) (not (and old (same-p old node))))
                             (keep key version))))
                    version)))
      ;; the common ones first, since `keep' stops at what's already there
      (maphash (lambda (key _) (when (gethash key theirs) (puthash key t kept))) mine)
      (check mine theirs)
      (check theirs mine))
    kept))

;;; Conflicts

(defun crdt-org-merge--inactive (text)
  "Make all timestamps in TEXT inactive, to keep them out of the agenda."
  (replace-regexp-in-string "<\\([0-9]\\{4\\}-[^>\n]*\\)>" "[\\1]" text))

(defun crdt-org-merge--format-conflicts (conflicts)
  "Describe CONFLICTS, a list of (HEADLINE . ((FIELD THEIRS MINE) ...))."
  (mapconcat
   (pcase-lambda (`(,title . ,fields))
     (concat
      "* TODO CONFLICT in " title "\n"
      (mapconcat
       (pcase-lambda (`(,field ,theirs ,mine))
         (cl-flet ((format-value (value)
                     (if value (crdt-org-merge--inactive value) "(none)"))
                   (block (text)
                     (concat "#+begin_example\n"
                             (replace-regexp-in-string
                              "^\\(,*\\(?:\\*\\|#\\+\\)\\)" ",\\1"
                              (crdt-org-merge--inactive text))
                             (unless (string-suffix-p "\n" text) "\n")
                             "#+end_example\n")))
           (if field
               (format "- %s\n  - kept: %s\n  - other version: %s\n"
                       field (format-value theirs) (format-value mine))
             (concat "Kept text:\n" (block theirs) "Other version:\n" (block mine)))))
       fields "")))
   conflicts ""))

;;; Entry point

(defun crdt-org-merge (base mine theirs &optional prefer)
  "Merge MINE and THEIRS, two versions of the Org file BASE. All are strings.
If they have CRDT IDs, use them to recognize headings which were changed.
Return (TEXT . NUMBER-OF-CONFLICTS).

For conflicts, TEXT contains their version, and mine is described at the end. If
PREFER is `mine' or `theirs', only use that version instead."
  (cond
   ((or (string= mine base) (string= mine theirs)) (cons (substring-no-properties theirs) 0))
   ((string= theirs base) (cons (substring-no-properties mine) 0))
   (t
    (let (buffers conflicts)
      (unwind-protect
          (cl-flet ((parse (text)
                      (let ((result (crdt-org-merge--parse text)))
                        (push (car result) buffers)
                        (cdr result)))
                    (index (nodes)
                      (let ((table (make-hash-table :test 'equal)))
                        (dolist (node nodes table)
                          (puthash (crdt-org-merge--key node) node table)))))
            (let* ((keywords (crdt-org-merge--keywords (concat base "\n" theirs "\n" mine)))
                   (base (parse base)) (mine (parse mine)) (theirs (parse theirs)))
              (cl-loop for node in base for i from 0
                       do (setf (crdt-org-merge--key node) i))
              (crdt-org-merge--match base mine 'mine keywords)
              (crdt-org-merge--match base theirs 'theirs keywords)
              (mapc #'crdt-org-merge--set-parents (list base mine theirs))
              (let* ((base-index (index base)) (my-index (index mine))
                     (their-index (index theirs))
                     (kept (crdt-org-merge--kept base-index my-index their-index))
                     (text
                      (mapconcat
                       (lambda (key)
                         (let ((b (gethash key base-index)) (m (gethash key my-index))
                               (o (gethash key their-index)) fields)
                           (if (not (and m o))
                               (crdt-org-merge--format-node (or m o))
                             (cl-flet ((conflict (field theirs mine)
                                         (push (list field theirs mine) fields)
                                         (if (eq prefer 'mine) mine theirs)))
                               (prog1
                                   (crdt-org-merge--format-node
                                    (crdt-org-merge--make-node
                                     :level (crdt-org-merge--value
                                             (crdt-org-merge--level b) (crdt-org-merge--level m)
                                             (crdt-org-merge--level o)
                                             (lambda () (crdt-org-merge--level o)))
                                     :headline (crdt-org-merge--headlines
                                                (crdt-org-merge--headline b)
                                                (crdt-org-merge--headline m)
                                                (crdt-org-merge--headline o)
                                                keywords #'conflict)
                                     :section (crdt-org-merge--sections
                                               (crdt-org-merge--section b)
                                               (crdt-org-merge--section m)
                                               (crdt-org-merge--section o)
                                               #'conflict)))
                                 (when fields
                                   (push (cons (let ((title (and (crdt-org-merge--headline o)
                                                                 (plist-get
                                                                  (crdt-org-merge--parse-headline
                                                                   (crdt-org-merge--headline o)
                                                                   keywords)
                                                                  :title))))
                                                 (cond ((not title) "the text before the first heading")
                                                       ((string= title "") "an empty heading")
                                                       (t title)))
                                               (nreverse fields))
                                         conflicts)))))))
                       (crdt-org-merge--order base mine theirs
                                              (lambda (key) (gethash key kept)))
                       "")))
                (cons (concat text (unless prefer
                                     (crdt-org-merge--format-conflicts (reverse conflicts))))
                      (length conflicts)))))
        (mapc #'kill-buffer buffers))))))

(defun crdt-org-merge--format-node (node)
  "Return the text of NODE."
  (concat (when (crdt-org-merge--headline node)
            (concat (make-string (crdt-org-merge--level node) ?*) " "
                    (crdt-org-merge--headline node) "\n"))
          (crdt-org-merge--section node)))

(provide 'crdt-org-merge)
;;; crdt-org-merge.el ends here
