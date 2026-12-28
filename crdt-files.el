;;; crdt-files.el --- Shared buffers which look like files  -*- lexical-binding: t; -*-

;; This file is part of a fork of crdt.el, see README.org.

;;; Commentary:

;; Much of Emacs, like Org's agenda, only knows about files. So for each server
;; there can be a directory which seems to contain the buffers it shares.
;; Visiting one of those files gets you the shared buffer, or its offline copy.
;;
;; The files really exist, so that they can be listed and searched, but they're
;; only copies. We write them after changes, and never read them.

;;; Code:

(require 'crdt)

(defcustom crdt-files-save-delay 1
  "Seconds after which changes to a shared buffer are copied to its file."
  :type 'number
  :group 'crdt)

(defvar crdt-files--list nil "All known `crdt-files--place's.")

(cl-defstruct (crdt-files--place (:constructor crdt-files--make-place))
  directory url
  password-command
  startup                    ; whether to connect without being asked to
  process                    ; which is getting the password
  tried)                     ; whether we've connected, or tried to

(crdt--defvar-permanent-local crdt-files--path nil
  "File which the current buffer pretends to visit.")
(crdt--defvar-permanent-local crdt-files--timer nil)

;;;###autoload
(cl-defun crdt-files-add (directory url &key password-command startup)
  "Make the buffers shared by the durable server at URL appear in DIRECTORY.
PASSWORD-COMMAND is a list containing a program and its arguments. The first
line of its output is the password.

If STARTUP is non-nil, connect as soon as Emacs has started. Otherwise, only do
that when one of the files is displayed. Until then, there are offline copies.
That's for when getting the password needs the user's attention."
  (let* ((directory (file-name-as-directory (expand-file-name directory)))
         (url (url-recreate-url (url-generic-parse-url url)))
         (place (crdt-files--make-place :directory directory :url url :startup startup
                                        :password-command password-command)))
    (make-directory directory t)
    (setq crdt-files--list
          (cons place (cl-remove directory crdt-files--list
                                 :key #'crdt-files--place-directory :test #'equal)))
    (when startup
      (if after-init-time
          (crdt-files--connect-later place)
        (add-hook 'emacs-startup-hook (lambda () (crdt-files--connect-later place)))))
    place))

;;; Connecting

(defun crdt-files--connect-later (place)
  (run-with-idle-timer 1 nil (lambda ()
                               (with-demoted-errors "CRDT: %S" (crdt-files--connect place)))))

(defun crdt-files--session (place)
  "Return the session for PLACE. If there's none, make one, but don't connect."
  (let ((url (crdt-files--place-url place)))
    (or (crdt-durable--existing-session url)
        (crdt-durable--make-offline-session
         url (plist-get (cl-find url (crdt-offline--copies)
                                 :key (lambda (copy) (plist-get copy :url)) :test #'equal)
                        :server-id)))))

(defun crdt-files--connect (place &optional force)
  "Connect to the server of PLACE, without blocking.
Do nothing if that was tried before, unless FORCE is non-nil."
  (let ((session (crdt-files--session place))
        (command (crdt-files--place-password-command place)))
    (when (and (or force (not (crdt-files--place-tried place)))
               (not (crdt-durable--logged-in-p session))
               (not (process-live-p (crdt-files--place-process place))))
      (setf (crdt-files--place-tried place) t)
      ;; there may be edits in them which weren't sent yet
      (dolist (copy (crdt-offline--copies))
        (when (equal (plist-get copy :url) (crdt-files--place-url place))
          (with-demoted-errors "CRDT: %S"
            (crdt-offline-open (plist-get copy :url) (plist-get copy :name)))))
      (if (or (not command)
              (and (crdt--session-password session)
                   (not (crdt-durable--client-needs-password (crdt--session-durable session)))))
          (crdt-durable-reconnect session force)
        (crdt-files--get-password place)))))

(defun crdt-files--get-password (place)
  "Run the password command of PLACE, then connect."
  ;; Emacs may be the window manager, so if it waited for this, the user might not
  ;; be able to answer when it asks for something
  (let ((buffer (generate-new-buffer " *crdt-password*" t))
        (errors (generate-new-buffer " *crdt-password-errors*" t)))
    (setf (crdt-files--place-process place)
          (condition-case err
              (make-process
               :name "crdt-password" :buffer buffer :stderr errors :noquery t
               :connection-type 'pipe
               :command (crdt-files--place-password-command place)
               :sentinel
               (lambda (process _)
                 (unless (process-live-p process)
                   (let ((password (and (= 0 (process-exit-status process))
                                        (buffer-live-p buffer)
                                        (with-current-buffer buffer
                                          (goto-char (point-min))
                                          (buffer-substring-no-properties
                                           (point) (line-end-position))))))
                     (when (buffer-live-p buffer)
                       (kill-buffer buffer))
                     (when (buffer-live-p errors)
                       (let ((process (get-buffer-process errors)))
                         (when process (set-process-query-on-exit-flag process nil)
                               (delete-process process)))
                       (kill-buffer errors))
                     (if (member password '(nil ""))
                         (message "Couldn't get the password for %s, working offline. Use `crdt-files-connect' to try again"
                                  (crdt-files--place-url place))
                       (let ((session (crdt-files--session place)))
                         (setf (crdt--session-password session) password)
                         (unless (crdt-durable--logged-in-p session)
                           (crdt-durable--drop-connection session)
                           (crdt-durable-reconnect session))))))))
            (error
             (kill-buffer buffer)
             (kill-buffer errors)
             (message "Couldn't get the password for %s: %s" (crdt-files--place-url place)
                      (error-message-string err))
             nil)))))

;;;###autoload
(defun crdt-files-connect ()
  "Connect to all servers from `crdt-files-add', if we aren't already."
  (interactive)
  (unless crdt-files--list (user-error "See `crdt-files-add'"))
  (dolist (place crdt-files--list) (crdt-files--connect place t)))

;;; Buffers

(defun crdt-files--name-p (name)
  "Whether the server may choose NAME for a file."
  (and (equal name (file-name-nondirectory name))
       (not (string-match-p "\\`\\(\\.\\|#\\|\\'\\)\\|~\\'\\|[[:cntrl:]]" name))))

(defun crdt-files--place-of (session)
  (cl-find (crdt--session-urlstr session) crdt-files--list
           :key #'crdt-files--place-url :test #'equal))

(declare-function recentf-add-file "recentf")

(defun crdt-files--mode-changed ()
  "Make shared buffers visit a file, and stop when they aren't shared any more."
  (cond
   ((not crdt-mode)
    (when (and crdt-files--path (equal buffer-file-name crdt-files--path))
      (when crdt-files--timer (cancel-timer crdt-files--timer))
      ;; now it's just a buffer with some text, and that file isn't its own
      (setq buffer-file-name nil buffer-file-truename nil
            buffer-save-without-query nil))
    (setq crdt-files--path nil crdt-files--timer nil))
   ((and (crdt--shared-buffer-p) (not (crdt--server-p)))
    (let ((place (crdt-files--place-of crdt--session)))
      (when (and place (crdt-files--name-p crdt--buffer-network-name))
        (crdt-files--visit place))))))

(add-hook 'crdt-mode-hook #'crdt-files--mode-changed)

(defun crdt-files--visit (place)
  "Make the current buffer visit its file in PLACE."
  (let* ((path (expand-file-name crdt--buffer-network-name (crdt-files--place-directory place)))
         (other (get-file-buffer path)))
    (unless (equal crdt-files--path path)
      ;; opened before there was anything to connect to
      (when (and other (not (eq other (current-buffer))))
        (with-current-buffer other
          (setq buffer-file-name nil buffer-file-truename nil)
          (unless (buffer-modified-p) (kill-buffer))))
      (setq crdt-files--path path
            buffer-file-name path
            buffer-file-truename (abbreviate-file-name (file-truename path))
            buffer-file-number nil
            buffer-auto-save-file-name nil
            default-directory (crdt-files--place-directory place))
      (rename-buffer crdt--buffer-network-name t)
      (add-hook 'write-file-functions #'crdt-files--write-file nil t)
      (when (bound-and-true-p recentf-mode) (recentf-add-file path)))
    ;; Changing the major mode disables all of these. What's in the file doesn't
    ;; matter, so don't ask about it.
    (set-visited-file-modtime 0)
    (setq-local create-lockfiles nil
                buffer-save-without-query t
                revert-buffer-function #'crdt-files--revert)
    (add-hook 'after-change-functions #'crdt-files--schedule nil t)
    (add-hook 'kill-buffer-query-functions #'crdt-files--before-kill nil t)
    (add-hook 'window-buffer-change-functions #'crdt-files--displayed nil t)
    (crdt-files--schedule)))

(defun crdt-files--ready-p ()
  "Whether the current buffer visits our file, and contains what's shared."
  (and crdt-files--path (crdt--shared-buffer-p)
       (equal buffer-file-name crdt-files--path)
       (or (not crdt--durable) (crdt-durable--state-epoch crdt--durable))
       (not (and crdt--durable (crdt-durable--state-incoming-seq crdt--durable)))
       (not (text-property-any (point-min) (point-max) 'crdt-id nil))))

(defun crdt-files--schedule (&rest _)
  "Update the file of the current buffer some time soon."
  (when (and crdt-files--path (not crdt-files--timer) (crdt--shared-buffer-p))
    (let ((buffer (current-buffer)))
      (setq crdt-files--timer
            (run-at-time
             crdt-files-save-delay nil
             (lambda ()
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (setq crdt-files--timer nil)
                   (with-demoted-errors "CRDT: %S" (crdt-files--save))))))))))

(defun crdt-files--save ()
  "Update the file of the current buffer now. Return nil if we can't."
  (save-restriction
    (widen)
    (when (crdt-files--ready-p)
      (let ((text (buffer-substring-no-properties (point-min) (point-max)))
            (coding-system-for-write 'utf-8-unix)
            (write-region-annotate-functions nil)
            (write-region-post-annotation-function nil)
            (temp (expand-file-name (format ".%s.%d" crdt--buffer-network-name (emacs-pid))
                                    (file-name-directory crdt-files--path))))
        (unless (equal text (crdt-durable--read-file crdt-files--path))
          (ignore-errors (delete-file temp))
          (crdt-durable--with-io
            ;; losing this doesn't matter
            (let ((write-region-inhibit-fsync t) (coding-system-for-write 'utf-8-unix))
              (write-region text nil temp nil 'silent)))
          ;; so that nobody edits it by mistake
          (set-file-modes temp #o400)
          (rename-file temp crdt-files--path t))
        (set-buffer-modified-p nil)
        t))))

(defun crdt-files--write-file ()
  "Do what `save-buffer' should do."
  (when (and crdt-files--path (equal buffer-file-name crdt-files--path)
             (crdt--shared-buffer-p))
    (unless (crdt-files--save)
      (user-error "There's nothing to save until the server sent the buffer"))
    t))
(put 'crdt-files--write-file 'permanent-local-hook t)

(defun crdt-files--before-kill ()
  "Don't make Emacs ask whether to save a buffer which is always saved."
  (when (and crdt-files--path (crdt--shared-buffer-p))
    (when crdt-files--timer (cancel-timer crdt-files--timer) (setq crdt-files--timer nil))
    (with-demoted-errors "CRDT: %S" (crdt-files--save))
    (set-buffer-modified-p nil))
  t)

(defun crdt-files--save-all ()
  "Update all files with a pending change."
  (dolist (buffer (buffer-list))
    (when (buffer-local-value 'crdt-files--timer buffer)
      (with-current-buffer buffer
        (cancel-timer crdt-files--timer)
        (setq crdt-files--timer nil)
        (with-demoted-errors "CRDT: %S" (crdt-files--save))))))

(add-hook 'kill-emacs-hook #'crdt-files--save-all)

(defun crdt-files--revert (&rest _)
  "Make sure that we're connected. That's all there is to do."
  (let ((place (and crdt--session (crdt-files--place-of crdt--session))))
    (when place (crdt-files--connect place t))))

(defun crdt-files--displayed (window)
  "Connect when the user looks at WINDOW."
  (let ((buffer (and (window-live-p window) (window-buffer window))))
    (when buffer
      (with-current-buffer buffer
        (let ((place (and crdt-files--path (crdt--shared-buffer-p)
                          (crdt-files--place-of crdt--session))))
          (when (and place (not (crdt-files--place-tried place)))
            ;; not during redisplay
            (run-at-time 0 nil (lambda ()
                                 (with-demoted-errors "CRDT: %S"
                                   (crdt-files--connect place))))))))))

;;; Visiting

(defun crdt-files--find (path)
  "Return the shared buffer for the file at PATH, or nil if that isn't one."
  (let* ((place (cl-find (file-name-directory path) crdt-files--list
                         :key #'crdt-files--place-directory :test #'equal))
         (name (file-name-nondirectory path)))
    (when (and place (crdt-files--name-p name))
      (let* ((crdt--session (crdt-files--session place))
             (url (crdt-files--place-url place))
             (table (crdt--session-buffer-table crdt--session))
             (buffer (gethash name table)))
        (cond
         ((and buffer (buffer-live-p buffer)) buffer)
         ((cl-some (lambda (copy) (and (equal url (plist-get copy :url))
                                       (equal name (plist-get copy :name))))
                   (crdt-offline--copies))
          (crdt-offline-open url name))
         ((and (crdt-durable--logged-in-p crdt--session)
               (not (eq 'no (gethash name table 'no))))
          (crdt-files--pull name)
          (gethash name table))
         ;; an old copy is better than nothing
         ((file-exists-p path) nil)
         ((crdt-durable--logged-in-p crdt--session)
          (user-error "%s doesn't share %s. New files have to be added there" url name))
         (t
          (crdt-files--connect place)
          (user-error "There's no offline copy of %s yet. Try again when connected to %s"
                      name url)))))))

(define-advice find-file-noselect (:around (function filename &rest args) crdt-files)
  "Return the shared buffer if FILENAME is one of our files."
  (or (pcase-let ((`(,_ ,rawfile ,wildcards) args))
        (and crdt-files--list (stringp filename) (not rawfile)
             (not (and wildcards (string-match-p "[[*?]" filename)))
             (crdt-files--find (expand-file-name filename))))
      (apply function filename args)))

(defun crdt-files--pull (name)
  "Ask the server for buffer NAME of the current session."
  (crdt--with-buffer-name-pull (name) nil))

(defun crdt-files--offered ()
  "Get what the server shares and we don't have yet, so that there are files."
  (let ((place (crdt-files--place-of crdt--session)) (session crdt--session))
    (when (and place (not (crdt--server-p)))
      ;; not while we're handling a message
      (run-at-time
       0 nil
       (lambda ()
         (when (and (memq session crdt--session-list) (crdt-durable--logged-in-p session))
           (let ((crdt--session session))
             (dolist (name (hash-table-keys (crdt--session-buffer-table session)))
               (when (and (not (gethash name (crdt--session-buffer-table session)))
                          (crdt-files--name-p name)
                          (not (file-exists-p
                                (expand-file-name name (crdt-files--place-directory place)))))
                 (with-demoted-errors "CRDT: %S" (crdt-files--pull name)))))))))))

(provide 'crdt-files)
;;; crdt-files.el ends here
