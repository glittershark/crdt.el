;;; crdt-durable-test.el --- Tests for crdt-durable.el  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   emacs -Q --batch -L . -l crdt-durable-test -f ert-run-tests-batch-and-exit
;;
;; Most of these run a real server in a separate Emacs, so that it can be
;; killed. The clients all live in this Emacs, each with its own offline
;; directory. CRDT_TEST_SEED and CRDT_TEST_ROUNDS configure the random test.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'crdt)

(defconst crdt-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defvar crdt-test--port nil)
(defvar crdt-test--server nil)
(defvar crdt-test--root nil)

(setq crdt-durable-reconnect-delays '(0.02 0.05)
      crdt-offline-save-delay 0.3
      warning-minimum-log-level :error)

(cl-defstruct crdt-test-client directory session buffer)

;;; Helpers

(defun crdt-test--seed (seed)
  "Initialize the random number generator with SEED."
  ;; it treats many similar strings the same
  (random (secure-hash 'sha256 (format "%s" seed) nil nil t)))

(defun crdt-test--has-key-p (key table)
  (not (eq (gethash key table 'missing) 'missing)))

(defun crdt-test--file (name) (expand-file-name name crdt-test--root))
(defun crdt-test--shared-file () (crdt-test--file "shared.org"))

(defun crdt-test--server-text ()
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents (crdt-test--shared-file)))
    (buffer-string)))

(defun crdt-test--write (text)
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region text nil (crdt-test--shared-file) nil 'silent)))

(defun crdt-test--describe ()
  "Return what's needed to find out why something got stuck."
  (list :server (with-current-buffer (get-buffer-create " *crdt-test-server*")
                  (buffer-string))
        :file (ignore-errors (crdt-test--server-text))
        :clients
        (cl-loop
         for session in crdt--session-list
         append (cl-loop
                 for buffer in (crdt-durable--buffers session)
                 collect
                 (with-current-buffer buffer
                   (list (buffer-substring-no-properties (point-min) (point-max))
                         :missing (cl-set-difference
                                   (append (or (ignore-errors (crdt-test--server-text)) "") nil)
                                   (append (buffer-string) nil))
                         :extra (cl-set-difference
                                 (append (buffer-string) nil)
                                 (append (or (ignore-errors (crdt-test--server-text)) "") nil))
                         :blocks (length (crdt-durable--blocks))
                         :attached (crdt-durable--state-attached crdt--durable)
                         :pending (crdt-durable--state-pending crdt--durable)
                         :acked (crdt-durable--state-acked crdt--durable)
                         :failures (crdt-durable--state-failures crdt--durable)
                         :process (crdt--session-network-process session)))))))

(defun crdt-test--wait (what predicate &optional timeout)
  "Wait until PREDICATE returns non-nil, or fail after TIMEOUT."
  (let ((deadline (+ (float-time) (or timeout 10))) result)
    (while (not (setq result (funcall predicate)))
      (when (> (float-time) deadline)
        (ert-fail (list "Timed out waiting for" what (crdt-test--describe))))
      (accept-process-output nil 0.01))
    result))

(defun crdt-test--settle (seconds)
  (let ((end (+ (float-time) seconds)))
    (while (< (float-time) end) (accept-process-output nil 0.005))))

(defun crdt-test--free-port ()
  (let* ((process (make-network-process :name "port" :server t :host "127.0.0.1" :service t))
         (port (process-contact process :service)))
    (delete-process process)
    port))

(defun crdt-test--start-server (&optional password)
  (setq crdt-test--server
        (make-process
         :name "crdt-test-server"
         :buffer (get-buffer-create " *crdt-test-server*")
         :noquery t
         :command
         ;; Like systemd does by default, ignore SIGPIPE. Otherwise, writing to
         ;; a client which just went away kills Emacs in batch mode.
         (list "sh" "-c" "trap '' PIPE; exec \"$@\"" "sh"
               (expand-file-name invocation-name invocation-directory)
               "-Q" "--batch" "-L" crdt-test--directory
               "--eval" (prin1-to-string
                         `(progn
                            (require 'crdt)
                            (setq crdt-durable-ack-delay 0.05
                                  crdt-durable-save-delay 0.1
                                  crdt-durable-ping-interval 0.2)
                            (crdt-durable-serve
                             (list ,(crdt-test--shared-file))
                             :port ,crdt-test--port
                             :password ,password
                             :directory ,(crdt-test--file "server")))))))
  (crdt-test--wait
   "the server to start"
   (lambda ()
     (unless (process-live-p crdt-test--server)
       (error "Server died: %s" (with-current-buffer " *crdt-test-server*" (buffer-string))))
     (ignore-errors
       (delete-process (make-network-process :name "probe" :host "127.0.0.1"
                                             :service crdt-test--port))
       t))))

(defun crdt-test--kill-server ()
  "Kill the server without giving it a chance to clean up."
  (when (process-live-p crdt-test--server)
    (signal-process crdt-test--server 'KILL)
    (crdt-test--wait "the server to die"
                     (lambda () (not (process-live-p crdt-test--server))))))

(defun crdt-test--url () (format "ein://127.0.0.1:%d" crdt-test--port))

(defun crdt-test--new-client (name)
  (let ((client (make-crdt-test-client :directory (crdt-test--file name))))
    (crdt-test--connect client)
    client))

(defun crdt-test--connect (client)
  "Connect CLIENT for the first time."
  (let* ((crdt-offline-directory (crdt-test-client-directory client))
         (session (crdt-connect (crdt-test--url) "test")))
    (setf (crdt-test-client-session client) session)
    (crdt-test--wait "login" (lambda ()
                               (crdt-test--has-key-p
                                "shared.org" (crdt--session-buffer-table session))))
    (let ((crdt--session session))
      (crdt--with-buffer-name-pull ("shared.org")
        (setf (crdt-test-client-buffer client) (current-buffer))))
    (crdt-test--wait "the buffer" (lambda () (crdt-test-client-buffer client)))
    (crdt-test--wait "attachment" (lambda () (crdt-test--online-p client)))))

(defun crdt-test--state (client)
  (buffer-local-value 'crdt--durable (crdt-test-client-buffer client)))

(defun crdt-test--online-p (client)
  (crdt-durable--state-attached (crdt-test--state client)))

(defun crdt-test--text (client)
  (with-current-buffer (crdt-test-client-buffer client)
    (buffer-substring-no-properties (point-min) (point-max))))

(defvar crdt-test--blocking-calls nil)
(defvar crdt-test--blocked nil "Sessions which shouldn't reconnect.")

(define-advice process-contact (:before (process &rest _) test)
  "Catch calls which block until PROCESS is connected."
  (when (eq (process-status process) 'connect)
    (setq crdt-test--blocking-calls
          (cons (with-temp-buffer
                  (let ((standard-output (current-buffer))) (backtrace))
                  (buffer-string))
                crdt-test--blocking-calls))))

(define-advice crdt-durable-reconnect (:around (function session &optional ask) test)
  (if (memq session crdt-test--blocked)
      (crdt-durable--schedule-reconnect session)
    (funcall function session ask)))

(defun crdt-test--disconnect (client)
  "Cut the connection of CLIENT, and don't let it reconnect."
  (let ((session (crdt-test-client-session client)))
    (cl-pushnew session crdt-test--blocked)
    (when (crdt--session-network-process session)
      (delete-process (crdt--session-network-process session)))
    (crdt-test--wait "going offline" (lambda () (not (crdt-test--online-p client))))))

(defun crdt-test--allow (client)
  (setq crdt-test--blocked (delq (crdt-test-client-session client) crdt-test--blocked)))

(defun crdt-test--reconnect (client)
  (crdt-test--allow client)
  (crdt-test--wait "reconnecting" (lambda () (crdt-test--online-p client))))

(defun crdt-test--crash (client)
  "Make CLIENT lose everything it hasn't written to disk."
  (let ((session (crdt-test-client-session client)))
    (crdt-test--allow client)
    (cl-letf (((symbol-function 'crdt-durable--save) #'ignore))
      (let ((timer (crdt-durable--state-timer (crdt-test--state client))))
        (when timer (cancel-timer timer)))
      (crdt--stop-session session)
      (with-current-buffer (crdt-test-client-buffer client)
        (set-buffer-modified-p nil)
        (kill-buffer)))))

(defun crdt-test--restart (client &optional blocked)
  "Open the offline copy of CLIENT after a crash.
Don't let it connect if BLOCKED."
  (let ((crdt-offline-directory (crdt-test-client-directory client)))
    (cl-letf (((symbol-function 'crdt-durable-reconnect)
               (lambda (session &rest _) (crdt-durable--schedule-reconnect session))))
      (setf (crdt-test-client-buffer client)
            (crdt-offline-open (crdt-test--url) "shared.org")))
    (setf (crdt-test-client-session client)
          (buffer-local-value 'crdt--session (crdt-test-client-buffer client)))
    (when blocked (push (crdt-test-client-session client) crdt-test--blocked))))

(defun crdt-test--insert (client position text)
  (with-current-buffer (crdt-test-client-buffer client)
    (goto-char position)
    (insert text)))

(defun crdt-test--replace (client from to)
  (with-current-buffer (crdt-test-client-buffer client)
    (goto-char (point-min))
    (search-forward from)
    (replace-match to t t)))

(defun crdt-test--verify-ids ()
  "Check that IDs in the current buffer are in ascending order."
  (let ((previous ""))
    (pcase-dolist (`(,_ ,length ,id) (crdt-durable--blocks))
      (should (string< previous id))
      (setq previous (crdt--id-replace-offset
                      id (+ length -1 (crdt--id-offset id)))))))

(defun crdt-test--converge (clients)
  "Wait until all edits are saved, and return the resulting text."
  (crdt-test--wait
   "convergence"
   (lambda ()
     (and (cl-every (lambda (client)
                      (and (crdt-test--online-p client)
                           (null (crdt-durable--state-pending (crdt-test--state client)))))
                    clients)
          (let ((text (crdt-test--server-text)))
            (cl-every (lambda (client) (equal text (crdt-test--text client))) clients)))))
  (dolist (client clients)
    (with-current-buffer (crdt-test-client-buffer client)
      (should-not (text-property-any (point-min) (point-max) 'crdt-id nil))
      (crdt-test--verify-ids)))
  (crdt-test--server-text))

(cl-defmacro crdt-test--with-server ((text &optional password) &rest body)
  (declare (indent 1))
  `(let* ((crdt-test--root (make-temp-file "crdt-test-" t))
          (crdt-test--port (crdt-test--free-port))
          (crdt-test--blocked nil)
          (crdt-test--blocking-calls nil)
          (inhibit-message t))
     (unwind-protect
         (progn
           (crdt-test--write ,text)
           (crdt-test--start-server ,password)
           ,@body
           (should-not crdt-test--blocking-calls))
       (crdt-test--kill-server)
       (dolist (session (copy-sequence crdt--session-list))
         (let ((buffers (crdt-durable--buffers session)))
           (crdt--stop-session session)
           (mapc (lambda (buffer)
                   (with-current-buffer buffer (set-buffer-modified-p nil) (kill-buffer)))
                 buffers)))
       (clrhash crdt-durable--device-directories)
       (delete-directory crdt-test--root t))))

;;; Pure parts

(ert-deftest crdt-test-diff ()
  (dotimes (_ 500)
    (let* ((make (lambda () (apply #'string (cl-loop repeat (random 30)
                                                     collect (aref "ab c\n" (random 5))))))
           (old (funcall make)) (new (funcall make)) (result old))
      (pcase-dolist (`(,beg ,end ,new-beg ,new-end)
                     (reverse (crdt-durable--diff-strings
                               old new '(".*\n\\|.+" "[[:alnum:]]+\\|[ \t]+\\|\\(?:.\\|\n\\)"))))
        (setq result (concat (substring result 0 beg) (substring new new-beg new-end)
                             (substring result end))))
      (should (equal result new)))))

(ert-deftest crdt-test-ids-are-never-reused ()
  (let ((low (unibyte-string 0 1 0 1 0 0)) (high (unibyte-string 0 3 0 1 0 0))
        (seen (make-hash-table :test 'equal)))
    ;; there's exactly one number between 1 and 3
    (dotimes (_ 1000)
      (let ((id (crdt--generate-id low 0 high 0 1)))
        (should (and (string< low id) (string< id high)))
        (should-not (gethash id seen))
        (puthash id t seen)))))

(ert-deftest crdt-test-torn-journal ()
  (let* ((directory (make-temp-file "crdt-test-" t))
         (store (crdt-durable--make-store :file (expand-file-name "x.state" directory))))
    (unwind-protect
        (progn
          (crdt-durable--store-write store '(:epoch "e"))
          (crdt-durable--store-append store '(1 "ä\n"))
          (write-region "(2 \"unfin" nil (crdt-durable--journal-file store) t 'silent)
          (should (equal (cdr (crdt-durable--store-read store)) '((1 "ä\n")))))
      (delete-directory directory t))))

(defvar crdt-test--next-char nil)

(defun crdt-test--fresh-string ()
  (apply #'string (cl-loop repeat (1+ (random 6))
                           collect (prog1 crdt-test--next-char
                                     (cl-incf crdt-test--next-char)))))

;;; The algorithm by itself
;; Several buffers exchange messages through a server buffer, with random
;; delays. No network, so it's fast enough to try a lot of combinations.

(defun crdt-test--edit (beg end string)
  "Replace BEG to END with STRING, and return the resulting messages."
  (let ((changed (buffer-substring beg end)) messages)
    (when (< beg end)
      (setq crdt--changed-string changed crdt--changed-start beg)
      (delete-region beg end)
      (push (crdt--local-delete beg beg (- end beg)) messages))
    (when string
      (goto-char beg)
      (insert string)
      (setq messages (append (nreverse messages) (crdt--local-insert beg (point)))))
    messages))

(defun crdt-test--algorithm-run (seed)
  "Return non-nil if all buffers end up the same for SEED."
  (crdt-test--seed seed)
  (let* ((crdt-test--next-char ?A)
         (buffers (cl-loop for i below 4
                           collect (with-current-buffer (generate-new-buffer " *crdt-test*")
                                     (setq crdt--session (crdt--make-session :local-id i)
                                           crdt--buffer-network-name "x"
                                           crdt--site-id i
                                           buffer-undo-list t)
                                     (current-buffer))))
         (server (car buffers))
         ;; messages in transit from and to each client
         (up (make-vector 4 nil)) (down (make-vector 4 nil)))
    (cl-labels
        ((deliver-up (i)
           (when-let* ((message (pop (aref up i))))
             (with-current-buffer server (crdt-durable--apply (read (prin1-to-string message))))
             (cl-loop for j from 1 to 3 unless (= i j)
                      do (setf (aref down j) (append (aref down j) (list message))))
             t))
         (deliver-down (i)
           (when-let* ((message (pop (aref down i))))
             (with-current-buffer (nth i buffers)
               (crdt-durable--apply (read (prin1-to-string message))))
             t)))
      (unwind-protect
          (progn
            (dotimes (_ 60)
              (let ((i (1+ (random 3))))
                (pcase (random 4)
                  (0 (deliver-up i))
                  (1 (deliver-down i))
                  (_ (with-current-buffer (nth i buffers)
                       (let* ((beg (1+ (random (point-max))))
                              (end (if (= 0 (random 2)) beg
                                     (min (point-max) (+ beg (random 6))))))
                         (setf (aref up i)
                               (append (aref up i)
                                       (crdt-test--edit
                                        beg end
                                        (and (or (= beg end) (= 0 (random 3)))
                                             (crdt-test--fresh-string)))))))))))
            (cl-loop for i from 1 to 3 do (while (deliver-up i)))
            (cl-loop for i from 1 to 3 do (while (deliver-down i)))
            (let ((texts (mapcar (lambda (buffer) (with-current-buffer buffer (buffer-string)))
                                 buffers)))
              (cl-every (lambda (text) (equal text (car texts))) texts)))
        (mapc #'kill-buffer buffers)))))

(ert-deftest crdt-test-algorithm ()
  (let ((failed (cl-loop for seed below 1000
                         unless (crdt-test--algorithm-run seed) collect seed)))
    (should-not failed)))

;;; Merging Org files

(defun crdt-test--with-ids (base &rest versions)
  "Return BASE and VERSIONS with CRDT IDs, as if they were edited."
  (let (dump)
    (with-temp-buffer
      (setq crdt--session (crdt--make-session :local-id 0)
            crdt--buffer-network-name "x.org"
            crdt--site-id 0
            buffer-undo-list t)
      (insert base)
      (crdt--local-insert (point-min) (point-max))
      (setq dump (crdt-durable--dump))
      (cons (crdt-durable--with-dump dump #'ignore)
            (mapcar (lambda (version)
                      (let ((edits (crdt-durable--import-messages dump version)))
                        (crdt-durable--with-dump
                         dump (lambda ()
                                (pcase-dolist (`(,message ,_) edits)
                                  (crdt-durable--apply message))))))
                    versions)))))

(defun crdt-test--merge (base mine theirs)
  (apply #'crdt-org-merge (crdt-test--with-ids base mine theirs)))

(defmacro crdt-test--should-merge (base mine theirs result)
  "Check that MINE and THEIRS result in RESULT, in either direction."
  `(progn
     (should (equal (crdt-test--merge ,base ,mine ,theirs) (cons ,result 0)))
     (should (equal (crdt-test--merge ,base ,theirs ,mine) (cons ,result 0)))))

(ert-deftest crdt-test-org-different-fields ()
  (crdt-test--should-merge "* TODO milk\n" "* DONE milk\n" "* TODO oat milk\n"
                           "* DONE oat milk\n")
  (crdt-test--should-merge
   "* TODO [#B] a :x:\nSCHEDULED: <2026-01-01 Thu>\n:PROPERTIES:\n:A: 1\n:B: 2\n:END:\ntext\n"
   "* TODO [#A] a :x:\nSCHEDULED: <2026-01-01 Thu>\n:PROPERTIES:\n:A: 1\n:B: 3\n:END:\ntext\n"
   "* TODO [#B] b :x:\nSCHEDULED: <2026-01-05 Mon>\n:PROPERTIES:\n:A: 4\n:B: 2\n:END:\ntext\nmore\n"
   "* TODO [#A] b :x:\nSCHEDULED: <2026-01-05 Mon>\n:PROPERTIES:\n:A: 4\n:B: 3\n:END:\ntext\nmore\n"))

(ert-deftest crdt-test-org-planning ()
  (should (equal (crdt-test--merge "* a\nSCHEDULED: <2026-01-01 Thu>\n"
                                   "* a\nSCHEDULED: <2026-01-05 Mon>\n"
                                   "* a\nDEADLINE: <2026-02-02 Mon> SCHEDULED: <2026-01-01 Thu>\n")
                 '("* a\nDEADLINE: <2026-02-02 Mon> SCHEDULED: <2026-01-05 Mon>\n" . 0)))
  ;; one removes it, the other changes it
  (crdt-test--should-merge "* a\nSCHEDULED: <2026-01-01 Thu>\n" "* a\nx\n"
                           "* a\nSCHEDULED: <2026-01-05 Mon>\n"
                           "* a\nSCHEDULED: <2026-01-05 Mon>\nx\n"))

(ert-deftest crdt-test-org-similar-headings ()
  ;; one heading is deleted, and the next one changed on both sides
  (crdt-test--should-merge "* TODO x\n* TODO y\n" "* TODO y\nmine\n* TODO x\n"
                           "* TODO y z\n" "* TODO y z\nmine\n")
  ;; moved and renamed
  (crdt-test--should-merge "* TODO water\n* b\n* c\n" "* b\n* c\n* TODO water plants\n"
                           "* DONE water\n* b\n* c\n" "* b\n* c\n* DONE water plants\n"))

(ert-deftest crdt-test-org-same-change ()
  (crdt-test--should-merge "* TODO a\n" "* DONE a\n" "* DONE a\n" "* DONE a\n")
  ;; both also changed something else
  (crdt-test--should-merge "* TODO a\ntext\n" "* DONE a\ntext\nmine\n" "* DONE b\ntext\n"
                           "* DONE b\ntext\nmine\n")
  (crdt-test--should-merge
   "* TODO water plants\nSCHEDULED: <2026-01-01 Thu +1w>\n:PROPERTIES:\n:LAST_REPEAT: [2025-12-25 Thu 10:00]\n:END:\n"
   "* TODO water plants\nSCHEDULED: <2026-01-08 Thu +1w>\n:PROPERTIES:\n:LAST_REPEAT: [2026-01-01 Thu 10:00]\n:END:\n"
   "* TODO water plants\nSCHEDULED: <2026-01-08 Thu +1w>\n:PROPERTIES:\n:LAST_REPEAT: [2026-01-01 Thu 11:30]\n:END:\n"
   "* TODO water plants\nSCHEDULED: <2026-01-08 Thu +1w>\n:PROPERTIES:\n:LAST_REPEAT: [2026-01-01 Thu 11:30]\n:END:\n"))

(ert-deftest crdt-test-org-done-wins ()
  (crdt-test--should-merge
   "#+TODO: TODO WAITING | DONE\n* TODO a\n"
   "#+TODO: TODO WAITING | DONE\n* WAITING a\n"
   "#+TODO: TODO WAITING | DONE\n* DONE a\nCLOSED: [2026-01-01 Thu 10:00]\n"
   "#+TODO: TODO WAITING | DONE\n* DONE a\nCLOSED: [2026-01-01 Thu 10:00]\n")
  (crdt-test--should-merge
   "* TODO a\n"
   "* DONE a\nCLOSED: [2026-01-01 Thu 10:00]\n"
   "* DONE a\nCLOSED: [2026-01-01 Thu 09:00]\n"
   "* DONE a\nCLOSED: [2026-01-01 Thu 09:00]\n"))

(ert-deftest crdt-test-org-tags ()
  (should (equal (crdt-test--merge "* a   :x:y:\n" "* a   :y:z:\n" "* a   :x:y:w:\n")
                 '("* a   :y:w:z:\n" . 0))))

(ert-deftest crdt-test-org-edited-and-deleted ()
  (crdt-test--should-merge "* a\n* TODO b\ntext\n* c\n" "* a\n* c\n" "* a\n* DONE b\ntext\n* c\n"
                           "* a\n* DONE b\ntext\n* c\n")
  ;; unchanged ones stay deleted
  (crdt-test--should-merge "* a\n* b\ntext\n* c\n" "* a\n* c\n" "* a\n* b\ntext\n* c\nmore\n"
                           "* a\n* c\nmore\n")
  ;; new children bring back their parents, but not their siblings
  (crdt-test--should-merge "* a\n* b\n** x\n* c\n" "* a\n* c\n" "* a\n* b\n** x\n** y\n* c\n"
                           "* a\n* b\n** y\n* c\n"))

(ert-deftest crdt-test-org-structure ()
  ;; new headings end up below the right parent
  (crdt-test--should-merge "* a\n* z\n" "* a\n* b\n* z\n" "* a\n** child\n* z\n"
                           "* a\n** child\n* b\n* z\n")
  ;; one moves a subtree, the other changes it, and adds something
  (crdt-test--should-merge "* a\n** x\n* b\n* c\n" "* b\n* c\n* a\n** x\n"
                           "* a\n** x\n** y\n* DONE b\n* c\n"
                           "* DONE b\n* c\n* a\n** x\n** y\n")
  ;; changing the level
  (crdt-test--should-merge "* a\n* b\n" "* a\n** b\n" "* a\n* DONE b\n" "* a\n** DONE b\n"))

(ert-deftest crdt-test-org-body ()
  (crdt-test--should-merge "* a\n- [ ] x\n- [ ] y\n" "* a\n- [X] x\n- [ ] y\n"
                           "* a\n- [X] x\n- [X] y\n" "* a\n- [X] x\n- [X] y\n")
  ;; different words of one long line
  (crdt-test--should-merge "* a\none two three four\n" "* a\n1 two three four\n"
                           "* a\none two three 4\n" "* a\n1 two three 4\n")
  (crdt-test--should-merge "* a [0/2]\n- [ ] x\n- [ ] y\n" "* a [1/2]\n- [X] x\n- [ ] y\n"
                           "* a [1/2]\n- [ ] x\n- [X] y\n" "* a [1/2]\n- [X] x\n- [X] y\n")
  (should (equal (crdt-test--merge "* a\nx\n" "* a\nx\nmine\n" "* a\nx\ntheirs\n")
                 '("* a\nx\ntheirs\nmine\n" . 0))))

(ert-deftest crdt-test-org-conflicts ()
  (should (equal (crdt-test--merge
                  "* TODO a\nSCHEDULED: <2026-01-01 Thu>\nold text\n* b\n"
                  "* TODO mine\nSCHEDULED: <2026-01-02 Fri>\nmy text\n* b\n"
                  "* TODO theirs\nSCHEDULED: <2026-01-03 Sat>\ntheir text\n* b\n")
                 (cons (concat "* TODO theirs\nSCHEDULED: <2026-01-03 Sat>\ntheir text\n* b\n"
                               "* TODO CONFLICT in theirs\n"
                               "- Title\n  - kept: theirs\n  - other version: mine\n"
                               "- SCHEDULED\n  - kept: [2026-01-03 Sat]\n"
                               "  - other version: [2026-01-02 Fri]\n"
                               "Kept text:\n#+begin_example\ntheir text\n#+end_example\n"
                               "Other version:\n#+begin_example\nmy text\n#+end_example\n")
                       1))))

;; Random edits to random files. Every word is unique, which makes it possible to
;; tell what happened to it.

(defvar crdt-test--word 0)
(defvar crdt-test--moved nil
  "Whether something was moved.
If it was also renamed, it can't be recognized, and changes made by others end up
in a second copy.")

(defun crdt-test--new-word () (format "w%d" (cl-incf crdt-test--word)))

(defun crdt-test--random-org-edit ()
  "Do something people do to Org files, to a random heading of this buffer."
  (let* ((beg (progn (goto-char (1+ (random (point-max))))
                     (if (re-search-backward "^\\*" nil t) (point)
                       (goto-char (point-min))
                       (re-search-forward "^\\*" nil t)
                       (line-beginning-position))))
         (end (progn (goto-char beg) (forward-line)
                     (if (re-search-forward "^\\*" nil t) (match-beginning 0) (point-max)))))
    (goto-char beg)
    (if (not (looking-at "\\*+ "))
        (progn (goto-char (point-max)) (insert "* " (crdt-test--new-word) "\n"))
      (pcase (random 11)
        (0 (when (re-search-forward "TODO\\|DONE\\|NEXT" (line-end-position) t)
             (replace-match (nth (random 3) '("TODO" "DONE" "NEXT")) t)))
        (1 (when (re-search-forward "w[0-9]+" (line-end-position) t)
             (replace-match (crdt-test--new-word) t)))
        (2 (end-of-line) (insert " " (crdt-test--new-word)))
        ((or 3 4) (goto-char end) (insert (crdt-test--new-word) " " (crdt-test--new-word) "\n"))
        (5 (forward-line)
           (if (looking-at "SCHEDULED:.*\n") (replace-match "")
             (insert (format "SCHEDULED: <2026-01-%02d>\n" (1+ (random 28))))))
        ((or 6 7) (goto-char end)
         (insert (make-string (1+ (random 3)) ?*) " TODO " (crdt-test--new-word) "\n"))
        (8 (delete-region beg end))
        (9 (setq crdt-test--moved t)
           (let ((text (buffer-substring-no-properties beg end)))
             (delete-region beg end)
             (goto-char (1+ (random (point-max))))
             (if (re-search-forward "^\\*" nil t) (beginning-of-line) (goto-char (point-max)))
             (insert text)))
        (10 (forward-line)
            (when (re-search-forward "w[0-9]+" end t)
              (replace-match (crdt-test--new-word) t)))))))

(defun crdt-test--random-org-file ()
  (with-temp-buffer
    (insert "#+TODO: TODO NEXT | DONE\n")
    (dotimes (_ (1+ (random 8)))
      (insert (make-string (1+ (random 2)) ?*) " TODO " (crdt-test--new-word) "\n"))
    (dotimes (_ (random 8)) (crdt-test--random-org-edit))
    (buffer-string)))

(defun crdt-test--words (text)
  (let ((start 0) words)
    (while (string-match "w[0-9]+" text start)
      (push (match-string 0 text) words)
      (setq start (match-end 0)))
    words))

(defun crdt-test--unrecognizable-p (word base versions)
  "Whether a heading in BASE with WORD can end up in the result twice.
One of VERSIONS deleted it, and another one changed its title. Keeping the latter
restores it as new text, so if somebody else changed the original, there's no
telling that it's the same."
  (cl-some
   (lambda (heading)
     (let ((title (crdt-test--words (car (split-string heading "\n"))))
           (words (crdt-test--words heading))
           (all (mapcar #'crdt-test--words versions)))
       (and (member word words)
            (cl-some (lambda (version)
                       (not (cl-intersection words version :test #'equal)))
                     all)
            (cl-some (lambda (version)
                       (and (member word version)
                            (not (cl-subsetp title version :test #'equal))))
                     all))))
   (split-string base "^\\*+ " t)))

(defun crdt-test--check-words (base result versions)
  "Check that no word from VERSIONS of BASE is missing in RESULT, or duplicated."
  (let* ((in-result (crdt-test--words result))
         ;; the notes about conflicts repeat what's already there
         (without-conflicts (crdt-test--words
                             (replace-regexp-in-string "^\\* TODO CONFLICT in \\(?:.\\|\n\\)*" "" result)))
         (in-base (crdt-test--words base))
         (all (mapcar #'crdt-test--words versions)))
    (dolist (words all)
      (dolist (word words)
        ;; It's new, or not all of it was removed. Moving things around may have
        ;; repeated it, and then everyone may have removed a different one.
        (when (let ((count (cl-count word in-base :test #'equal)))
                (or (= count 0)
                    (< (cl-loop for words in all
                                sum (max 0 (- count (cl-count word words :test #'equal))))
                       count)))
          (should (member word in-result)))))
    (unless crdt-test--moved
      (should-not (cl-remove-if
                   (lambda (word)
                     (<= (cl-count word without-conflicts :test #'equal)
                         ;; moving things around may have done this earlier
                         (max (if (crdt-test--unrecognizable-p word base versions) 2 1)
                              (cl-count word in-base :test #'equal))))
                   without-conflicts)))))

(defun crdt-test--edited-version (base)
  "Return BASE, a string with CRDT IDs, after some random edits.
Do them one at a time, so that the IDs are like those from actual editing."
  (let ((dump (with-temp-buffer (insert base) (crdt-durable--dump))))
    (dotimes (_ (1+ (random 6)))
      (let* ((text (with-temp-buffer
                     (crdt-durable--load dump)
                     (crdt-test--random-org-edit)
                     (buffer-substring-no-properties (point-min) (point-max)))))
        (with-temp-buffer
          (setq crdt--session (crdt--make-session :local-id 0)
                crdt--buffer-network-name "x.org"
                crdt--site-id 0
                buffer-undo-list t)
          (let ((edits (crdt-durable--import-messages dump text)))
            (crdt-durable--load dump)
            (pcase-dolist (`(,message ,_) edits) (crdt-durable--apply message))
            (setq dump (crdt-durable--dump))))))
    (crdt-durable--with-dump dump #'ignore)))

(ert-deftest crdt-test-org-random ()
  (cl-loop
   with first = (* 10000 (string-to-number (or (getenv "CRDT_TEST_SEED") "1")))
   for seed from first repeat 500
   do
   (crdt-test--seed seed)
   (let* ((crdt-test--word 0)
          (base (car (crdt-test--with-ids (crdt-test--random-org-file))))
          (crdt-test--moved nil)
          (mine (crdt-test--edited-version base))
          (theirs (crdt-test--edited-version base))
          (result (car (crdt-org-merge base mine theirs)))
          ;; this is like comparing files, where it's less clear what happened
          (plain (car (apply #'crdt-org-merge
                             (mapcar #'substring-no-properties (list base mine theirs)))))
          (diffed (car (apply #'crdt-org-merge
                              (apply #'crdt-test--with-ids
                                     (mapcar #'substring-no-properties
                                             (list base mine theirs)))))))
     (ert-info ((format "seed %d\nBASE\n%s\nMINE\n%s\nTHEIRS\n%s\nRESULT\n%s\nPLAIN\n%s\nDIFFED\n%s"
                        seed base mine theirs result plain diffed))
       (should (string= (car (crdt-org-merge base mine base)) mine))
       (should (string= (car (crdt-org-merge base base theirs)) theirs))
       (should (string= (car (crdt-org-merge base mine mine)) mine))
       (crdt-test--check-words base result (list mine theirs))
       (let ((crdt-test--moved t))
         (crdt-test--check-words base plain (list mine theirs))
         (crdt-test--check-words base diffed (list mine theirs)))))))

;;; Scenarios

(ert-deftest crdt-test-live ()
  (crdt-test--with-server ("hello\n")
    (let ((a (crdt-test--new-client "a")) (b (crdt-test--new-client "b")))
      (crdt-test--insert a 1 "A")
      (crdt-test--insert b 6 "B")
      (should (equal (crdt-test--converge (list a b)) "AhelloB\n")))))

(ert-deftest crdt-test-offline-merge ()
  (crdt-test--with-server ("* TODO milk\n* TODO eggs\n")
    (let ((a (crdt-test--new-client "a")) (b (crdt-test--new-client "b")))
      (crdt-test--disconnect a)
      (crdt-test--disconnect b)
      (crdt-test--replace a "milk" "oat milk")
      (crdt-test--replace b "TODO eggs" "DONE eggs")
      (crdt-test--insert b (point-max) "")
      (with-current-buffer (crdt-test-client-buffer b)
        (goto-char (point-max)) (insert "* TODO bread\n"))
      (crdt-test--reconnect a)
      (crdt-test--reconnect b)
      (should (equal (crdt-test--converge (list a b))
                     "* TODO oat milk\n* DONE eggs\n* TODO bread\n")))))

(ert-deftest crdt-test-reconnect-preserves-point-and-mode ()
  (crdt-test--with-server ("one\ntwo\nthree\n")
    (let ((a (crdt-test--new-client "a")) (b (crdt-test--new-client "b")))
      (with-current-buffer (crdt-test-client-buffer a)
        (should (derived-mode-p 'org-mode))
        (goto-char (point-min))
        (search-forward "two")
        (put-text-property 1 3 'my-property t))
      (crdt-test--disconnect a)
      (crdt-test--insert b 1 "zero\n")
      (crdt-test--converge (list b))
      (crdt-test--reconnect a)
      (crdt-test--converge (list a b))
      (with-current-buffer (crdt-test-client-buffer a)
        (should (looking-back "two" (line-beginning-position)))
        (should (get-text-property 6 'my-property))))))

(ert-deftest crdt-test-client-and-server-crash ()
  (crdt-test--with-server ("base\n")
    (let ((a (crdt-test--new-client "a")) (b (crdt-test--new-client "b")))
      (crdt-test--disconnect a)
      (crdt-test--insert a 1 "offline ")
      (crdt-test--crash a)
      (crdt-test--insert b (with-current-buffer (crdt-test-client-buffer b) (point-max)) "tail\n")
      (crdt-test--kill-server)
      (crdt-test--restart a)
      (should (equal (crdt-test--text a) "offline base\n"))
      (crdt-test--insert a 1 "still ")
      (crdt-test--start-server)
      (should (equal (crdt-test--converge (list a b)) "still offline base\ntail\n")))))

(ert-deftest crdt-test-external-edits ()
  "Edits to the file itself are merged, whether or not the server is running."
  (crdt-test--with-server ("one two\nthree\n")
    (let ((a (crdt-test--new-client "a")))
      (crdt-test--disconnect a)
      (crdt-test--replace a "three" "three four")
      (crdt-test--kill-server)
      (crdt-test--write "one 2\nthree\n")
      (crdt-test--start-server)
      (crdt-test--reconnect a)
      (should (equal (crdt-test--converge (list a)) "one 2\nthree four\n"))
      (crdt-test--write "zero\none 2\nthree four\n")
      (crdt-test--wait "the edit to arrive"
                       (lambda () (string-prefix-p "zero\n" (crdt-test--text a))))
      (should (equal (crdt-test--converge (list a)) "zero\none 2\nthree four\n")))))

(ert-deftest crdt-test-lost-server-state ()
  "If the server forgets its IDs, offline edits end up in a separate file."
  (crdt-test--with-server ("text\n")
    (let ((a (crdt-test--new-client "a")))
      (crdt-test--disconnect a)
      (crdt-test--insert a 1 "precious ")
      (crdt-test--kill-server)
      (delete-directory (crdt-test--file "server") t)
      (crdt-test--start-server)
      (crdt-test--reconnect a)
      (should (equal (crdt-test--converge (list a)) "text\n"))
      (let ((files (directory-files (crdt-test--file "a/rescued") t "shared")))
        (should (= 1 (length files)))
        (with-temp-buffer
          (insert-file-contents (car files))
          (should (equal (buffer-string) "precious text\n"))))
      (crdt-test--insert a 1 "new ")
      (should (equal (crdt-test--converge (list a)) "new text\n")))))

(ert-deftest crdt-test-nonce-without-shell ()
  "The server may run as a user whose shell is nologin."
  (let ((shell-file-name "/nonexistent"))
    (should (= 16 (length (crdt--generate-nonce))))
    (should-not (equal (crdt--generate-nonce) (crdt--generate-nonce)))))

(ert-deftest crdt-test-read-only ()
  "An offline copy is writable once the server lets us write."
  (crdt-test--with-server ("some text\n")
    (let ((a (crdt-test--new-client "a")))
      ;; an offline copy from when we weren't allowed to write
      (with-current-buffer (crdt-test-client-buffer a)
        (setq crdt--site-id nil)
        (crdt-durable--save))
      (crdt-test--crash a)
      (crdt-test--restart a t)
      (with-current-buffer (crdt-test-client-buffer a)
        (should-not crdt--site-id)
        (should buffer-read-only))
      (crdt-test--reconnect a)
      (crdt-test--wait "write access"
                       (lambda () (not (buffer-local-value 'buffer-read-only
                                                           (crdt-test-client-buffer a)))))
      (crdt-test--insert a 1 "new ")
      (should (equal (crdt-test--converge (list a)) "new some text\n")))))

(ert-deftest crdt-test-password ()
  (crdt-test--with-server ("secret\n" "hunter2")
    (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) (copy-sequence "hunter2")))
              ((symbol-function 'auth-source-pick-first-password) #'ignore))
      (let ((a (crdt-test--new-client "a")))
        (crdt-test--disconnect a)
        (crdt-test--insert a 1 "very ")
        (cl-letf (((symbol-function 'read-passwd)
                   (lambda (&rest _) (ert-fail "asked for the password again"))))
          (crdt-test--reconnect a)
          (should (equal (crdt-test--converge (list a)) "very secret\n")))))))

(ert-deftest crdt-test-no-server-cursor ()
  "Clients see each other's cursors, but not one for the headless server."
  (crdt-test--with-server ("some text\n")
    (let* ((a (crdt-test--new-client "a"))
           (b (crdt-test--new-client "b"))
           (users (lambda (client)
                    (with-current-buffer (crdt-test-client-buffer client)
                      (hash-table-keys crdt--pseudo-cursor-table)))))
      (with-current-buffer (crdt-test-client-buffer a)
        (goto-char 3)
        (crdt--post-command))
      (crdt-test--wait "the cursor of the other client" (lambda () (funcall users b)))
      (crdt-test--settle 0.3)
      (should (equal (funcall users b)
                     (list (crdt--session-local-id (crdt-test-client-session a)))))
      (should-not (memq 0 (funcall users a))))))

(ert-deftest crdt-test-connect-command ()
  "`crdt-durable-connect' uses the given password, also without the server."
  (crdt-test--with-server ("secret\n" "hunter2")
    (cl-letf (((symbol-function 'read-passwd)
               (lambda (&rest _) (ert-fail "asked for the password")))
              ((symbol-function 'auth-source-pick-first-password) #'ignore))
      (let* ((a (make-crdt-test-client :directory (crdt-test--file "a")))
             (crdt-offline-directory (crdt-test-client-directory a))
             (connect (lambda ()
                        (setf (crdt-test-client-session a)
                              (crdt-durable-connect (crdt-test--url) "hunter2"))))
             (buffer (lambda ()
                       (gethash "shared.org" (crdt--session-buffer-table
                                              (crdt-test-client-session a))))))
        (funcall connect)
        (crdt-test--wait "login" (lambda ()
                                   (crdt-test--has-key-p
                                    "shared.org" (crdt--session-buffer-table
                                                  (crdt-test-client-session a)))))
        (let ((crdt--session (crdt-test-client-session a)))
          (crdt--with-buffer-name-pull ("shared.org")
            (setf (crdt-test-client-buffer a) (current-buffer))))
        (crdt-test--wait "attachment" (lambda () (and (crdt-test-client-buffer a)
                                                      (crdt-test--online-p a))))
        ;; again, while connected
        (let ((session (crdt-test-client-session a)))
          (should (eq session (funcall connect))))
        (crdt-test--insert a 1 "very ")
        (should (equal (crdt-test--converge (list a)) "very secret\n"))
        ;; "restart" Emacs while the server is down
        (crdt-test--kill-server)
        (crdt-test--crash a)
        (funcall connect)
        (setf (crdt-test-client-buffer a) (funcall buffer))
        (should (equal (crdt-test--text a) "very secret\n"))
        (crdt-test--insert a 1 "still ")
        (crdt-test--start-server "hunter2")
        (should (equal (crdt-test--converge (list a)) "still very secret\n"))))))

(defun crdt-test--lighter (client)
  (with-current-buffer (crdt-test-client-buffer client) (crdt-durable--lighter)))

(defmacro crdt-test--with-restarted-client (lookups prompts &rest body)
  "Run BODY with a client `a' which restarted and doesn't know the password.
Count uses of auth-source in LOOKUPS. Collect prompts in PROMPTS, and answer them
with the variable `answer', where nil means to quit."
  (declare (indent 2))
  `(crdt-test--with-server ("secret\n" "hunter2")
     (let ((,lookups 0) (,prompts nil) (answer "hunter2") a)
       (cl-letf (((symbol-function 'read-passwd)
                  (lambda (prompt &rest _)
                    (push prompt ,prompts)
                    (if answer (copy-sequence answer) (signal 'quit nil))))
                 ((symbol-function 'auth-source-pick-first-password)
                  (lambda (&rest _) (cl-incf ,lookups) nil)))
         (setq a (crdt-test--new-client "a"))
         (crdt-test--crash a)
         (setq ,lookups 0 ,prompts nil)
         (crdt-test--restart a)
         (let ((crdt-offline-directory (crdt-test-client-directory a)))
           ,@body)))))

(ert-deftest crdt-test-write-to-empty-file ()
  "Other programs can add text to an empty file, also after a restart."
  (dolist (restart '(nil t))
    (crdt-test--with-server ("")
      (when restart
        (crdt-test--kill-server)
        (crdt-test--start-server))
      (let ((a (crdt-test--new-client "a")))
        (crdt-test--write "* one\n")
        (crdt-test--wait "the new text" (lambda () (equal (crdt-test--text a) "* one\n")))
        (should (equal (crdt-test--server-text) "* one\n"))
        (crdt-test--write "")
        (crdt-test--wait "the text to go" (lambda () (equal (crdt-test--text a) "")))
        (crdt-test--write "* two\n")
        (crdt-test--wait "the new text" (lambda () (equal (crdt-test--text a) "* two\n")))
        (should (equal (crdt-test--server-text) "* two\n"))))))

(ert-deftest crdt-test-missing-password ()
  "Without a password, wait for the user, and don't bother them."
  (crdt-test--with-restarted-client lookups prompts
    (crdt-test--wait "the mode line"
                     (lambda () (string-search "needs password" (crdt-test--lighter a))))
    (crdt-test--insert a 1 "very ")
    (crdt-test--settle 0.5)
    (should (equal (crdt-test--lighter a) " CRDT[offline:1, needs password]"))
    (should (= lookups 0))
    (should-not prompts)
    (should-not (process-live-p (crdt--session-network-process
                                 (crdt-test-client-session a))))
    ;; quitting changes nothing
    (setq answer nil)
    (crdt-durable-connect (crdt-test--url))
    (crdt-test--wait "a prompt" (lambda () prompts))
    (crdt-test--settle 0.3)
    (should (= 1 (length prompts)))
    (should (string-search "needs password" (crdt-test--lighter a)))
    ;; entering it works
    (setq answer "hunter2")
    (should (eq (crdt-test-client-session a) (crdt-durable-connect (crdt-test--url))))
    (should (equal (crdt-test--converge (list a)) "very secret\n"))
    (should (= 2 (length prompts)))
    (should (equal (crdt-test--lighter a) " CRDT"))))

(ert-deftest crdt-test-rejected-password ()
  "A wrong password is reported as such, and replaced without delay."
  (crdt-test--with-restarted-client lookups prompts
    (setq answer nil)
    (crdt-durable-connect (crdt-test--url) "hunter2\n")
    (crdt-test--wait "a prompt" (lambda () prompts))
    (should (string-prefix-p "The server rejected the password" (car prompts)))
    (should (eq 'rejected (crdt-durable--client-needs-password
                           (crdt--session-durable (crdt-test-client-session a)))))
    (let ((crdt-durable-timeout 1000) (start (float-time)))
      (crdt-durable-connect (crdt-test--url) "hunter2")
      (crdt-test--wait "login" (lambda () (crdt-test--online-p a)))
      (should (< (- (float-time) start) 3)))
    (should (= 1 (length prompts)))
    (should (= lookups 0))
    ;; while connected, a wrong one doesn't replace the one that works
    (crdt-durable-connect (crdt-test--url) "wrong")
    (crdt-test--disconnect a)
    (crdt-test--reconnect a)
    (should (= 1 (length prompts)))))

(ert-deftest crdt-test-silent-connection ()
  "A connection which stops responding is noticed."
  (crdt-test--with-server ("x\n")
    (let* ((crdt-durable-ping-interval 0.1)
           (crdt-durable-timeout 1)
           (a (crdt-test--new-client "a"))
           (old (crdt--session-network-process (crdt-test-client-session a))))
      (signal-process crdt-test--server 'STOP)
      (crdt-test--wait "a timeout" (lambda () (not (crdt-test--online-p a))))
      (crdt-test--insert a 1 "y")
      (signal-process crdt-test--server 'CONT)
      (should (equal (crdt-test--converge (list a)) "yx\n"))
      (should-not (eq old (crdt--session-network-process (crdt-test-client-session a)))))))

(ert-deftest crdt-test-plain-session ()
  "Sessions which aren't durable still work like upstream's."
  (let* ((port (crdt-test--free-port))
         (server (crdt-new-session port nil nil "s" '(crdt-write-access-fcaps)))
         (crdt-offline-directory "/nonexistent")
         (inhibit-message t)
         client buffer)
    (unwind-protect
        (with-temp-buffer
          (insert "abc")
          (rename-buffer "plain")
          (crdt--share-buffer (current-buffer) server)
          (setq client (crdt-connect (format "127.0.0.1:%d" port) "c"))
          (crdt-test--wait "login" (lambda () (crdt-test--has-key-p
                                               "plain" (crdt--session-buffer-table client))))
          (let ((crdt--session client))
            (crdt--with-buffer-name-pull ("plain") (setq buffer (current-buffer))))
          (crdt-test--wait "sync" (lambda () buffer))
          (with-current-buffer buffer (goto-char 2) (insert "X"))
          (crdt-test--wait "the edit" (lambda () (equal (buffer-string) "aXbc")))
          (goto-char (point-max)) (insert "Y")
          (crdt-test--wait "the reply" (lambda () (equal (with-current-buffer buffer (buffer-string))
                                                         "aXbcY")))
          (should-not (buffer-local-value 'crdt--durable buffer)))
      (let ((crdt-confirm-disconnect nil))
        (when client (crdt--stop-session client))
        (crdt--stop-session server)))))

(ert-deftest crdt-test-org-simultaneous ()
  "Everybody comes back at the same moment after doing the same thing."
  (crdt-test--with-server ("* TODO milk\n* TODO eggs\n")
    (let ((clients (mapcar #'crdt-test--new-client '("a" "b" "c"))))
      (mapc #'crdt-test--disconnect clients)
      (dolist (client clients) (crdt-test--replace client "TODO milk" "DONE milk"))
      (mapc #'crdt-test--allow clients)
      (should (equal (crdt-test--converge clients) "* DONE milk\n* TODO eggs\n")))))

(ert-deftest crdt-test-org-external ()
  "The server also does this when something else changes the file."
  (crdt-test--with-server ("* TODO milk\n* TODO eggs\n")
    (let ((a (crdt-test--new-client "a")))
      (crdt-test--disconnect a)
      (crdt-test--kill-server)
      (crdt-test--write "* DONE milk\n* TODO eggs\n")
      (crdt-test--start-server)
      (crdt-test--replace a "TODO milk" "DONE milk")
      (crdt-test--restart-with-edits a)
      (should (equal (crdt-test--converge (list a)) "* DONE milk\n* TODO eggs\n")))))

(defun crdt-test--restart-with-edits (client)
  "Crash CLIENT and start it again, so that it has to use its journal."
  (crdt-test--crash client)
  (crdt-test--restart client))

(ert-deftest crdt-test-org-changed-back ()
  "Retyping the same text doesn't leave it behind when somebody else deletes it."
  (dolist (order '((change delete) (delete change)))
    (crdt-test--with-server ("* TODO a\ntext\n* TODO b\n")
      (let ((clients (mapcar (lambda (name) (cons name (crdt-test--new-client (symbol-name name))))
                             '(change delete))))
        (pcase-dolist (`(,_ . ,client) clients) (crdt-test--disconnect client))
        (crdt-test--replace (alist-get 'change clients) "TODO" "DONE")
        (crdt-test--replace (alist-get 'change clients) "DONE" "TODO")
        (crdt-test--replace (alist-get 'delete clients) "* TODO a\ntext\n" "")
        (dolist (name order)
          (let ((client (alist-get name clients)))
            (crdt-test--reconnect client)
            (crdt-test--converge (list client))))
        (should (equal (crdt-test--converge (mapcar #'cdr clients)) "* TODO b\n"))))))

(ert-deftest crdt-test-org-deleted-and-renamed ()
  "If one deletes a heading, one renames it, and one edits it, nothing is lost."
  (pcase-dolist
      (`(,order ,expected)
       '(((rename edit delete) "* TODO new\n1 two\nmore\nedit\n* TODO b\n")
         ((delete edit rename) "* TODO new\n1 two\nmore\nedit\n* TODO b\n")
         ;; the last one can't know that it's the same heading
         ((delete rename edit) "* TODO a\none two\nedit\n* TODO new\n1 two\nmore\n* TODO b\n")))
    (crdt-test--with-server ("* TODO a\none two\n* TODO b\n")
      (let ((clients (mapcar (lambda (name) (cons name (crdt-test--new-client (symbol-name name))))
                             '(delete rename edit))))
        (pcase-dolist (`(,_ . ,client) clients) (crdt-test--disconnect client))
        (crdt-test--replace (alist-get 'delete clients) "* TODO a\none two\n" "")
        (crdt-test--replace (alist-get 'rename clients) "two\n" "two\nmore\n")
        (crdt-test--replace (alist-get 'rename clients) "one" "1")
        (crdt-test--replace (alist-get 'rename clients) "TODO a" "TODO new")
        (crdt-test--replace (alist-get 'edit clients) "two\n" "two\nedit\n")
        (dolist (name order)
          (let ((client (alist-get name clients)))
            (crdt-test--reconnect client)
            (crdt-test--converge (list client))))
        (should (equal (crdt-test--converge (mapcar #'cdr clients)) expected))))))

(ert-deftest crdt-test-org-random-network ()
  "Make random edits to an Org file while offline, and reconnect all at once."
  (let ((seed (string-to-number (or (getenv "CRDT_TEST_SEED") "1")))
        (rounds (string-to-number (or (getenv "CRDT_TEST_ROUNDS") "8")))
        (crdt-test--word 0))
    (crdt-test--seed seed)
    (crdt-test--with-server ((crdt-test--random-org-file))
      (let ((clients (mapcar #'crdt-test--new-client '("a" "b" "c"))))
        (dotimes (_ rounds)
          (let ((base (crdt-test--converge clients)))
            (setq crdt-test--moved nil)
            (mapc #'crdt-test--disconnect clients)
            (dolist (client clients)
              (with-current-buffer (crdt-test-client-buffer client)
                (dotimes (_ (random 5)) (crdt-test--random-org-edit)))
              (when (= 0 (random 4))
                (crdt-test--crash client)
                (crdt-test--restart client t)))
            (let ((versions (mapcar #'crdt-test--text clients)))
              (mapc #'crdt-test--allow clients)
              (let ((result (crdt-test--converge clients)))
                (ert-info ((format "BASE\n%s\nVERSIONS\n%s\nRESULT\n%s"
                                   base (string-join versions "\n----\n") result))
                  ;; conflicts from earlier rounds repeat some words
                  (if (string-match-p "CONFLICT" base)
                      (dolist (word (mapcan #'crdt-test--words versions))
                        (unless (member word (crdt-test--words base))
                          (should (member word (crdt-test--words result)))))
                    (crdt-test--check-words base result versions)))))))))))

;;; Files

(defvar org-agenda-files)
(defvar org-id-track-globally)
(defvar org-refile-targets)
(defvar org-agenda-window-setup)
(defvar org-capture-bookmark)
(defvar org-refile-use-cache)
(defvar org-bookmark-names-plist)
(defvar org-capture-templates)

(cl-defmacro crdt-test--with-files ((text) &rest body)
  "Run BODY after connecting to a server which shares TEXT.
`path' is the file it appears in, `other' an unrelated one, `place' the place."
  (declare (indent 1))
  `(crdt-test--with-server (,text "hunter2")
     (let* ((crdt-files--list nil)
            (crdt-files-save-delay 0.05)
            (crdt-offline-save-delay 0.05)
            (crdt-offline-directory (crdt-test--file "client"))
            (directory (crdt-test--file "files/"))
            (path (expand-file-name "shared.org" directory))
            (other (crdt-test--file "private.org"))
            (org-agenda-files (list directory other))
            (org-id-track-globally nil)
            (enable-local-variables nil)
            (place (crdt-files-add directory (crdt-test--url)
                                   :password-command '("printf" "hunter2\\nuser: x\\n"))))
       (ignore place)
       (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest args) (error "Asked: %S" args)))
                 ((symbol-function 'y-or-n-p) (lambda (&rest args) (error "Asked: %S" args)))
                 ((symbol-function 'read-passwd) (lambda (&rest args) (error "Asked: %S" args)))
                 ((symbol-function 'ask-user-about-supersession-threat)
                  (lambda (&rest args) (error "Asked: %S" args))))
         (let ((coding-system-for-write 'utf-8-unix))
           (write-region "* TODO private\n" nil other nil 'silent))
         (unwind-protect (progn ,@body)
           (let ((buffer (find-buffer-visiting other)))
             (when buffer (with-current-buffer buffer
                            (set-buffer-modified-p nil) (kill-buffer)))))))))

(defun crdt-test--files-wait (path text)
  "Wait until the file at PATH, its buffer and the server have the same, with TEXT."
  (crdt-test--wait
   (format "%s in the file" text)
   (lambda ()
     (let ((server (crdt-test--server-text)) (buffer (get-file-buffer path)))
       (and (string-search text server)
            (equal server (crdt-durable--read-file path))
            (or (not buffer)
                (and (not (buffer-modified-p buffer))
                     (equal server (with-current-buffer buffer
                                     (save-restriction (widen) (buffer-string)))))))))))

(ert-deftest crdt-test-files ()
  "Shared buffers can be used like files."
  (crdt-test--with-files ("* TODO ä\n* b\n")
    ;; nothing there yet, and it doesn't make a file which isn't shared
    (should-error (find-file-noselect path) :type 'user-error)
    ;; that has connected it
    (crdt-test--wait "the file" (lambda () (file-exists-p path)))
    (crdt-test--files-wait path "ä")
    (let ((buffer (find-file-noselect path)))
      (should (eq buffer (find-file-noselect (abbreviate-file-name path) nil nil t)))
      (should (eq buffer (find-buffer-visiting path)))
      (with-current-buffer buffer
        (should (equal (buffer-name) "shared.org"))
        (should (derived-mode-p 'org-mode))
        (should-not buffer-read-only)
        (goto-char (point-max))
        (insert "* c\n")
        (save-buffer)
        (should-not (buffer-modified-p))
        (should (string-search "* c\n" (crdt-durable--read-file path)))
        (crdt-test--files-wait path "* c\n")
        ;; the major mode doesn't matter
        (fundamental-mode) (org-mode)
        (should (equal buffer-file-name path))
        (insert "* d\n")
        (crdt-test--files-wait path "* d\n"))
      ;; what exiting Emacs does
      (with-current-buffer buffer
        (insert "* d2\n")
        (save-some-buffers)
        (should-not (buffer-modified-p)))
      (crdt-test--files-wait path "* d2\n")
      ;; someone writes to the copy
      (set-file-modes path #o600)
      (write-region "nonsense" nil path nil 'silent)
      (with-current-buffer buffer (insert "* e\n") (save-buffer))
      (crdt-test--files-wait path "* e\n")
      (should-error (find-file-noselect (concat directory "new.org")) :type 'user-error)
      ;; killing it doesn't ask anything, and it can be opened again
      (with-current-buffer buffer (insert "* f\n"))
      (should (kill-buffer buffer))
      (should-not (buffer-live-p buffer))
      (should (string-search "* f\n" (crdt-durable--read-file path)))
      (setq buffer (find-file-noselect path))
      (with-current-buffer buffer (should (string-search "* f\n" (buffer-string))))
      (crdt-test--files-wait path "* f\n")
      ;; stop sharing
      (crdt--stop-session (buffer-local-value 'crdt--session buffer))
      (should-not (buffer-file-name buffer))
      (kill-buffer buffer))))

(ert-deftest crdt-test-files-offline ()
  "The offline copy is used until we're connected, without asking for anything."
  (crdt-test--with-files ("* TODO a\n")
    (crdt-files-connect)
    (crdt-test--wait "the file" (lambda () (file-exists-p path)))
    (crdt-test--files-wait path "a")
    (let ((buffer (find-file-noselect path)))
      (with-current-buffer buffer (crdt-durable--save))
      ;; like restarting Emacs
      (crdt--stop-session (buffer-local-value 'crdt--session buffer))
      (kill-buffer buffer))
    (setq place (crdt-files-add directory (crdt-test--url)
                                :password-command '("printf" "hunter2")))
    (let ((buffer (find-file-noselect path)) state)
      (with-current-buffer buffer
        (setq state crdt--durable)
        (goto-char (point-max))
        (insert "* offline\n")
        (save-buffer)
        (crdt-test--settle 0.5)
        (should-not (crdt-durable--state-attached state))
        (should-not (string-search "offline" (crdt-test--server-text)))
        (should (string-search "offline" (crdt-durable--read-file path)))
        ;; the user looks at it
        (set-window-buffer (selected-window) buffer)
        (run-hook-with-args 'window-buffer-change-functions (selected-window))
        (crdt-test--files-wait path "* offline\n")))))

(ert-deftest crdt-test-files-unsent ()
  "Edits which weren't sent before Emacs was closed are sent once it's back."
  (crdt-test--with-files ("* TODO a\n")
    (crdt-files-connect)
    (crdt-test--wait "the file" (lambda () (file-exists-p path)))
    (crdt-test--files-wait path "a")
    (let ((buffer (find-file-noselect path)))
      (with-current-buffer buffer
        (delete-process (crdt--session-network-process crdt--session))
        (crdt-test--wait "going offline" #'crdt-durable--detached-p)
        (goto-char (point-max))
        (insert "* unsent\n")
        (crdt-durable--save))
      (crdt--stop-session (buffer-local-value 'crdt--session buffer))
      (kill-buffer buffer))
    (should-not (string-search "unsent" (crdt-test--server-text)))
    (setq place (crdt-files-add directory (crdt-test--url)
                                :password-command '("printf" "hunter2")))
    ;; without opening it
    (crdt-files--connect place)
    (crdt-test--files-wait path "* unsent\n")))

(ert-deftest crdt-test-files-password-fails ()
  "If there's no password, say so once, and try again when asked to."
  (crdt-test--with-files ("* a\n")
    (setf (crdt-files--place-password-command place) '("false"))
    (crdt-files--connect place)
    (crdt-test--wait "the command" (lambda () (not (process-live-p (crdt-files--place-process place)))))
    (crdt-files--connect place)
    (should-not (process-live-p (crdt-files--place-process place)))
    (setf (crdt-files--place-password-command place) '("/does/not/exist"))
    (crdt-files-connect)
    (setf (crdt-files--place-password-command place) '("printf" "hunter2"))
    (crdt-files-connect)
    (crdt-test--wait "the file" (lambda () (file-exists-p path)))))

(ert-deftest crdt-test-files-org ()
  "Org finds things in shared files, and can put something there."
  (require 'org-agenda) (require 'org-refile) (require 'org-capture)
  (crdt-test--with-files ("* TODO shared\n* Inbox\n* TODO last\n")
    (crdt-files-connect)
    (crdt-test--wait "the file" (lambda () (file-exists-p path)))
    (crdt-test--files-wait path "shared")
    (let ((buffer (find-file-noselect path))
          (org-refile-targets '((org-agenda-files :maxlevel . 3)))
          (org-agenda-window-setup 'current-window)
          (org-capture-bookmark nil) (org-refile-use-cache nil)
          (org-bookmark-names-plist nil))
      (save-window-excursion
        (org-todo-list)
        (should (string-search "shared" (buffer-string)))
        (should (string-search "private" (buffer-string)))
        ;; changing it from the agenda
        (goto-char (point-min)) (search-forward "TODO last")
        (org-agenda-todo "DONE")
        (kill-buffer))
      (crdt-test--files-wait path "DONE last")
      (with-current-buffer (find-file-noselect other)
        (let ((target (cl-find "Inbox" (org-refile-get-targets) :key #'car :test #'equal)))
          (should target)
          (goto-char (point-min))
          (org-refile nil nil target)))
      (crdt-test--files-wait path "** TODO private\n")
      ;; and out of it again
      (with-current-buffer buffer
        (goto-char (point-min)) (search-forward "shared")
        (org-refile nil nil (list "x" other nil nil)))
      (crdt-test--files-wait path "* Inbox\n")
      (should-not (string-search "shared" (crdt-test--server-text)))
      ;; this uses an indirect buffer
      (dolist (type '(entry item plain))
        (let ((org-capture-templates
               `(("x" "x" ,type (file+headline ,path "Inbox") "- captured %?"
                  :kill-buffer ,(eq type 'item)))))
          (when (eq type 'entry)
            (setf (nth 4 (car org-capture-templates)) "* TODO captured %?"))
          (save-window-excursion
            (org-capture nil "x")
            (should (buffer-base-buffer))
            (insert (format "a%s" type))
            (crdt-test--settle 0.1)
            (insert "b")
            (org-capture-finalize)))
        (setq buffer (find-file-noselect path))
        (crdt-test--files-wait path (format "captured a%sb" type)))
      ;; aborted
      (let ((org-capture-templates `(("x" "x" entry (file ,path) "* gone %?")))
            (before (crdt-test--server-text)))
        (save-window-excursion (org-capture nil "x") (insert "x") (org-capture-kill))
        (crdt-test--wait "nothing" (lambda () (equal before (crdt-test--server-text)))))
      ;; edits from both sides of an indirect buffer
      (with-current-buffer (make-indirect-buffer buffer "indirect" t)
        (goto-char (point-min)) (insert "* from indirect\n")
        (org-mode)
        (insert "* again\n")
        (with-current-buffer buffer (goto-char (point-max)) (insert "* from base\n"))
        (kill-buffer))
      (crdt-test--files-wait path "* from base\n")
      (should (string-prefix-p "* from indirect\n* again\n" (crdt-test--server-text)))
      (with-current-buffer buffer (crdt-test--verify-ids)))))

;;; Phones
;; `crdt-test-phone' simulates Syncthing between the server's directory and a
;; phone. Everything runs in this Emacs, without a network or timers, so a seed
;; always does the same.

(cl-defstruct crdt-test-phone
  server directory                      ; the server's and the phone's directory
  server-files phone-files              ; what Syncthing knows about each side
  (clock 0))

(cl-defstruct crdt-test-synced text (server 0) (phone 0) time by)

(defun crdt-test--read (path)
  (crdt-durable--read-file path))

(defun crdt-test--put (path text)
  (let ((coding-system-for-write 'utf-8-unix) (temp (crdt-test--file "temp")))
    (write-region text nil temp nil 'silent)
    (rename-file temp path t)))

(defun crdt-test--side (phone side)
  "Return the directory of SIDE of PHONE, and what Syncthing knows about it."
  (if (eq side 'server)
      (cons (crdt-test-phone-server phone) (crdt-test-phone-server-files phone))
    (cons (crdt-test-phone-directory phone) (crdt-test-phone-phone-files phone))))

(defun crdt-test--scan (phone side)
  "Let Syncthing notice what changed on SIDE."
  (pcase-let ((`(,directory . ,known) (crdt-test--side phone side)))
    (dolist (name (delete-dups (append (hash-table-keys known)
                                       (directory-files directory nil "\\`[^.]"))))
      (let ((text (crdt-test--read (expand-file-name name directory)))
            (file (gethash name known)) (path (expand-file-name name directory)))
        (unless (and (equal text (and file (crdt-test-synced-text file)))
                     ;; it also notices if the same thing was written again
                     (or (not text) (crdt-test--time path)))
          (setq file (if file (copy-crdt-test-synced file) (make-crdt-test-synced)))
          (setf (crdt-test-synced-text file) text
                (crdt-test-synced-by file) side
                (crdt-test-synced-time file)
                (or (and text (crdt-test--time path))
                    (cl-incf (crdt-test-phone-clock phone))))
          (if (eq side 'server)
              (cl-incf (crdt-test-synced-server file))
            (cl-incf (crdt-test-synced-phone file)))
          (puthash name file known)
          (when text (crdt-test--set-time path (crdt-test-synced-time file))))))))

(defun crdt-test--set-time (path time)
  "Syncthing keeps the time of files. Use our own clock for that."
  (set-file-times path time))

(defun crdt-test--time (path)
  "Return the time of PATH if that's from our clock, not the real one."
  (let ((time (floor (float-time (file-attribute-modification-time (file-attributes path))))))
    (and (< time 1000000000) time)))

(defun crdt-test--pull (phone side)
  "Let Syncthing on SIDE get what it knows about the other side."
  (pcase-let ((`(,directory . ,known) (crdt-test--side phone side))
              (`(,_ . ,other) (crdt-test--side phone (if (eq side 'server) 'phone 'server))))
    (dolist (name (hash-table-keys other))
      (let* ((new (gethash name other))
             (old (or (gethash name known) (make-crdt-test-synced :time 0)))
             (path (expand-file-name name directory))
             (has-news (or (> (crdt-test-synced-server new) (crdt-test-synced-server old))
                           (> (crdt-test-synced-phone new) (crdt-test-synced-phone old))))
             (concurrent (and has-news
                              (or (< (crdt-test-synced-server new) (crdt-test-synced-server old))
                                  (< (crdt-test-synced-phone new) (crdt-test-synced-phone old)))))
             (wins (or (not concurrent)
                       (cond ((not (crdt-test-synced-text new)) nil)
                             ((not (crdt-test-synced-text old)) t)
                             (t (> (crdt-test-synced-time new) (crdt-test-synced-time old)))))))
        (when (and has-news wins
                   ;; otherwise, it has to be scanned first
                   (equal (crdt-test--read path) (crdt-test-synced-text old))
                   (or (not (crdt-test-synced-text old)) (crdt-test--time path)))
          (setq new (copy-crdt-test-synced new))
          (when concurrent
            (setf (crdt-test-synced-server new) (max (crdt-test-synced-server new)
                                                     (crdt-test-synced-server old))
                  (crdt-test-synced-phone new) (max (crdt-test-synced-phone new)
                                                    (crdt-test-synced-phone old)))
            (when (and (crdt-test-synced-text old)
                       (not (equal (crdt-test-synced-text old) (crdt-test-synced-text new)))
                       (not (string-search ".sync-conflict-" name)))
              (rename-file path (expand-file-name
                                 (format "%s.sync-conflict-20260101-%06d-%s.org"
                                         (file-name-sans-extension name)
                                         (cl-incf (crdt-test-phone-clock phone))
                                         (if (eq (crdt-test-synced-by old) 'server)
                                             "SERVER0" "PHONE00"))
                                 directory))))
          (if (crdt-test-synced-text new)
              (progn (crdt-test--put path (crdt-test-synced-text new))
                     (crdt-test--set-time path (crdt-test-synced-time new)))
            (when (file-exists-p path) (delete-file path)))
          (puthash name new known))))))

(defun crdt-test--sync-phone (phone)
  "Let Syncthing do everything there is to do."
  (dotimes (_ 3)
    (dolist (side '(server phone))
      (crdt-test--scan phone 'server)
      (crdt-test--scan phone 'phone)
      (crdt-test--pull phone side))))

(defvar crdt-test--phone-session nil)
(defvar crdt-test--phone-names '("phone") "Phones known to the server.")

(defun crdt-test--make-phone (name)
  (make-directory (crdt-test--file name) t)
  (make-crdt-test-phone
   :server (crdt-test--file (concat "for-" name)) :directory (crdt-test--file name)
   :server-files (make-hash-table :test 'equal)
   :phone-files (make-hash-table :test 'equal)))

(defun crdt-test--open-phone-server ()
  "Start sharing in this Emacs, or do so again."
  (let ((crdt-phone-interval 1000))
    (setq crdt-test--phone-session
          (condition-case nil
              (crdt-new-session crdt-test--port nil nil "s" '(crdt-write-access-fcaps))
            ;; another test took the port
            (file-error
             (setq crdt-test--port (crdt-test--free-port))
             (crdt-new-session crdt-test--port nil nil "s" '(crdt-write-access-fcaps)))))
    (crdt-durable-enable-server crdt-test--phone-session (crdt-test--file "state"))
    (prog1 (crdt-durable-share-file (crdt-test--shared-file) crdt-test--phone-session)
      (dolist (name crdt-test--phone-names)
        (crdt-phone-add crdt-test--phone-session name
                        (crdt-test--file (concat "for-" name)))))))

(defun crdt-test--close-phone-server ()
  "Lose everything that wasn't written to disk."
  (dolist (buffer (crdt-durable--buffers crdt-test--phone-session))
    (cl-letf (((symbol-function 'crdt-durable--save) #'ignore))
      (crdt--stop-session crdt-test--phone-session))
    (with-current-buffer buffer (set-buffer-modified-p nil) (kill-buffer))))

(cl-defmacro crdt-test--with-phone ((text) &rest body)
  "Run BODY with `phones', and a `buffer' which contains the shared TEXT.
`phone' is the first one."
  (declare (indent 1))
  `(let* ((crdt-test--root (make-temp-file "crdt-test-" t))
          (crdt-test--port (crdt-test--free-port))
          (inhibit-message t)
          (phones (mapcar #'crdt-test--make-phone crdt-test--phone-names))
          (phone (car phones))
          buffer)
     (unwind-protect
         (progn
           (crdt-test--write ,text)
           (setq buffer (crdt-test--open-phone-server))
           (apply #'crdt-test--phone-round phones)
           ,@body)
       (ignore-errors (crdt-test--close-phone-server))
       (delete-directory crdt-test--root t))))

(defun crdt-test--phone-server-sync ()
  "Let the server do its part."
  (cl-letf (((symbol-function 'message)
             (lambda (format &rest args)
               (when (and format (string-prefix-p "Can't" format))
                 (error "%s" (apply #'format format args))))))
    (crdt-phone--sync-all crdt-test--phone-session t)))

(defun crdt-test--phone-round (&rest phones)
  "Synchronize everything with PHONES until nothing changes."
  (dotimes (_ (* 4 (length phones)))
    (crdt-test--phone-server-sync)
    (mapc #'crdt-test--sync-phone phones)))

(defun crdt-test--phone-path (phone &optional name)
  (expand-file-name (or name "shared.org") (crdt-test-phone-directory phone)))

(defun crdt-test--phone-text (phone)
  (crdt-test--read (crdt-test--phone-path phone)))

(defun crdt-test--phone-conflict (phone)
  "Return the path of the conflict file the user sees, if any."
  (let ((files (directory-files (crdt-test-phone-directory phone) t "sync-conflict")))
    (should (<= (length files) 1))
    (when files (should (string-search "-MERGE00.org" (car files))))
    (car files)))

(defun crdt-test--buffer-replace (buffer from to)
  (with-current-buffer buffer
    (goto-char (point-min))
    (search-forward from)
    (replace-match to t t)))

(defun crdt-test--buffer-text (buffer)
  (with-current-buffer buffer
    (buffer-substring-no-properties (point-min) (point-max))))

(ert-deftest crdt-test-phone-simple ()
  "Edits go both ways, and are merged if both changed something."
  (crdt-test--with-phone ("* TODO a\n* TODO b\n* TODO c\n")
    (should (equal (crdt-test--phone-text phone) "* TODO a\n* TODO b\n* TODO c\n"))
    (crdt-test--put (crdt-test--phone-path phone) "* DONE a\n* TODO b\n* TODO c\n")
    (crdt-test--phone-round phone)
    (should (equal (crdt-test--buffer-text buffer) "* DONE a\n* TODO b\n* TODO c\n"))
    ;; both, while the phone is offline
    (dolist (server-first '(t nil))
      (let ((edit (lambda () (crdt-test--buffer-replace buffer "TODO b" "TODO b!")
                    (crdt-test--phone-server-sync) (crdt-test--scan phone 'server))))
        (when server-first (funcall edit))
        (crdt-test--put (crdt-test--phone-path phone)
                        (string-replace "* TODO c" "* TODO c?" (crdt-test--phone-text phone)))
        (crdt-test--scan phone 'phone)
        (unless server-first (funcall edit)))
      (crdt-test--phone-round phone)
      (should-not (crdt-test--phone-conflict phone)))
    (should (equal (crdt-test--buffer-text buffer) "* DONE a\n* TODO b!!\n* TODO c??\n"))
    (should (equal (crdt-test--phone-text phone) "* DONE a\n* TODO b!!\n* TODO c??\n"))
    ;; undoing exactly what was added isn't mistaken for an old version
    (crdt-test--buffer-replace buffer "* TODO c??\n" "* TODO c??\n* TODO d\n")
    (crdt-test--phone-round phone)
    (crdt-test--put (crdt-test--phone-path phone) "* DONE a\n* TODO b!!\n* TODO c??\n")
    (crdt-test--phone-round phone)
    (should (equal (crdt-test--buffer-text buffer) "* DONE a\n* TODO b!!\n* TODO c??\n"))
    ;; the phone can't delete the whole file
    (delete-file (crdt-test--phone-path phone))
    (crdt-test--phone-round phone)
    (should (equal (crdt-test--phone-text phone) "* DONE a\n* TODO b!!\n* TODO c??\n"))))

(ert-deftest crdt-test-phone-conflict ()
  "The user can decide about conflicts on the phone."
  (dolist (choice '(current copy both copy-first))
    (dolist (phone-last '(t nil))
      (crdt-test--with-phone ("* TODO call mom\n* TODO other\n")
        (let ((edits (list (lambda ()
                             (crdt-test--buffer-replace buffer "mom" "mom on friday")
                             (crdt-test--phone-server-sync)
                             (crdt-test--scan phone 'server))
                           (lambda ()
                             (crdt-test--put (crdt-test--phone-path phone)
                                             "* TODO call mom on saturday\n* TODO other\n")
                             (crdt-test--scan phone 'phone)))))
          (mapc #'funcall (if phone-last edits (reverse edits))))
        (crdt-test--phone-round phone)
        ;; nobody else has to deal with it
        (should (equal (crdt-test--buffer-text buffer)
                       "* TODO call mom on friday\n* TODO other\n"))
        (should (equal (crdt-test--phone-text phone)
                       "* TODO call mom on friday\n* TODO other\n"))
        (should (equal (crdt-test--read (crdt-test--phone-conflict phone))
                       "* TODO call mom on saturday\n* TODO other\n"))
        ;; it's kept up to date, also by a server which was restarted
        (crdt-test--close-phone-server)
        (setq buffer (crdt-test--open-phone-server))
        (crdt-test--buffer-replace buffer "other" "another")
        (crdt-test--phone-round phone)
        (should (equal (crdt-test--read (crdt-test--phone-conflict phone))
                       "* TODO call mom on saturday\n* TODO another\n"))
        (let ((copy (crdt-test--phone-conflict phone))
              (friday "* TODO call mom on friday\n")
              (saturday "* TODO call mom on saturday\n")
              (rest "* TODO another\n"))
          (pcase choice
            ('copy (crdt-test--put (crdt-test--phone-path phone) (concat saturday rest)))
            ('copy-first
             ;; the conflict file is still there when the server sees the change
             (crdt-test--put (crdt-test--phone-path phone) (concat saturday rest))
             (crdt-test--sync-phone phone)
             (crdt-test--phone-server-sync))
            ('both (crdt-test--put (crdt-test--phone-path phone)
                                   (concat friday saturday rest))))
          (delete-file copy)
          (crdt-test--phone-round phone)
          (should (equal (crdt-test--buffer-text buffer)
                         (pcase choice
                           ('current (concat friday rest))
                           ('both (concat friday saturday rest))
                           (_ (concat saturday rest)))))
          (should (equal (crdt-test--phone-text phone) (crdt-test--buffer-text buffer)))
          (should-not (crdt-test--phone-conflict phone)))))))

(ert-deftest crdt-test-phone-unknown-copy ()
  "If there's a file we know nothing about, ask instead of overwriting anything."
  (crdt-test--with-phone ("* a\n* b\n")
    (crdt-test--close-phone-server)
    ;; the server loses its history
    (delete-directory (crdt-test--file "state") t)
    (crdt-test--put (crdt-test--phone-path phone) "* a\n* c\n")
    (crdt-test--sync-phone phone)
    (setq buffer (crdt-test--open-phone-server))
    (crdt-test--phone-round phone)
    (should (equal (crdt-test--buffer-text buffer) "* a\n* b\n"))
    (should (equal (crdt-test--read (crdt-test--phone-conflict phone)) "* a\n* c\n"))))

(ert-deftest crdt-test-phone-race ()
  "Syncthing can replace the file at the worst moment."
  (crdt-test--with-phone ("* a\n* b\n")
    (let ((write (symbol-function 'crdt-phone--write)) done)
      (crdt-test--buffer-replace buffer "* a" "* a1")
      (cl-letf (((symbol-function 'crdt-phone--write)
                 (lambda (&rest args)
                   (prog1 (apply write args)
                     (unless done
                       (setq done t)
                       (crdt-test--put (crdt-test--phone-path phone) "* a\n* b1\n")
                       (crdt-test--sync-phone phone))))))
        (crdt-test--phone-server-sync))
      (should done)
      (crdt-test--phone-round phone)
      (should (equal (crdt-test--buffer-text buffer) "* a1\n* b1\n"))
      (should (equal (crdt-test--phone-text phone) "* a1\n* b1\n")))))

(ert-deftest crdt-test-phone-pass-on ()
  "What one phone did gets to the others without waiting, unlike typing."
  (dolist (order '(nil t))
    (let ((crdt-test--phone-names '("phone" "phone2")))
      (crdt-test--with-phone ("* TODO a\n* TODO b\n")
        (let* ((crdt-phone-delay 1000) (crdt-phone-max-delay 1000)
               (crdt-phone-conflict-delay 1000)
               (other (cadr phones)))
          ;; one of them is after the other in the server's list
          (when order (cl-rotatef phone other))
          (crdt-test--buffer-replace buffer "TODO b" "TODO b1")
          (crdt-phone--sync-all crdt-test--phone-session)
          (mapc #'crdt-test--sync-phone phones)
          (should (equal (crdt-test--phone-text phone) "* TODO a\n* TODO b\n"))
          (crdt-test--put (crdt-test--phone-path phone) "* TODO a1\n* TODO b\n")
          (crdt-test--sync-phone phone)
          (crdt-phone--sync-all crdt-test--phone-session)
          (mapc #'crdt-test--sync-phone phones)
          (dolist (each phones)
            (should (equal (crdt-test--phone-text each) "* TODO a1\n* TODO b1\n")))
          ;; it doesn't make us look too early at how a conflict is resolved
          (crdt-test--put (crdt-test--phone-path other) "* TODO a1 there\n* TODO b1\n")
          (crdt-test--scan other 'phone)
          (crdt-test--buffer-replace buffer "a1" "a1 here")
          (apply #'crdt-test--phone-round phones)
          (crdt-phone--sync-all crdt-test--phone-session)
          (let ((conflict (crdt-test--phone-conflict other)))
            (should conflict)
            (should-not (crdt-test--phone-conflict phone))
            (crdt-test--put (crdt-test--phone-path other) "* TODO a1 there\n* TODO b1\n")
            (crdt-test--sync-phone other)
            (crdt-test--put (crdt-test--phone-path phone) "* TODO a1 here\n* TODO b2\n")
            (crdt-test--sync-phone phone)
            (crdt-phone--sync-all crdt-test--phone-session)
            (should (equal (crdt-test--buffer-text buffer) "* TODO a1 here\n* TODO b2\n"))
            (delete-file conflict)
            (crdt-test--sync-phone other)
            (apply #'crdt-test--phone-round phones)
            (dolist (each phones)
              (should (equal (crdt-test--phone-text each) "* TODO a1 there\n* TODO b2\n"))
              (should-not (crdt-test--phone-conflict each)))))))))

(ert-deftest crdt-test-phone-stale-app ()
  "An app overwrites the file with an edit of an older version it had open."
  (cl-flet ((run (start edits written result &optional conflict)
              (ert-info ((format "%S" (list start edits written)))
                (crdt-test--with-phone (start)
                  (dolist (text edits)
                    (with-current-buffer buffer
                      (replace-region-contents (point-min) (point-max) (lambda () text)))
                    (crdt-test--phone-round phone))
                  (should (equal (crdt-test--phone-text phone) (car (last edits))))
                  (crdt-test--put (crdt-test--phone-path phone) written)
                  (crdt-test--phone-round phone)
                  (should (equal (crdt-test--buffer-text buffer) result))
                  (let ((file (crdt-test--phone-conflict phone)))
                    (should (equal conflict (and file (crdt-test--read file)))))))))
    ;; it didn't know about what was added, changed or deleted
    (run "* TODO a\n* TODO b\n" '("* TODO a\n* TODO b\n* TODO new\n")
         "* DONE a\n* TODO b\n" "* DONE a\n* TODO b\n* TODO new\n")
    (run "* TODO a\n* TODO b\n" '("* TODO a\n* TODO b\n* TODO n\n" "* TODO a\n* TODO b\n* TODO n\n* m\n")
         "* TODO a!\n* TODO b\n" "* TODO a!\n* TODO b\n* TODO n\n* m\n")
    (run "* TODO a\n* TODO b\n" '("* TODO a\n* TODO b\n* TODO n\n" "* TODO a\n* TODO b\n* TODO n\n* m\n")
         "* TODO a!\n* TODO b\n* TODO n\n" "* TODO a!\n* TODO b\n* TODO n\n* m\n")
    (run "* TODO a\n* TODO b\n" '("* DONE a\n* TODO b\n")
         "* TODO a\n* TODO b!\n" "* DONE a\n* TODO b!\n")
    (run "* TODO a\n* TODO b\n* TODO c\n" '("* TODO a\n* TODO c\n")
         "* TODO a\n* TODO b\n* DONE c\n" "* TODO a\n* DONE c\n")
    (run "* TODO call mom\n" '("* TODO call mom on friday\n")
         "* TODO call mom soon\n" "* TODO call mom on friday\n" "* TODO call mom soon\n")
    ;; it did
    (run "* TODO a\n* TODO b\n" '("* TODO a\n* TODO b\n* TODO new\n")
         "* TODO a\n* TODO b\n" "* TODO a\n* TODO b\n")
    (run "* TODO a\n" '("* TODO a\n* TODO ne\n" "* TODO a\n* TODO new\n")
         "* TODO a\n" "* TODO a\n")
    (run "* TODO a\n* TODO b\n" '("* DONE a\n* TODO b\n")
         "* TODO a\n* TODO b\n" "* TODO a\n* TODO b\n")
    (run "* TODO a\n* TODO b\n" '("* TODO a\n* TODO b\n* TODO n\n* TODO m\n")
         "* DONE a\n* TODO b\n* TODO m\n" "* DONE a\n* TODO b\n* TODO m\n")
    (run "* TODO a\n* TODO b\n" '("* DONE a\n* TODO b\n" "* DONE a\n* TODO b\n* TODO n\n")
         "* TODO a\n* TODO b\n* TODO n\n" "* TODO a\n* TODO b\n* TODO n\n")
    (run "* TODO call mom\n* TODO b\n" '("* TODO call mom on friday\n* TODO b\n")
         "* TODO call mom on friday at 5\n* TODO b\n" "* TODO call mom on friday at 5\n* TODO b\n")
    (run "* TODO a\n" '("* TODO a\n* TODO buy milk\n")
         "* TODO a\n* TODO buy oat milk\n" "* TODO a\n* TODO buy oat milk\n")
    (run "* TODO a\n* TODO b\n" '("* TODO a\nSCHEDULED: <2026-12-28 Mon>\n* TODO b\n"
                                  "* TODO a\nSCHEDULED: <2026-12-29 Tue>\n* TODO b\n")
         "* TODO a\nSCHEDULED: <2026-12-30 Wed>\n* TODO b\n"
         "* TODO a\nSCHEDULED: <2026-12-30 Wed>\n* TODO b\n")))

(defun crdt-test--track-edit (function text must)
  "Return the result of calling FUNCTION in a buffer with TEXT.
MUST is a hash table with the words which have to survive. Update that."
  (with-temp-buffer
    (insert text)
    (let ((before (crdt-test--words text)) after)
      (funcall function)
      (setq after (crdt-test--words (buffer-string)))
      (crdt-test--track-words before after must)
      (buffer-string))))

(defun crdt-test--track-words (before after must)
  (dolist (word before)
    ;; notes about conflicts can repeat words
    (when (< (cl-count word after :test #'equal) (cl-count word before :test #'equal))
      (puthash word 'deleted must)))
  (dolist (word after)
    (unless (or (member word before) (gethash word must)) (puthash word 'added must))))

;;; Tasks

(defun crdt-test--task-request (&rest request)
  "Send REQUEST, a plist, to the socket, and return the reply."
  (let* ((reply "")
         (process (make-network-process
                   :name "tasks" :family 'local :service (crdt-test--file "tasks")
                   :coding 'binary :noquery t
                   :filter (lambda (_ string) (setq reply (concat reply string))))))
    (unwind-protect
        (let ((line (concat (json-serialize request) "\n")))
          ;; it doesn't have to arrive in one piece
          (process-send-string process (substring line 0 5))
          (crdt-test--settle 0.01)
          (process-send-string process (substring line 5))
          (crdt-test--wait "a reply" (lambda () (string-suffix-p "\n" reply)))
          (json-parse-string (decode-coding-string reply 'utf-8)
                             :object-type 'plist :array-type 'list
                             :false-object nil :null-object nil))
      (delete-process process))))

(defun crdt-test--tasks ()
  (let ((files (plist-get (crdt-test--task-request :op "list") :files)))
    (should (equal (mapcar (lambda (file) (plist-get file :file)) files) '("shared.org")))
    (plist-get (car files) :tasks)))

(defun crdt-test--task (title)
  (cl-find title (crdt-test--tasks) :key (lambda (task) (plist-get task :title))
           :test #'equal))

(defun crdt-test--update-task (title &rest changes)
  (let ((task (crdt-test--task title)))
    (apply #'crdt-test--task-request
           :op "update" :file "shared.org" :id (plist-get task :id)
           :version (plist-get task :version) changes)))

(cl-defmacro crdt-test--with-tasks ((text) &rest body)
  "Run BODY with a server sharing TEXT in `buffer', which also has a phone."
  (declare (indent 1))
  `(let ((crdt-tasks-todo-keywords
          '((sequence "TODO" "ACTIVE" "RUNNING" "|" "DONE")
            (sequence "NEXT" "WAITING" "LATER" "|" "CANCELLED")))
         (tasks nil))
     (crdt-test--with-phone (,text)
       (setq tasks (crdt-tasks-serve crdt-test--phone-session (crdt-test--file "tasks")))
       (unwind-protect (progn ,@body)
         (delete-process tasks)))))

(ert-deftest crdt-test-tasks-list ()
  "Other programs can see what's to be done."
  (let ((recent (format-time-string "[%F %a 10:00]" (time-subtract nil (* 2 24 3600)))))
    (crdt-test--with-tasks
        ((concat "#+title: é\n* TODO [#A] first ♥️ [1/2] :a:b:\n"
                 "DEADLINE: <2027-03-15 Mon +1m> SCHEDULED: <2027-03-12 Fri +1m>\n"
                 "* group! [1/3]\n** WAITING\n*** LATER inner\nSCHEDULED: <2027-03-17 Wed 9:05 .+2d>\n"
                 "** RUNNING other\n"
                 "* DONE old\nCLOSED: [2020-01-01 Wed 10:00]\n* DONE unknown\n"
                 "* CANCELLED new\nCLOSED: " recent "\n* NOTYET something\n"))
      (should
       (equal (mapcar (lambda (task)
                        (mapcar (lambda (key) (plist-get task key))
                                '(:title :state :done :parents :due :closed)))
                      (crdt-test--tasks))
              `(("first ♥️ [1/2]" "TODO" nil nil "2027-03-15" nil)
                ("" "WAITING" nil ("group!") nil nil)
                ("inner" "LATER" nil ("group!" "") "2027-03-17T09:05" nil)
                ("other" "RUNNING" nil ("group!") nil nil)
                ("new" "CANCELLED" t nil nil
                 ,(concat (substring recent 1 11) "T10:00")))))
      ;; whatever happens, it keeps working
      (should (plist-get (crdt-test--task-request :op "nonsense") :error))
      (should (plist-get (crdt-test--task-request :op "add" :file "x.org" :title "a") :error))
      (should (= (file-modes (crdt-test--file "tasks")) #o600)))))

(ert-deftest crdt-test-tasks-update ()
  "Other programs can change tasks, and everybody else gets to see it."
  (crdt-test--with-tasks
      ("* a [0/1]\n** TODO [#A] one  :tag:\ntext\n** TODO two\nDEADLINE: <2027-03-15 Mon +1m -2d>\n\n** TODO\n* TODO last")
    (let ((id (plist-get (crdt-test--task "one") :id)))
      (should (plist-get (crdt-test--update-task "one" :title "uno\n* TODO dos") :ok))
      (should (equal (plist-get (crdt-test--task "uno * TODO dos") :id) id)))
    (crdt-test--update-task "uno * TODO dos" :title "uno" :due "2027-02-01T08:30")
    (crdt-test--update-task "two" :due "2027-02-02")
    (crdt-test--update-task "" :title "three")
    (crdt-test--update-task "last" :due "2027-02-02")
    (should (equal (crdt-test--buffer-text buffer)
                   "* a [0/1]\n** TODO [#A] uno  :tag:\nSCHEDULED: <2027-02-01 Mon 08:30>\ntext\n** TODO two\nDEADLINE: <2027-02-02 Tue +1m -2d>\n\n** TODO three\n* TODO last\nSCHEDULED: <2027-02-02 Tue>\n"))
    (should (plist-get (crdt-test--update-task "uno" :due "2027-02-31") :error))
    (should (plist-get (crdt-test--update-task "uno" :title " ") :error))
    (crdt-test--update-task "uno" :due :null)
    (crdt-test--update-task "last" :done t)
    (crdt-test--phone-round phone)
    (should (string-match-p
             "\\`\\* a \\[0/1]\n\\*\\* TODO \\[#A] uno  :tag:\ntext\n\\(.*\n\\)*\\* DONE last\nCLOSED: \\[[^]]+] SCHEDULED: <2027-02-02 Tue>\n\\'"
             (crdt-test--phone-text phone)))
    (let ((task (crdt-test--task "last")))
      (should (plist-get task :done))
      (should (plist-get task :closed)))
    (crdt-test--update-task "last" :done :false)
    (should (string-suffix-p "* TODO last\nSCHEDULED: <2027-02-02 Tue>\n"
                             (crdt-test--buffer-text buffer)))
    ;; parents count what's done
    (crdt-test--update-task "uno" :done t)
    (should (string-prefix-p "* a [1/3]\n" (crdt-test--buffer-text buffer)))
    ;; it's on disk already
    (crdt-test--close-phone-server)
    (setq buffer (crdt-test--open-phone-server))
    (should (string-prefix-p "* a [1/3]\n** DONE [#A] uno" (crdt-test--buffer-text buffer)))))

(ert-deftest crdt-test-tasks-repeat ()
  "Checking off a repeating task moves it, but only once."
  (crdt-test--with-tasks
      ("* TODO again\nSCHEDULED: <2020-01-01 Wed 10:00 +3d>\n* WAITING other\n")
    (let ((task (crdt-test--task "again")))
      (dolist (expected '(:ok :error))
        (should (plist-get (crdt-test--task-request
                            :op "update" :file "shared.org" :id (plist-get task :id)
                            :version (plist-get task :version) :done t)
                           expected))))
    (let ((text (crdt-test--buffer-text buffer)) (task (crdt-test--task "again")))
      (should (equal (plist-get task :due) "2020-01-04T10:00"))
      (should (equal (plist-get task :state) "TODO"))
      (should (string-match-p "^:LAST_REPEAT: \\[" text))
      (should (string-match-p "^- State \"DONE\"       from \"TODO\"       \\[.*]$" text))
      (should-not (string-search "CLOSED" text)))
    (crdt-test--update-task "other" :done t)
    (should (string-search "* DONE other\nCLOSED: [" (crdt-test--buffer-text buffer)))))

(ert-deftest crdt-test-tasks-add ()
  "New tasks go below a certain heading if there is one."
  (pcase-dolist (`(,before ,after)
                 '(("" "* TODO new ü\nSCHEDULED: <2027-01-05 Tue>\n")
                   ("* a\ntext" "* a\ntext\n* TODO new ü\nSCHEDULED: <2027-01-05 Tue>\n")
                   ("* a\n* Tasks\n** TODO b\n*** c\n\n* d\n"
                    "* a\n* Tasks\n** TODO b\n*** c\n** TODO new ü\nSCHEDULED: <2027-01-05 Tue>\n\n* d\n")
                   ("* tasks" "* tasks\n** TODO new ü\nSCHEDULED: <2027-01-05 Tue>\n")))
    (crdt-test--with-tasks (before)
      (should (plist-get (crdt-test--task-request :op "add" :file "shared.org"
                                                  :title "new ü" :due "2027-01-05")
                         :ok))
      (should (equal (crdt-test--buffer-text buffer) after))
      (should (equal (plist-get (crdt-test--task "new ü") :due) "2027-01-05")))))

(ert-deftest crdt-test-tasks-tags ()
  "Tags are inherited, and tasks can go below any top level heading."
  (crdt-test--with-tasks
      ("#+FILETAGS: :f:\n* x\n** s [0/1] :shopping:\n*** TODO a :b:shopping:\n** TODO c\n* List [0/2]   :shopping:\n\n* TODO d :e:\n")
    (should (equal (mapcar (lambda (task) (cons (plist-get task :title) (plist-get task :tags)))
                           (crdt-test--tasks))
                   '(("a" "f" "shopping" "b") ("c" "f") ("d" "f" "e"))))
    (should (plist-get (crdt-test--task-request :op "add" :file "shared.org" :title "new"
                                                :heading "list")
                       :ok))
    (should (equal (plist-get (crdt-test--task "new") :tags) '("f" "shopping")))
    (should (string-search "* List [0/2]   :shopping:\n** TODO new\n\n* TODO d"
                           (crdt-test--buffer-text buffer)))
    ;; this leaves the space before the tags alone
    (crdt-test--update-task "new" :done t)
    (should (string-search "* List [1/1]   :shopping:\n** DONE new\n"
                           (crdt-test--buffer-text buffer)))
    (should (plist-get (crdt-test--task-request :op "add" :file "shared.org" :title "new"
                                                :heading "x y")
                       :error))))

(ert-deftest crdt-test-tasks-add-options ()
  "New tasks can have a state and tags, and go below headings which are tasks."
  (crdt-test--with-tasks ("#+FILETAGS: :f:\n* TODO [#A] Big [0/1] :x:\n** TODO a\n* b\n* \n")
    (cl-flet ((add (&rest options)
                (plist-get (apply #'crdt-test--task-request
                                  :op "add" :file "shared.org" :title "new" options)
                           :error)))
      (should (equal (mapcar (lambda (heading)
                               (cons (plist-get heading :title) (plist-get heading :tags)))
                             (plist-get (car (plist-get (crdt-test--task-request :op "list")
                                                        :files))
                                        :headings))
                     '(("Big" "f" "x") ("b" "f"))))
      (should-not (add :heading "big" :state "WAITING" :tags ["x" "y" "f"]))
      (should-not (add :tags ["z"] :due "2027-03-15"))
      (should (add :state "DONE"))
      (should (add :state "nonsense"))
      (should (add :tags ["a b"]))
      (should (equal (crdt-test--buffer-text buffer)
                     "#+FILETAGS: :f:\n* TODO [#A] Big [0/1] :x:\n** TODO a\n** WAITING new :y:\n* b\n* \n* TODO new :z:\nSCHEDULED: <2027-03-15 Mon>\n")))))

(ert-deftest crdt-test-phone-random ()
  "Do random things to the shared file and on phones. Nothing may get lost."
  (let* ((seed (string-to-number (or (getenv "CRDT_TEST_SEED") "1")))
         (steps (* 10 (string-to-number (or (getenv "CRDT_TEST_ROUNDS") "8"))))
         (crdt-test--phone-names (if (cl-evenp seed) '("phone" "phone2") '("phone")))
         (crdt-test--word 0) (must (make-hash-table :test 'equal)) trace
         (crdt-phone--burst 0)          ; everything happens at once here
         (apps (make-hash-table)))      ; what an app on each phone has open
    (crdt-test--seed seed)
    (crdt-test--with-phone ((crdt-test--random-org-file))
      (cl-flet ((check ()
                  (apply #'crdt-test--phone-round phones)
                  (let* ((conflicts (mapcar #'crdt-test--read
                                            (delq nil (mapcar #'crdt-test--phone-conflict phones))))
                         (text (crdt-test--buffer-text buffer))
                         (words (crdt-test--words (apply #'concat text conflicts))))
                    (ert-info ((format "%S\nTEXT\n%s\nCONFLICTS\n%s" (reverse trace) text
                                       (string-join conflicts "\n")))
                      (dolist (phone phones)
                        (should (equal text (crdt-test--phone-text phone))))
                      (maphash (lambda (word state)
                                 (when (eq state 'added) (should (member word words))))
                               must)))))
        (dotimes (_ steps)
          (let* ((action (random 17))
                 (index (if (cdr phones) (random (length phones)) 0))
                 (phone (nth index phones)))
            (push (if (cdr phones) (cons action index) action) trace)
            (pcase action
              ((or 0 1 2)
               (with-current-buffer buffer
                 (let ((before (crdt-test--words (buffer-string))))
                   (crdt-test--random-org-edit)
                   (crdt-test--track-words before (crdt-test--words (buffer-string)) must))))
              ((or 3 4 5)
               (let ((text (crdt-test--phone-text phone)))
                 (when text
                   (setq text (crdt-test--track-edit #'crdt-test--random-org-edit text must))
                   (puthash phone text apps)
                   (crdt-test--put (crdt-test--phone-path phone) text))))
              (14 (puthash phone (crdt-test--phone-text phone) apps))
              ((or 15 16)
               ;; it doesn't care whether the file changed
               (let* ((text (gethash phone apps))
                      (new (and text (crdt-test--track-edit #'crdt-test--random-org-edit
                                                            text must))))
                 (unless (equal text new)
                   (puthash phone new apps)
                   (crdt-test--put (crdt-test--phone-path phone) new)
                   ;; If it did that several times before the server sees it, there may
                   ;; be nothing left which tells what it had open
                   (crdt-test--sync-phone phone)
                   (crdt-test--phone-server-sync))))
              ((or 6 7) (crdt-test--phone-server-sync))
              (8 (crdt-test--scan phone 'server))
              (9 (crdt-test--scan phone 'phone))
              (10 (crdt-test--pull phone 'server))
              (11 (crdt-test--pull phone 'phone))
              (12
               ;; crash, sometimes in the middle of something
               (when (= 0 (random 2))
                 (let ((count (random 12)))
                   (catch 'crash
                     (let ((die (lambda (&rest _) (when (< (cl-decf count) 0) (throw 'crash nil)))))
                       (unwind-protect
                           (progn
                             (dolist (function '(rename-file crdt-durable--append delete-file))
                               (advice-add function :before die '((name . die))))
                             (crdt-test--phone-server-sync))
                         (dolist (function '(rename-file crdt-durable--append delete-file))
                           (advice-remove function 'die)))))))
               (crdt-test--close-phone-server)
               (setq buffer (crdt-test--open-phone-server)))
              (13
               (check)
               (let ((conflict (crdt-test--phone-conflict phone)))
                 (when conflict
                   (let ((text (crdt-test--phone-text phone)) (other (crdt-test--read conflict)))
                     (delete-file conflict)
                     (if (= 0 (random 2))
                         (crdt-test--track-words (crdt-test--words other)
                                                 (crdt-test--words text) must)
                       (crdt-test--track-words (crdt-test--words text)
                                               (crdt-test--words other) must)
                       (crdt-test--put (crdt-test--phone-path phone) other))
                     (puthash phone (crdt-test--phone-text phone) apps))))))))
        (check)))))

;;; Random test
;; Every character ever inserted is different, so we can tell exactly which ones
;; must be in the result: all that were inserted, except for those deleted by
;; anyone. Characters inserted together also have to stay in order.

(defun crdt-test--random-edit (client inserted deleted)
  "Edit the buffer of CLIENT, and keep track of it in INSERTED and DELETED.
Return the inserted string, if any."
  (with-current-buffer (crdt-test-client-buffer client)
    (let* ((beg (+ 1 (random (1+ (buffer-size)))))
           (end (min (point-max) (+ beg (random 5))))
           (action (random 5))
           (string (crdt-test--fresh-string)))
      (when (>= action 3)
        (seq-doseq (char (buffer-substring-no-properties beg end)) (puthash char t deleted)))
      (cond ((< action 3)               ; often continue where we left off
             (when (= action 0) (goto-char beg))
             (insert string))
            ((= action 3) (delete-region beg end) (setq string nil))
            (t (goto-char beg)
               (if (= beg end) (insert string)
                 (replace-region-contents beg end (lambda () string)))))
      (when string (seq-doseq (char string) (puthash char t inserted)))
      string)))

(defun crdt-test--check (text inserted deleted strings)
  (let ((positions (make-hash-table)) lost duplicated resurrected)
    (seq-do-indexed (lambda (char i)
                      (when (gethash char positions) (push char duplicated))
                      (when (gethash char deleted) (push char resurrected))
                      (should (gethash char inserted))
                      (puthash char i positions))
                    text)
    (maphash (lambda (char _)
               (unless (or (gethash char deleted) (gethash char positions))
                 (push char lost)))
             inserted)
    (should-not lost)
    (should-not duplicated)
    (should-not resurrected)
    (dolist (string strings)
      (let ((indices (delq nil (mapcar (lambda (char) (gethash char positions)) string))))
        (should (equal indices (sort (copy-sequence indices) #'<)))))))

(defun crdt-test--random-run (seed rounds)
  (crdt-test--seed seed)
  (let ((crdt-test--next-char #x10000)
        ;; this is about the algorithm, which isn't supposed to be smart
        (crdt-durable-org-merge nil)
        (inserted (make-hash-table)) (deleted (make-hash-table)) strings
        (counts (list :edits 0 :disconnects 0 :client-crashes 0 :server-crashes 0)))
    (cl-flet ((record (string)
                (when string
                  (seq-doseq (char string) (puthash char t inserted))
                  (push string strings))))
      (crdt-test--with-server
          ((let ((string (crdt-test--fresh-string))) (record string) string))
        (let ((clients (mapcar #'crdt-test--new-client '("a" "b" "c"))))
          (dotimes (_ rounds)
            (dotimes (_ (+ 5 (random 25)))
              (let ((client (nth (random 3) clients)))
                (pcase (random 40)
                  (0 (cl-incf (plist-get counts :disconnects))
                     (crdt-test--disconnect client))
                  (1 (crdt-test--allow client))
                  (2 (cl-incf (plist-get counts :client-crashes))
                     (crdt-test--crash client)
                     (crdt-test--restart client (= 0 (random 2))))
                  (3 (cl-incf (plist-get counts :server-crashes))
                     (crdt-test--kill-server)
                     (when (= 0 (random 2)) (crdt-test--settle 0.05))
                     (crdt-test--start-server))
                  ((or 4 5 6) (crdt-test--settle (/ (random 100) 1000.0)))
                  (_ (cl-incf (plist-get counts :edits))
                     (record (crdt-test--random-edit client inserted deleted))))))
            (mapc #'crdt-test--allow clients)
            (crdt-test--check (crdt-test--converge clients) inserted deleted strings)))))
    counts))

(ert-deftest crdt-test-random ()
  (let ((seed (string-to-number (or (getenv "CRDT_TEST_SEED") "1")))
        (rounds (string-to-number (or (getenv "CRDT_TEST_ROUNDS") "10"))))
    (message "seed %d: %S" seed (crdt-test--random-run seed rounds))))

(provide 'crdt-durable-test)
;;; crdt-durable-test.el ends here
