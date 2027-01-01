;;; crdt-durable.el --- Offline editing for crdt.el  -*- lexical-binding: t; -*-

;; This file is part of a fork of crdt.el, and is distributed under the same
;; terms: GPL-3.0-or-later. See COPYING.

;;; Commentary:

;; Lets clients keep editing while disconnected, and merges what they did when
;; they come back. The design is described in the "Durable sessions" section of
;; HACKING.org. In short:
;;
;; - The server keeps CRDT IDs on disk, so they survive a restart.
;; - Every client has a permanent device ID, and a site ID which the server
;;   never hands to anybody else.
;; - A client numbers its edits, and writes each one to a journal before sending
;;   it. It only forgets an edit once the server says it's safely on disk.
;; - On connecting, a client receives the server's state, and replays whatever
;;   the server hasn't seen on top of it.
;;
;; To run a server, see `crdt-durable-serve' and `crdt-durable-share-file'.
;; Clients just use `crdt-connect'; while offline, `crdt-offline-open' opens the
;; local copy of a buffer.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-parse)
(require 'crdt)

(declare-function crdt-org-merge "crdt-org-merge")
(declare-function auth-source-pick-first-password "auth-source")

(defcustom crdt-durable-ping-interval 10
  "Seconds between the pings a client sends to a durable server."
  :type 'number
  :group 'crdt)

(defcustom crdt-durable-timeout 30
  "Seconds of silence after which a connection is considered dead."
  :type 'number
  :group 'crdt)

(defcustom crdt-durable-reconnect-delays '(1 2 5 10 30)
  "Seconds to wait before each attempt to reconnect.
The last one is used for all further attempts."
  :type '(repeat number)
  :group 'crdt)

(defcustom crdt-durable-ack-delay 0.2
  "Seconds a server waits for more edits before flushing them to disk."
  :type 'number
  :group 'crdt)

(defcustom crdt-durable-save-delay 1
  "Idle seconds after which a server saves a changed buffer."
  :type 'number
  :group 'crdt)

(defcustom crdt-offline-save-delay 5
  "Seconds after which a client updates the offline copy of a changed buffer.
Unsent edits aren't affected by this, they are always saved immediately."
  :type 'number
  :group 'crdt)

(defcustom crdt-durable-org-merge t
  "Whether to merge Org files heading by heading.
If this is nil, or for other kinds of files, all changes are combined character
by character, which may not make sense if the same text was changed twice."
  :type 'boolean
  :group 'crdt)

(defcustom crdt-durable-merge-timeout 10
  "Seconds a client gets for merging before a server lets others do so."
  :type 'number
  :group 'crdt)

(cl-defstruct (crdt-durable--server (:constructor crdt-durable--make-server))
  id directory timer
  phones phone-timer)              ; see crdt-phone.el

(cl-defstruct (crdt-durable--client (:constructor crdt-durable--make-client))
  server-id
  directory                      ; directory owned by this device
  device                         ; device ID
  ping-timer reconnect-timer
  needs-password                 ; nil, `missing' or `rejected'
  (attempts 0))

(cl-defstruct (crdt-durable--state (:constructor crdt-durable--make-state))
  "State of one durable buffer. Some slots only matter to one side."
  store epoch
  timer                          ; pending save
  ;; client
  (next-seq 1)
  (acked 0)
  pending                        ; ((SEQ MESSAGE DELETED) ...), newest first
  attached                       ; whether edits can be sent right away
  requested                      ; whether we're waiting for a reply to `attach'
  incoming-seq                   ; last edit included in the coming `sync'
  (failures 0)
  ;; server
  devices                        ; ((DEVICE SITE-ID . LAST-SEQ) ...)
  (next-site 1)
  file
  file-hash                      ; of the file, as we last read or wrote it
  file-stamp                     ; its modification time and size back then
  base                           ; IDs of the text we last wrote to the file
  ack-timer
  merging                        ; (PROCESS . START-TIME) of the client doing so
  waiting)                       ; ((PROCESS . DEVICE) ...) of those who want to

(crdt--defvar-permanent-local crdt--durable nil
  "The `crdt-durable--state' of this buffer, or nil if it isn't durable.")

;;; Storage
;; A store is a snapshot, plus a journal of what happened since. The snapshot
;; names the journal that goes with it, so replacing the snapshot atomically
;; also retires the old journal.

(cl-defstruct (crdt-durable--store (:constructor crdt-durable--make-store))
  file (generation 0))

(defmacro crdt-durable--with-io (&rest body)
  "Evaluate BODY with everything set up for writing our own files."
  (declare (indent 0) (debug (body)))
  `(let ((coding-system-for-write 'utf-8-emacs-unix)
         (file-name-handler-alist nil)
         (create-lockfiles nil)
         (print-length nil) (print-level nil) (print-circle nil)
         (print-escape-newlines t))
     (save-match-data ,@body)))

(defun crdt-durable--journal-file (store)
  (format "%s.journal.%d" (crdt-durable--store-file store)
          (crdt-durable--store-generation store)))

(defun crdt-durable--write-atomically (file string &optional modes)
  "Replace FILE with STRING, making sure it reached the disk.
Set the permissions of the result to MODES if non-nil."
  (let ((temp (make-temp-file (expand-file-name ".crdt-" (file-name-directory file))))
        (write-region-inhibit-fsync nil))
    (condition-case err
        (progn
          (write-region string nil temp nil 'silent)
          (when modes (set-file-modes temp modes))
          (rename-file temp file t))
      (error (ignore-errors (delete-file temp))
             (signal (car err) (cdr err))))))

(defun crdt-durable--store-write (store snapshot)
  "Make SNAPSHOT, a plist, the contents of STORE, and start a new journal."
  (crdt-durable--with-io
    (let ((old-journal (crdt-durable--journal-file store))
          (generation (1+ (crdt-durable--store-generation store))))
      (crdt-durable--write-atomically
       (crdt-durable--store-file store)
       (prin1-to-string (plist-put (copy-sequence snapshot) :generation generation)))
      (setf (crdt-durable--store-generation store) generation)
      (ignore-errors (delete-file old-journal)))))

(defun crdt-durable--store-append (store entry)
  "Add ENTRY to the journal of STORE."
  (crdt-durable--with-io
    (let ((write-region-inhibit-fsync t))
      (write-region (concat (prin1-to-string entry) "\n") nil
                    (crdt-durable--journal-file store) t 'silent))))

(defun crdt-durable--store-flush (store)
  "Make sure the journal of STORE reached the disk."
  (crdt-durable--with-io
    (let ((write-region-inhibit-fsync nil))
      (write-region "" nil (crdt-durable--journal-file store) t 'silent))))

(defun crdt-durable--read-forms (file)
  "Read all complete forms in FILE."
  (when (file-exists-p file)
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8-emacs-unix))
        (insert-file-contents file))
      (let (forms)
        ;; the last form may have been cut short by a crash
        (condition-case nil
            (while t (push (read (current-buffer)) forms))
          (end-of-file nil))
        (nreverse forms)))))

(defun crdt-durable--store-read (store)
  "Return (SNAPSHOT . JOURNAL-ENTRIES) from STORE, or nil if there's nothing."
  (let ((file (crdt-durable--store-file store)))
    (when (file-exists-p file)
      (let ((snapshot (car (crdt-durable--read-forms file))))
        (unless (plist-get snapshot :epoch)
          (error "Damaged CRDT state in %s" file))
        (setf (crdt-durable--store-generation store) (plist-get snapshot :generation))
        (cons snapshot
              (crdt-durable--read-forms (crdt-durable--journal-file store)))))))

(defun crdt-durable--random-id ()
  "Return a new globally unique string."
  (mapconcat (lambda (byte) (format "%02x" byte)) (crdt--generate-nonce) ""))

(defun crdt-durable--persistent-id (file)
  "Return the unique ID stored in FILE, creating one if necessary."
  (or (car (crdt-durable--read-forms file))
      (let ((id (crdt-durable--random-id)))
        (crdt-durable--with-io
          (crdt-durable--write-atomically file (prin1-to-string id)))
        id)))

;;; IDs and text

(defun crdt-durable--dump ()
  "Return the text of the current buffer and its IDs, in a printable form."
  (save-restriction
    (widen)
    ;; user IDs only mean something during a session, so don't store authors
    (let ((crdt--enabled-text-properties nil))
      (crdt--dump-ids (point-min) (point-max) nil nil t))))

(defun crdt-durable--load (dump)
  "Insert DUMP into the current buffer, which should be empty.
Mark all blocks as finished, so that nobody adds to them. A block may have been
longer than we know, and offsets must not be reused."
  (cl-loop for (content id) in dump
           do (insert (propertize content 'crdt-id (cons id nil)))))

(defun crdt-durable--apply (message &optional user-id)
  "Apply MESSAGE, an insert or delete, to the current buffer.
Credit it to USER-ID."
  (let ((inhibit-read-only t)
        (crdt--inhibit-update t))
    (pcase message
      (`(insert ,_ ,_ ,id ,hint ,content)
       (crdt--remote-insert id user-id hint content))
      (`(delete ,_ ,_ ,hint . ,ids)
       (crdt--remote-delete hint ids))
      (_ (error "Not an edit: %S" message)))))

(defun crdt-durable--blocks ()
  "Return a list of (POSITION LENGTH ID) for the text in the current buffer.
Text without an ID is left out."
  (cl-loop with pos = (point-min)
           while (< pos (point-max))
           for next = (next-single-property-change pos 'crdt-id nil (point-max))
           for id = (crdt--get-starting-id pos)
           when id collect (list pos (- next pos) id)
           do (setq pos next)))

(defun crdt-durable--id-hunks (old new)
  "Compare OLD and NEW, two lists of blocks sorted by ID.
Return a list of edits which turn OLD into NEW, last one first. Each has the
form (BEG END NEW-BEG NEW-END), and replaces a part of OLD with a part of NEW."
  (setq old (mapcar #'copy-sequence old)
        new (mapcar #'copy-sequence new))
  (let ((old-pos 1) (new-pos 1) hunks)
    (cl-labels
        ((advance (blocks count)
           ;; drop COUNT characters from the first of BLOCKS
           (let ((block (car blocks)))
             (if (>= count (nth 1 block))
                 (cdr blocks)
               (cl-incf (nth 0 block) count)
               (cl-decf (nth 1 block) count)
               (setf (nth 2 block)
                     (crdt--id-replace-offset (nth 2 block)
                                              (+ count (crdt--id-offset (nth 2 block)))))
               blocks)))
         (base (id) (substring id 0 -2))
         (run-before (a b)
           ;; how many characters at the start of block A come before block B
           (let ((a-id (nth 2 a)) (b-id (nth 2 b)) (length (nth 1 a)))
             (cond ((not (string-prefix-p (base a-id) b-id)) length)
                   ((= (length a-id) (length b-id))
                    (min length (- (crdt--id-offset b-id) (crdt--id-offset a-id))))
                   ;; B sits somewhere inside of A
                   (t (min length
                           (1+ (- (crdt--get-two-bytes b-id (- (length a-id) 2))
                                  (crdt--id-offset a-id))))))))
         (hunk (beg end new-beg new-end)
           (let ((last (car hunks)))
             (if (and last (= (nth 1 last) beg) (= (nth 3 last) new-beg))
                 (setf (nth 1 last) end (nth 3 last) new-end)
               (push (list beg end new-beg new-end) hunks)))))
      (while (or old new)
        (let ((a (car old)) (b (car new)))
          (cond
           ((and a b (equal (nth 2 a) (nth 2 b)))
            (let ((count (min (nth 1 a) (nth 1 b))))
              (setq old-pos (+ (nth 0 a) count) new-pos (+ (nth 0 b) count)
                    old (advance old count) new (advance new count))))
           ((or (not b) (and a (string< (nth 2 a) (nth 2 b))))
            (let* ((count (if b (run-before a b) (nth 1 a)))
                   (beg (nth 0 a)))
              (hunk beg (+ beg count) new-pos new-pos)
              (setq old-pos (+ beg count) old (advance old count))))
           (t
            (let* ((count (if a (run-before b a) (nth 1 b)))
                   (beg (nth 0 b)))
              (hunk old-pos old-pos beg (+ beg count))
              (setq new-pos (+ beg count) new (advance new count))))))))
    hunks))

(defun crdt-durable--become (source)
  "Make the text and IDs of the current buffer the same as in buffer SOURCE.
Only touch what's different, to preserve point, folding and so on."
  (let ((inhibit-read-only t)
        (crdt--inhibit-update t))
    (save-restriction
      (widen)
      (crdt--without-pending-input
        (pcase-dolist (`(,beg ,end ,new-beg ,new-end)
                       (crdt-durable--id-hunks
                        (crdt-durable--blocks)
                        (with-current-buffer source (crdt-durable--blocks))))
          (save-excursion
            (goto-char end)
            (when (< new-beg new-end)
              (insert (with-current-buffer source
                        (buffer-substring-no-properties new-beg new-end))))
            (when (< beg end) (delete-region beg end))))
        (unless (= (buffer-size) (buffer-size source))
          (error "Failed to merge into %s" (current-buffer)))
        (with-silent-modifications
          (dolist (property '(crdt-id crdt-author))
            (let ((pos (point-min)))
              (while (< pos (point-max))
                (let ((next (with-current-buffer source
                              (next-single-property-change pos property nil (point-max)))))
                  (put-text-property pos next property
                                     (get-text-property pos property source))
                  (setq pos next)))))))
      (when crdt-visualize-author-mode (crdt--visualize-author)))))

;;; Importing plain text
;; When something other than us edits a file, all we get is the new text. Diff
;; it against the text we last wrote, and turn that into insertions and
;; deletions. This compares whole words, since a character-wise diff tends to
;; "keep" unrelated letters, which makes for strange merges.

(defun crdt-durable--diff (a b)
  "Return the differences between vectors A and B, in order.
Each has the form (BEG END NEW-BEG NEW-END), all of them indices."
  (let* ((n (length a)) (m (length b)) (start 0) hunks)
    (while (and (< start n) (< start m) (equal (aref a start) (aref b start)))
      (cl-incf start))
    (while (and (> n start) (> m start) (equal (aref a (1- n)) (aref b (1- m))))
      (cl-decf n) (cl-decf m))
    (let* ((max-d (min 400 (+ (- n start) (- m start))))
           (offset (1+ max-d))
           (v (make-vector (+ 3 (* 2 max-d)) start))
           trace found)
      ;; Myers' algorithm. V maps diagonals (x - y) to the furthest x reached
      (cl-loop
       for d from 0 to max-d until found
       do (push (copy-sequence v) trace)
       (cl-loop
        for k from (- d) to d by 2 until found
        do (let* ((x (if (or (= k (- d))
                             (and (/= k d)
                                  (< (aref v (+ offset k -1)) (aref v (+ offset k 1)))))
                         (aref v (+ offset k 1))
                       (1+ (aref v (+ offset k -1)))))
                  (y (- x k)))
             (while (and (< x n) (< y m) (equal (aref a x) (aref b y)))
               (cl-incf x) (cl-incf y))
             (aset v (+ offset k) x)
             (when (and (>= x n) (>= y m)) (setq found d)))))
      (if (not found)
          ;; too different to bother
          (list (list start n start m))
        (let ((x n) (y m))
          (cl-loop
           for d from found above 0
           for v in trace
           do (let* ((k (- x y))
                     (down (or (= k (- d))
                               (and (/= k d)
                                    (< (aref v (+ offset k -1)) (aref v (+ offset k 1))))))
                     (prev-k (if down (1+ k) (1- k)))
                     (prev-x (aref v (+ offset prev-k)))
                     (prev-y (- prev-x prev-k))
                     (end-x (if down prev-x (1+ prev-x)))
                     (end-y (if down (1+ prev-y) prev-y))
                     (next (car hunks)))
                (if (and next (= (nth 0 next) end-x) (= (nth 2 next) end-y))
                    (setf (nth 0 next) prev-x (nth 2 next) prev-y)
                  (push (list prev-x end-x prev-y end-y) hunks))
                (setq x prev-x y prev-y))))
        hunks))))

(defun crdt-durable--split (string regexp)
  "Split STRING into a vector of successive matches of REGEXP."
  (let ((pos 0) parts)
    (while (and (< pos (length string)) (string-match regexp string pos))
      (push (match-string 0 string) parts)
      (setq pos (match-end 0)))
    (vconcat (nreverse parts))))

(defun crdt-durable--diff-strings (old new regexps)
  "Return the differences between strings OLD and NEW.
Split them by the first of REGEXPS, then refine each difference using the rest.
The result is like that of `crdt-durable--diff', but uses string indices."
  (let* ((a (crdt-durable--split old (car regexps)))
         (b (crdt-durable--split new (car regexps))))
    (cl-flet ((offsets (parts)
                (let ((sum 0))
                  (vconcat [0] (mapcar (lambda (part) (cl-incf sum (length part)))
                                       parts)))))
      (let ((a-offsets (offsets a)) (b-offsets (offsets b)))
        (cl-loop
         for (beg end new-beg new-end) in (crdt-durable--diff a b)
         for hunk = (list (aref a-offsets beg) (aref a-offsets end)
                          (aref b-offsets new-beg) (aref b-offsets new-end))
         if (and (cdr regexps) (< beg end) (< new-beg new-end))
         append (cl-loop for (b1 e1 b2 e2) in
                         (crdt-durable--diff-strings
                          (substring old (nth 0 hunk) (nth 1 hunk))
                          (substring new (nth 2 hunk) (nth 3 hunk))
                          (cdr regexps))
                         collect (list (+ b1 (nth 0 hunk)) (+ e1 (nth 0 hunk))
                                       (+ b2 (nth 2 hunk)) (+ e2 (nth 2 hunk))))
         else collect hunk)))))

(defconst crdt-durable--diff-tokens '(".*\n\\|.+" "[[:alnum:]]+\\|[ \t]+\\|\\(?:.\\|\n\\)")
  "How to split text for `crdt-durable--diff-strings': lines, then words.")

(defun crdt-durable--import-messages (base text)
  "Return the edits which turn BASE, a dump, into TEXT.
Each has the form (MESSAGE DELETED), like in the list of pending edits.
Must be called in a durable buffer with write access."
  (let ((session crdt--session)
        (name crdt--buffer-network-name)
        (site-id crdt--site-id))
    (with-temp-buffer
      (setq crdt--session session
            crdt--buffer-network-name name
            crdt--site-id site-id
            buffer-undo-list t)
      (crdt-durable--load base)
      (cl-loop
       for (beg end new-beg new-end)
       ;; going backwards keeps the positions valid
       in (nreverse (crdt-durable--diff-strings
                     (buffer-string) text
                     crdt-durable--diff-tokens))
       for pos = (1+ beg)
       when (< beg end)
       collect (let ((length (- end beg)))
                 (setq crdt--changed-string (buffer-substring pos (+ pos length))
                       crdt--changed-start pos)
                 (delete-region pos (+ pos length))
                 (let ((message (crdt--local-delete pos pos length)))
                   (list message (crdt-durable--deleted message crdt--changed-string))))
       when (< new-beg new-end)
       append (progn
                (goto-char pos)
                (insert (substring text new-beg new-end))
                (mapcar #'list (crdt--local-insert pos (point))))))))

;;; Merging Org files
;; By the time this happens, all edits were combined already, so everybody would
;; end up with the same text either way. If there's a better way to merge them,
;; it's applied on top, as if somebody had cleaned up the text by hand.

(defun crdt-durable--deleted (message string)
  "Return what's needed to undo MESSAGE, which deleted STRING.
That's a list of (CONTENT ID). The IDs are those from MESSAGE, since the ones in
STRING are wrong if it starts in the middle of a block."
  (let ((pos 0))
    (cl-loop for (length id) in (nthcdr 4 message)
             ;; input methods insert text without an ID
             do (while (not (get-text-property pos 'crdt-id string)) (cl-incf pos))
             collect (list (substring-no-properties string pos (+ pos length)) id)
             do (cl-incf pos length))))

(defun crdt-durable--with-dump (dump function)
  "Return the text with IDs after calling FUNCTION in a buffer containing DUMP."
  (with-temp-buffer
    (setq buffer-undo-list t)
    (crdt-durable--load dump)
    (funcall function)
    (buffer-string)))

(defun crdt-durable--undo (edit)
  "Undo EDIT, a pending one, in the current buffer.
Everything is found by ID, so other changes made since don't matter."
  (pcase edit
    (`(,_ (insert ,_ ,_ ,id ,hint ,content) . ,_)
     (crdt--remote-delete hint (list (list (length content) id))))
    (`(,_ (delete ,_ ,_ ,hint . ,_) ,deleted)
     (pcase-dolist (`(,content ,id) deleted)
       (let* ((offset (crdt--id-offset id))
              (last-id (crdt--id-replace-offset id (+ offset -1 (length content)))))
         (if (= (crdt--find-id id hint) (crdt--find-id last-id hint))
             (crdt--remote-insert id nil hint content)
           ;; somebody's text belongs in between
           (dotimes (i (length content))
             (crdt--remote-insert (crdt--id-replace-offset id (+ offset i)) nil hint
                                  (substring content i (1+ i))))))))))

(defun crdt-durable--org-p ()
  "Whether to merge the current buffer as an Org file."
  (and crdt-durable-org-merge
       (or (derived-mode-p 'org-mode)
           (string-suffix-p ".org" crdt--buffer-network-name))))

(defun crdt-durable--better-merge (base mine theirs &optional prefer)
  "Return (TEXT . NUMBER-OF-CONFLICTS) for the best way to merge MINE and THEIRS.
Both are versions of BASE. All of them are strings with CRDT IDs. Return nil if
combining all edits is good enough. PREFER is passed to `crdt-org-merge'."
  ;; Even if one side's text is still the same, its IDs may not be. If somebody
  ;; changed TODO to DONE and back, the new TODO survives when others delete the
  ;; heading, and ends up in front of the next one.
  (when (and (crdt-durable--org-p) crdt--site-id)
    (condition-case err (crdt-org-merge base mine theirs prefer)
      (error (display-warning
              'crdt (format "Can't merge %s by headings: %s"
                            (buffer-name) (error-message-string err))
              :error)
             nil))))

(defun crdt-durable--change-text (text)
  "Edit the current buffer so that it contains TEXT."
  (save-restriction
    (widen)
    (crdt--without-pending-input
      (unless (string= text (buffer-substring-no-properties (point-min) (point-max)))
        (pcase-dolist (`(,message ,deleted)
                       (crdt-durable--import-messages (crdt-durable--dump) text))
          (save-excursion
            (crdt-durable--apply message (crdt--session-local-id crdt--session)))
          (crdt-durable--record-edit message deleted))))))

(defun crdt-durable--improve-merge (base mine theirs)
  "Replace the current buffer's text by the best way to merge MINE and THEIRS.
The arguments are like in `crdt-durable--better-merge'. The buffer should already
contain the changes of both."
  (pcase (crdt-durable--better-merge base mine theirs)
    (`(,text . ,conflicts)
     (crdt-durable--change-text text)
     (when (> conflicts 0)
       (message "%d conflicts in %s, see the CONFLICT headings" conflicts (buffer-name))))))

;;; Both sides

(defun crdt-durable--call-later (delay function)
  "Call FUNCTION in the current buffer after DELAY seconds, if it still exists."
  (let ((buffer (current-buffer)))
    (run-at-time delay nil
                 (lambda ()
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (when crdt--durable
                         (with-demoted-errors "CRDT: %S" (funcall function)))))))))

(defun crdt-durable--schedule-save ()
  "Save the current buffer some time soon."
  (unless (crdt-durable--state-timer crdt--durable)
    (setf (crdt-durable--state-timer crdt--durable)
          (crdt-durable--call-later
           (if (crdt--server-p) crdt-durable-save-delay crdt-offline-save-delay)
           #'crdt-durable--save))))

(defun crdt-durable--save ()
  "Save the durable state of the current buffer."
  (let ((timer (crdt-durable--state-timer crdt--durable)))
    (when timer (cancel-timer timer))
    (setf (crdt-durable--state-timer crdt--durable) nil))
  (if (crdt--server-p)
      (crdt-durable--server-save)
    (crdt-durable--client-save)))

(defun crdt-durable--save-before-teardown ()
  "Save the current buffer, which is about to stop being shared."
  (when (and crdt--durable (crdt--shared-buffer-p))
    (with-demoted-errors "CRDT: %S" (crdt-durable--save))
    (dolist (timer (list (crdt-durable--state-timer crdt--durable)
                         (crdt-durable--state-ack-timer crdt--durable)))
      (when timer (cancel-timer timer)))
    (setq crdt--durable nil)))

(defun crdt-durable--buffers (session)
  "Return all live durable buffers of SESSION."
  (cl-loop for buffer in (hash-table-values (crdt--session-buffer-table session))
           when (and buffer (buffer-live-p buffer)
                     (buffer-local-value 'crdt--durable buffer))
           collect buffer))

(defun crdt-durable--save-all ()
  "Save all durable buffers of this Emacs."
  (dolist (session crdt--session-list)
    (dolist (buffer (crdt-durable--buffers session))
      (with-current-buffer buffer
        (with-demoted-errors "CRDT: %S" (crdt-durable--save))))))

(add-hook 'kill-emacs-hook #'crdt-durable--save-all)

(defun crdt-durable--record-edit (message &optional deleted)
  "Record MESSAGE, an insert or delete made in this buffer, and send it.
DELETED is the deleted text. It's either a string with CRDT IDs, or the result of
`crdt-durable--deleted'."
  (if (crdt--server-p)
      (progn
        (crdt-durable--append (list nil 0 message))
        (crdt--broadcast-maybe (crdt--format-message message) nil))
    (let ((seq (crdt-durable--state-next-seq crdt--durable)))
      (cl-incf (crdt-durable--state-next-seq crdt--durable))
      (when (stringp deleted)
        (setq deleted (crdt-durable--deleted message deleted)))
      (push (list seq message deleted) (crdt-durable--state-pending crdt--durable))
      ;; this has to happen first: once an edit is sent, we must not forget
      ;; its number, or we might use it again for something else
      (crdt-durable--append (list seq message deleted))
      (when (crdt-durable--state-attached crdt--durable)
        (crdt-durable--send-edit seq message))))
  (crdt-durable--schedule-save))

(defun crdt-durable--append (entry)
  "Add ENTRY to the journal of the current buffer."
  (condition-case err
      (crdt-durable--store-append (crdt-durable--state-store crdt--durable) entry)
    (file-error
     ;; keep going, the next successful save includes this edit
     (display-warning 'crdt (format "Can't save edits in %s: %s" (buffer-name)
                                    (error-message-string err))
                      :error))))

(defun crdt-durable--flush ()
  "Make sure that all edits in the current buffer are on disk."
  (crdt-durable--store-flush (crdt-durable--state-store crdt--durable)))

(defun crdt-durable--stop-session (session)
  "Clean up before SESSION is stopped for good."
  (dolist (buffer (crdt-durable--buffers session))
    (with-current-buffer buffer (crdt-durable--save-before-teardown)))
  (let ((durable (crdt--session-durable session)))
    (setf (crdt--session-durable session) nil)
    (dolist (timer (cond ((crdt-durable--server-p durable)
                          (list (crdt-durable--server-timer durable)
                                (crdt-durable--server-phone-timer durable)))
                         ((crdt-durable--client-p durable)
                          (list (crdt-durable--client-ping-timer durable)
                                (crdt-durable--client-reconnect-timer durable)))))
      (when timer (cancel-timer timer)))))

(defun crdt-durable--lighter ()
  "Return the mode line lighter of `crdt-mode'."
  (if (and crdt--durable (crdt-durable--detached-p))
      (let ((client (crdt--session-durable crdt--session)))
        (format " CRDT[offline:%d%s]"
                (length (crdt-durable--state-pending crdt--durable))
                (if (and (crdt-durable--client-p client)
                         (crdt-durable--client-needs-password client))
                    ", needs password"
                  "")))
    " CRDT"))

;;; Server

(defun crdt-durable-enable-server (session directory)
  "Make SESSION durable, keeping its state in DIRECTORY."
  (make-directory directory t)
  (set-file-modes directory #o700)
  (setf (crdt--session-durable session)
        (crdt-durable--make-server
         :id (crdt-durable--persistent-id (expand-file-name "server-id" directory))
         :directory directory
         :timer (run-at-time crdt-durable-ping-interval crdt-durable-ping-interval
                             #'crdt-durable--server-tick session))))

(defun crdt-durable--greeting ()
  "Tell a client which just logged in whether we're durable."
  (let ((durable (crdt--session-durable crdt--session)))
    (when durable
      (crdt--send-string crdt--process
                         (crdt--format-message
                          `(durable ,(crdt-durable--server-id durable)))))))

(defun crdt-durable--server-tick (session)
  "Notice dead clients and files changed by other programs in SESSION."
  (dolist (client (crdt--session-network-clients session))
    (when (and (process-get client 'crdt-pinged)
               (> (- (float-time) (process-get client 'crdt-last-heard))
                  crdt-durable-timeout))
      (delete-process client)))
  (dolist (buffer (crdt-durable--buffers session))
    (with-current-buffer buffer
      (unless (equal (crdt-durable--file-stamp (crdt-durable--state-file crdt--durable))
                     (crdt-durable--state-file-stamp crdt--durable))
        (with-demoted-errors "CRDT: %S" (crdt-durable--save))))))

(defun crdt-durable--hash (text)
  (secure-hash 'sha256 (encode-coding-string text 'utf-8-unix)))

(defun crdt-durable--file-stamp (file)
  "Return something which changes whenever FILE does."
  (let ((attributes (file-attributes file)))
    (list (file-attribute-modification-time attributes)
          (file-attribute-size attributes)
          (file-attribute-inode-number attributes))))

(defun crdt-durable--read-file (file)
  "Return the text of FILE, or nil if it doesn't exist."
  (when (file-exists-p file)
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8-unix))
        (insert-file-contents file))
      (buffer-string))))

;;;###autoload
(defun crdt-durable-share-file (file session &optional name)
  "Share FILE in SESSION, which must be a durable server session.
Clients know it as NAME, which defaults to the file's name. NAME must be unique
in SESSION and stay the same across restarts."
  (setq file (file-truename file)
        name (or name (file-name-nondirectory file)))
  (unless (crdt-durable--server-p (crdt--session-durable session))
    (error "Not a durable server session"))
  (when (gethash name (crdt--session-buffer-table session))
    (error "Already sharing a buffer called %s" name))
  (let* ((store (crdt-durable--make-store
                 :file (expand-file-name
                        (concat (secure-hash 'sha1 file) ".state")
                        (crdt-durable--server-directory (crdt--session-durable session)))))
         (stored (crdt-durable--store-read store))
         (snapshot (car stored))
         (text (crdt-durable--read-file file))
         (hash (and text (crdt-durable--hash text)))
         (state (crdt-durable--make-state
                 :store store :file file
                 :file-hash hash
                 :file-stamp (and snapshot t) ; not known, but there's a base
                 :epoch (or (plist-get snapshot :epoch) (crdt-durable--random-id))
                 :devices (plist-get snapshot :devices)
                 :next-site (or (plist-get snapshot :next-site) 1)
                 :base (plist-get snapshot :ids)))
         (buffer (find-file-noselect file)))
    (with-current-buffer buffer
      (widen)
      (setq-local create-lockfiles nil)
      ;; We merge changes to the file ourselves. Emacs would ask what to do
      ;; about them on the next edit, but there may be nobody to answer.
      (clear-visited-file-modtime)
      (auto-save-mode -1)
      (setq crdt--session session
            crdt--buffer-network-name name
            crdt--site-id 0
            crdt--site-id-table (make-hash-table)
            crdt--durable state)
      (let ((crdt--inhibit-update t)
            (inhibit-read-only t))
        (erase-buffer)
        (if (not snapshot)
            (progn
              (insert (or text ""))
              (crdt--local-insert (point-min) (point-max)))
          (crdt-durable--load (plist-get snapshot :ids))
          (pcase-dolist (`(,device ,seq ,message) (cdr stored))
            (crdt-durable--replay-entry device seq message))))
      (puthash name buffer (crdt--session-buffer-table session))
      (crdt-mode)
      (add-hook 'write-file-functions #'crdt-durable--write-file nil t)
      ;; If the file is what we wrote either last time or the time before that
      ;; (in case we died in between), there's nothing new in it.
      (when (and snapshot text
                 (not (member hash (list (plist-get snapshot :hash)
                                         (plist-get snapshot :previous-hash)))))
        (crdt-durable--import text))
      (crdt-durable--save)
      (goto-char (point-min))
      (crdt--broadcast-maybe (crdt--format-message `(add ,name)) nil)
      (crdt--refresh-buffers-maybe)
      (crdt--refresh-sessions-maybe))
    buffer))

(defun crdt-durable--replay-entry (device seq message)
  "Apply a journal entry made of DEVICE, SEQ and MESSAGE."
  (if (eq (car message) 'site)
      (crdt-durable--set-site device (cadr message))
    (dolist (message (if (eq (car message) 'batch) (cdr message) (list message)))
      (with-demoted-errors "CRDT: %S" (crdt-durable--apply message)))
    (when device
      (setf (cddr (assoc device (crdt-durable--state-devices crdt--durable))) seq))))

(defun crdt-durable--set-site (device site-id)
  "Give SITE-ID to DEVICE for good."
  (push (cl-list* device site-id 0) (crdt-durable--state-devices crdt--durable))
  (setf (crdt-durable--state-next-site crdt--durable)
        (max (1+ site-id) (crdt-durable--state-next-site crdt--durable))))

(defun crdt-durable--import (text)
  "Merge TEXT, a new version of the current buffer's file.
What changed is determined by comparing it to what we last wrote."
  (let* ((base (crdt-durable--state-base crdt--durable))
         (theirs (crdt-durable--with-dump (crdt-durable--dump) #'ignore))
         (edits (crdt-durable--import-messages base text)))
    (pcase-dolist (`(,message ,_) edits)
      (crdt--without-pending-input
        (crdt-durable--apply message (crdt--session-local-id crdt--session)))
      (crdt-durable--record-edit message))
    (crdt-durable--improve-merge
     (crdt-durable--with-dump base #'ignore)
     (crdt-durable--with-dump base (lambda ()
                                     (pcase-dolist (`(,message ,_) edits)
                                       (crdt-durable--apply message))))
     theirs)))

(defun crdt-durable--server-save ()
  "Save the current buffer to its file, and its IDs to the store.
If something else changed the file, merge that first."
  (save-restriction
    (widen)
    (let* ((state crdt--durable)
           (file (crdt-durable--state-file state))
           (stamp (crdt-durable--file-stamp file))
           (old (crdt-durable--read-file file))
           (old-hash (and old (crdt-durable--hash old)))
           text hash ids)
      ;; there's a stamp if we know the base, which is nil for an empty file
      (when (and old (crdt-durable--state-file-stamp state)
                 (not (equal old-hash (crdt-durable--state-file-hash state))))
        (crdt-durable--import old))
      (setq text (buffer-substring-no-properties (point-min) (point-max))
            hash (crdt-durable--hash text)
            ids (crdt-durable--dump))
      (crdt-durable--store-write
       (crdt-durable--state-store state)
       (list :epoch (crdt-durable--state-epoch state)
             :name crdt--buffer-network-name
             :file file
             :devices (crdt-durable--state-devices state)
             :next-site (crdt-durable--state-next-site state)
             :hash hash :previous-hash old-hash
             :ids ids))
      (unless (equal hash old-hash)
        (let ((coding-system-for-write 'utf-8-unix))
          (crdt-durable--write-atomically file text (or (file-modes file)
                                                        (default-file-modes))))
        (setq stamp (crdt-durable--file-stamp file)))
      (setf (crdt-durable--state-file-hash state) hash
            (crdt-durable--state-file-stamp state) stamp
            (crdt-durable--state-base state) ids)
      (set-buffer-modified-p nil)
      ;; merging may have scheduled another save
      (when (crdt-durable--state-timer state)
        (cancel-timer (crdt-durable--state-timer state))
        (setf (crdt-durable--state-timer state) nil)))))

(defun crdt-durable--write-file ()
  "Save the current buffer when the user asks to."
  (when (and crdt--durable (crdt--server-p))
    (crdt-durable--save)
    t))

(defun crdt-durable--can-write-p (user-id)
  "Whether USER-ID may write to buffers in the current session."
  (cl-find 'crdt-get-write-access
           (crdt--compute-user-fcaps (crdt--session-permissions crdt--session) user-id)
           :key #'crdt-local-fcap-name))

(defun crdt-durable--schedule-ack ()
  "Flush the journal of the current buffer soon, then tell clients about it."
  (unless (crdt-durable--state-ack-timer crdt--durable)
    (setf (crdt-durable--state-ack-timer crdt--durable)
          (crdt-durable--call-later crdt-durable-ack-delay #'crdt-durable--ack))))

(defun crdt-durable--ack ()
  "Flush the journal of the current buffer, and tell clients about it."
  (setf (crdt-durable--state-ack-timer crdt--durable) nil)
  (crdt-durable--store-flush (crdt-durable--state-store crdt--durable))
  (dolist (client (crdt--session-network-clients crdt--session))
    (let ((device (cdr (assoc crdt--buffer-network-name
                              (process-get client 'crdt-attached)))))
      (when device
        (crdt--send-string
         client
         (crdt--format-message
          `(ack ,crdt--buffer-network-name
                ,(cddr (assoc device (crdt-durable--state-devices crdt--durable))))))))))

(defun crdt-durable--forget-attachment (process name)
  "Ignore edits to buffer NAME from PROCESS until it attaches again."
  (process-put process 'crdt-attached
               (cl-remove name (process-get process 'crdt-attached)
                          :key #'car :test #'equal)))

(defun crdt-durable--take-turn (process device)
  "Let the client PROCESS merge its edits, unless someone else is doing so.
In that case, return nil, and let it attach as DEVICE later. Otherwise, both
would merge with the same version, and get in each other's way."
  (let ((state crdt--durable))
    (setf (crdt-durable--state-waiting state)
          (cl-remove device (crdt-durable--state-waiting state) :key #'cdr :test #'equal))
    (pcase (crdt-durable--state-merging state)
      ((and `(,other . ,start)
            (guard (and (not (eq other process))
                        ;; it may be an older connection of the same device
                        (not (equal device
                                    (cdr (assoc crdt--buffer-network-name
                                                (process-get other 'crdt-attached)))))
                        (process-live-p other)
                        (< (- (float-time) start) crdt-durable-merge-timeout))))
       (setf (crdt-durable--state-waiting state)
             (append (crdt-durable--state-waiting state) (list (cons process device))))
       (crdt-durable--call-later 0.5 #'crdt-durable--next-turn)
       nil)
      (_ (setf (crdt-durable--state-merging state) (cons process (float-time)))
         t))))

(defun crdt-durable--next-turn ()
  "Let the next client merge its edits, if it's waiting for that."
  (let ((next (car (crdt-durable--state-waiting crdt--durable))))
    (when next
      (if (process-live-p (car next))
          (let ((crdt--process (car next)))
            (crdt-process-message-1 `(attach ,crdt--buffer-network-name ,(cdr next) t)))
        (pop (crdt-durable--state-waiting crdt--durable))
        (crdt-durable--next-turn)))))

(define-crdt-message-handler merged (buffer-name)
  (when (crdt--server-p)
    (crdt--with-buffer-name buffer-name
      (when (and crdt--durable
                 (eq crdt--process (car (crdt-durable--state-merging crdt--durable))))
        (setf (crdt-durable--state-merging crdt--durable) nil)
        (crdt-durable--next-turn)))))

(define-crdt-message-handler attach (buffer-name device &optional merge)
  (let ((buffer (gethash buffer-name (crdt--session-buffer-table crdt--session))))
    (cond
     ((not (crdt--server-p)))
     ((not (and buffer (buffer-live-p buffer)))
      (crdt--send-string crdt--process (crdt--format-message `(remove ,buffer-name))))
     ((not (buffer-local-value 'crdt--durable buffer))
      (crdt-process-message-1 `(get ,buffer-name)))
     ((and merge (not (with-current-buffer buffer
                        (crdt-durable--take-turn crdt--process device)))))
     (t
      ;; The device may have an older connection which we don't know is dead yet.
      ;; Anything still arriving there will be sent again over this one.
      (dolist (client (crdt--session-network-clients crdt--session))
        (when (equal device (cdr (assoc buffer-name (process-get client 'crdt-attached))))
          (crdt-durable--forget-attachment client buffer-name)))
      (with-current-buffer buffer
        (let ((entry (assoc device (crdt-durable--state-devices crdt--durable))))
          (when (crdt-durable--can-write-p (crdt--client-id))
            (unless entry
              (let ((site-id (crdt-durable--state-next-site crdt--durable)))
                (when (>= site-id crdt--max-value)
                  (error "Too many devices"))
                (crdt-durable--set-site device site-id)
                (crdt-durable--append (list device 0 (list 'site site-id)))
                (crdt-durable--store-flush (crdt-durable--state-store crdt--durable))
                (setq entry (assoc device (crdt-durable--state-devices crdt--durable)))))
            (push (cons buffer-name device) (process-get crdt--process 'crdt-attached))
            (crdt-durable--schedule-ack))
          (crdt--send-string
           crdt--process
           (crdt--format-message
            `(attached ,buffer-name ,(crdt-durable--state-epoch crdt--durable)
                       ,(cadr entry) ,(or (cddr entry) 0))))
          (crdt--without-pending-input
            (crdt--sync-buffer-to-client buffer))))))))

(define-crdt-message-handler op (buffer-name seq message)
  (let ((buffer (gethash buffer-name (crdt--session-buffer-table crdt--session)))
        (device (cdr (assoc buffer-name (process-get crdt--process 'crdt-attached)))))
    (when (and (crdt--server-p) device buffer (buffer-live-p buffer))
      (with-current-buffer buffer
        (let ((entry (assoc device (crdt-durable--state-devices crdt--durable))))
          (when (> seq (cddr entry))
            (condition-case err
                (progn
                  (unless (and (memq (car message) '(insert delete))
                               (equal (nth 1 message) buffer-name))
                    (error "Not an edit of %s" buffer-name))
                  (setf (nth 2 message) (crdt--client-id))
                  ;; Nothing is actually sent to other clients until we return,
                  ;; so the journal is always ahead of them
                  (let ((crdt--inhibit-recover t))
                    (crdt-process-message-1 message))
                  (setf (cddr entry) seq)
                  (crdt-durable--append (list device seq message))
                  (crdt-durable--schedule-ack)
                  (crdt-durable--schedule-save))
              (error
               ;; Don't accept what comes after it, or the client would think
               ;; that we've got everything
               (crdt-durable--forget-attachment crdt--process buffer-name)
               (crdt--send-string
                crdt--process
                (crdt--format-message
                 `(error ,buffer-name ,(car err)
                         ,(crdt--readable-encode (cdr err)))))))))))))

(define-crdt-message-handler ping ()
  (process-put crdt--process 'crdt-pinged t)
  (crdt--send-string crdt--process (crdt--format-message '(pong))))

(define-crdt-message-handler pong ())

;;;###autoload
(cl-defun crdt-durable-serve (files &key (port 6530) directory password (name "Server") phones tasks)
  "Share FILES on PORT from a headless Emacs, and never return.
Keep the state needed for merging offline edits in DIRECTORY. Clients have to
know PASSWORD, unless it's nil. NAME is the name displayed to them.

PHONES is a list of (NAME . DIRECTORY). Each directory gets a copy of FILES, for
Syncthing to share with a single phone. See `crdt-phone-add'.

TASKS is the path of a Unix socket for programs which want to know about the TODOs
in FILES, and to change them. See `crdt-tasks-serve'."
  (setq crdt--headless t)
  (let ((session (crdt-new-session port nil password name '(crdt-write-access-fcaps))))
    (crdt-durable-enable-server session directory)
    (dolist (file files)
      (crdt-durable-share-file file session))
    (pcase-dolist (`(,name . ,directory) phones)
      (crdt-phone-add session name directory))
    (when tasks (crdt-tasks-serve session tasks))
    (message "Sharing %d files on port %d" (length files) port)
    ;; During a longer wait, Emacs may run timers many seconds too late if there
    ;; are several of them
    (while t (accept-process-output nil 0.5))))

;;; Client

(defun crdt-durable--keep-buffer-p (name)
  "Whether to keep our copy of buffer NAME when the server withdraws it.
The server may just be starting up. It can't be reached until it's offered
again, but there may be edits in it which we haven't sent yet."
  (let ((buffer (gethash name (crdt--session-buffer-table crdt--session))))
    (when (and buffer (buffer-live-p buffer) (not (crdt--server-p))
               (buffer-local-value 'crdt--durable buffer))
      (with-current-buffer buffer
        (setf (crdt-durable--state-attached crdt--durable) nil
              (crdt-durable--state-requested crdt--durable) nil)
        (force-mode-line-update))
      t)))

(defun crdt-durable--buffer-offered (name)
  "Attach to buffer NAME, which the server just offered, if we aren't already."
  (crdt--with-buffer-name name
    (when (and (crdt-durable--detached-p)
               (not (crdt-durable--state-requested crdt--durable)))
      (setf (crdt-durable--state-failures crdt--durable) 0)
      (crdt-durable--request-buffer))))

(defvar crdt-durable--device-directories (make-hash-table :test 'equal)
  "Map values of `crdt-offline-directory' to the part of it we've claimed.")

(defun crdt-durable--process-identity (pid)
  "Return something identifying the running process PID, or nil."
  (let ((start (alist-get 'start (process-attributes pid))))
    (and start (list (system-name) pid (format-time-string "%s" start)))))

(defun crdt-durable--claim-directory (directory)
  "Claim a subdirectory of DIRECTORY which no other running Emacs uses.
Two instances sharing a device ID would confuse each other's edits."
  (or (gethash directory crdt-durable--device-directories)
      (puthash
       directory
       (cl-loop
        for i from 0
        for candidate = (expand-file-name (format "%s-%d" (system-name) i) directory)
        for lock = (expand-file-name "lock" candidate)
        do (make-directory candidate t)
        (set-file-modes candidate #o700)
        (let ((owner (ignore-errors (car (crdt-durable--read-forms lock)))))
          (unless (and owner (equal owner (crdt-durable--process-identity (nth 1 owner))))
            (ignore-errors (delete-file lock))))
        when (ignore-errors
               (crdt-durable--with-io
                 (write-region (prin1-to-string (crdt-durable--process-identity (emacs-pid)))
                               nil lock nil 'silent nil 'excl))
               t)
        return candidate)
       crdt-durable--device-directories)))

(defun crdt-durable--detached-p ()
  "Whether this buffer is a client's, and not in touch with the server."
  (and crdt--durable
       (not (crdt--server-p))
       (not (crdt-durable--state-attached crdt--durable))))

(defun crdt-durable--client-save ()
  "Update the offline copy of the current buffer."
  (let ((state crdt--durable))
    ;; without an epoch, we never got the buffer's contents
    (when (crdt-durable--state-epoch state)
      (crdt-durable--store-write
       (crdt-durable--state-store state)
       (list :epoch (crdt-durable--state-epoch state)
             :server-id (crdt-durable--client-server-id (crdt--session-durable crdt--session))
             :name crdt--buffer-network-name
             :url (crdt--session-urlstr crdt--session)
             :mode major-mode
             :site-id crdt--site-id
             :next-seq (crdt-durable--state-next-seq state)
             :acked (crdt-durable--state-acked state)
             :pending (crdt-durable--state-pending state)
             :ids (crdt-durable--dump))))))

(defun crdt-durable--schedule-client-save (&rest _)
  "Keep the offline copy up to date with changes made by others."
  (when (and crdt--durable (not (crdt--server-p))
             (crdt-durable--state-attached crdt--durable))
    (crdt-durable--schedule-save)))

(defun crdt-durable--open-store (session name)
  "Set up the current buffer as the durable buffer NAME of client SESSION.
Fill it from the offline copy if there is one, in which case return non-nil."
  (let* ((client (crdt--session-durable session))
         (store (crdt-durable--make-store
                 :file (expand-file-name
                        (concat (secure-hash 'sha1
                                             (encode-coding-string
                                              (concat (crdt-durable--client-server-id client)
                                                      "/" name)
                                              'utf-8))
                                ".state")
                        (crdt-durable--client-directory client))))
         (stored (crdt-durable--store-read store))
         (snapshot (car stored))
         (state (crdt-durable--make-state :store store)))
    (setq crdt--durable state)
    (when snapshot
      (setf (crdt-durable--state-epoch state) (plist-get snapshot :epoch)
            (crdt-durable--state-next-seq state) (plist-get snapshot :next-seq)
            (crdt-durable--state-acked state) (plist-get snapshot :acked)
            (crdt-durable--state-pending state) (plist-get snapshot :pending))
      (setq crdt--site-id (plist-get snapshot :site-id))
      (let ((crdt--inhibit-update t)
            (inhibit-read-only t))
        (erase-buffer)
        (crdt-durable--load (plist-get snapshot :ids))
        (pcase-dolist (`(,seq ,message ,deleted) (cdr stored))
          (crdt-durable--apply message)
          (push (list seq message deleted) (crdt-durable--state-pending state))
          (setf (crdt-durable--state-next-seq state) (1+ seq))))
      (goto-char (point-min))
      ;; the journal may end in a torn entry, so start a new one
      (crdt-durable--client-save)
      (let ((mode (plist-get snapshot :mode)))
        (when (and (not (eq mode major-mode))
                   (fboundp mode)
                   (string-suffix-p "-mode" (symbol-name mode)))
          (with-demoted-errors "CRDT: %S" (funcall mode))))
      (unless crdt--site-id (read-only-mode))
      t)))

(defun crdt-durable--request-buffer ()
  "Ask the server for the current buffer, telling it who we are.
Return non-nil if we already had an offline copy."
  (let* ((session crdt--session)
         (loaded (unless crdt--durable
                   (crdt-durable--open-store session crdt--buffer-network-name))))
    (setf (crdt-durable--state-attached crdt--durable) nil)
    (if (> (cl-incf (crdt-durable--state-failures crdt--durable)) 5)
        (display-warning
         'crdt (format "The server keeps rejecting edits to %s. They're kept locally."
                       (buffer-name))
         :error)
      (setf (crdt-durable--state-requested crdt--durable) t)
      (crdt--broadcast-maybe
       (crdt--format-message
        `(attach ,crdt--buffer-network-name
                 ,(crdt-durable--client-device (crdt--session-durable session))
                 ,(and (crdt-durable--state-pending crdt--durable) t)))))
    loaded))

(defun crdt-durable--rescue (reason)
  "Save the text of the current buffer to a separate file because of REASON."
  (let* ((directory (expand-file-name "rescued" (crdt--session-offline-directory crdt--session)))
         (file (expand-file-name
                (concat (format-time-string "%Y%m%dT%H%M%S-")
                        (replace-regexp-in-string "/" "!" crdt--buffer-network-name))
                directory))
         (text (save-restriction
                 (widen)
                 (buffer-substring-no-properties (point-min) (point-max)))))
    (make-directory directory t)
    (setq file (make-temp-file (concat file "-")))
    (crdt-durable--with-io (crdt-durable--write-atomically file text))
    (display-warning 'crdt (format "%s: %s\nYour version was saved to %s"
                                   crdt--buffer-network-name reason file)
                     :error)))

(define-crdt-message-handler durable (server-id)
  (unless (crdt--server-p)
    (let* ((session crdt--session)
           (client (crdt--session-durable session))
           (other (cl-find-if
                   (lambda (other)
                     (let ((durable (crdt--session-durable other)))
                       (and (not (eq other session))
                            (crdt-durable--client-p durable)
                            (equal server-id (crdt-durable--client-server-id durable))
                            (equal (crdt--session-offline-directory other)
                                   (crdt--session-offline-directory session)))))
                   crdt--session-list)))
      (if other
          (progn
            (display-warning 'crdt (format "Already connected to this server as %s"
                                           (crdt--session-urlstr other)))
            (crdt--stop-session session))
        (unless client
          (setq client (crdt-durable--make-session-client session server-id)))
        (unless (equal server-id (crdt-durable--client-server-id client))
          ;; Same address, different server. This finds out that none of its
          ;; buffers have the epoch we know.
          (setf (crdt-durable--client-server-id client) server-id))
        (setf (crdt-durable--client-attempts client) 0
              (crdt-durable--client-needs-password client) nil)
        (dolist (buffer (crdt-durable--buffers session))
          (with-current-buffer buffer
            (setf (crdt-durable--state-failures crdt--durable) 0)
            (crdt-durable--request-buffer)))))))

(defun crdt-durable--make-session-client (session server-id)
  "Make client SESSION durable. It's connected to the server with SERVER-ID."
  (let ((directory (crdt-durable--claim-directory
                    (expand-file-name (crdt--session-offline-directory session)))))
    (setf (crdt--session-durable session)
          (crdt-durable--make-client
           :server-id server-id
           :directory directory
           :device (crdt-durable--persistent-id (expand-file-name "device-id" directory))
           :ping-timer (run-at-time crdt-durable-ping-interval crdt-durable-ping-interval
                                    #'crdt-durable--client-tick session)))))

(define-crdt-message-handler attached (buffer-name epoch site-id last-seq)
  (crdt--with-buffer-name buffer-name
    (when (and crdt--durable (not (crdt--server-p)))
      (let ((state crdt--durable))
        (cond
         ((not (equal epoch (crdt-durable--state-epoch state)))
          (when (and (crdt-durable--state-epoch state)
                     (crdt-durable--state-pending state))
            (crdt-durable--rescue
             "The server lost its history, so edits made offline can't be merged"))
          (setf (crdt-durable--state-epoch state) epoch
                (crdt-durable--state-acked state) last-seq
                (crdt-durable--state-pending state) nil))
         ((< last-seq (crdt-durable--state-acked state))
          (crdt-durable--rescue
           "The server lost some edits it had already saved (was a backup restored?)")
          (setf (crdt-durable--state-acked state) last-seq)))
        (setf (crdt-durable--state-next-seq state)
              (max (crdt-durable--state-next-seq state) (1+ last-seq))
              (crdt-durable--state-incoming-seq state) last-seq)
        (setq crdt--site-id site-id)))))

(defun crdt-durable--sync (ids)
  "Merge IDS, the server's version of this buffer, with our unsent edits.
Return nil if the buffer isn't durable."
  (cond
   ((not crdt--durable) nil)
   ((not (crdt-durable--state-incoming-seq crdt--durable))
    ;; the server didn't say `attached' first, so it doesn't do this for BUFFER
    (setq crdt--durable nil))
   (t
    (let* ((state crdt--durable)
           (user-id (crdt--session-local-id crdt--session))
           ;; Edits the server has seen but not acknowledged are still pending,
           ;; since a crash could make it forget them
           (unseen (cl-remove-if (lambda (edit)
                                   (<= (car edit) (crdt-durable--state-incoming-seq state)))
                                 (reverse (crdt-durable--state-pending state))))
           (target (current-buffer))
           (merge (and unseen (crdt-durable--org-p)))
           (dump (and merge (crdt-durable--dump)))
           (mine (and merge (crdt-durable--with-dump dump #'ignore)))
           (base (and merge (crdt-durable--with-dump
                             dump (lambda ()
                                    (mapc #'crdt-durable--undo (reverse unseen))))))
           theirs)
      (setf (crdt-durable--state-incoming-seq state) nil)
      (with-temp-buffer
        (setq buffer-undo-list t)
        (cl-loop for (content id) in ids
                 ;; keep the text properties, which contain the author
                 do (insert (propertize content 'crdt-id (cons id nil))))
        (setq theirs (buffer-string))
        (pcase-dolist (`(,_ ,message) unseen)
          (crdt-durable--apply message user-id))
        (let ((source (current-buffer)))
          (with-current-buffer target
            (if (= (length (crdt-durable--blocks)) 0)
                ;; possibly still says "Synchronizing with server..."
                (let ((inhibit-read-only t))
                  (erase-buffer)
                  (insert-buffer-substring source)
                  (goto-char (point-min)))
              (crdt-durable--become source)))))
      (add-hook 'after-change-functions #'crdt-durable--schedule-client-save nil t)
      (setf (crdt-durable--state-attached state) t
            (crdt-durable--state-requested state) nil)
      ;; The IDs in the journal mean nothing without a snapshot, so make sure
      ;; that there's one before accepting any edits
      (when (= 0 (crdt-durable--store-generation (crdt-durable--state-store state)))
        (crdt-durable--save))
      (pcase-dolist (`(,seq ,message) unseen)
        (crdt-durable--send-edit seq message))
      (when merge
        (crdt-durable--improve-merge base mine theirs))
      (crdt--broadcast-maybe (crdt--format-message `(merged ,crdt--buffer-network-name)))
      (crdt-durable--schedule-save)
      (when unseen
        (message "Sent %d offline edits to %s" (length unseen) (buffer-name)))
      t))))

(put 'crdt-durable--schedule-client-save 'permanent-local-hook t)

(defun crdt-durable--send-edit (seq message)
  "Send MESSAGE, which has number SEQ, to the server."
  (crdt--broadcast-maybe
   (crdt--format-message `(op ,crdt--buffer-network-name ,seq ,message))))

(define-crdt-message-handler ack (buffer-name seq)
  (crdt--with-buffer-name buffer-name
    (when (and crdt--durable (not (crdt--server-p)))
      (let ((state crdt--durable))
        (setf (crdt-durable--state-failures state) 0
              (crdt-durable--state-acked state) (max seq (crdt-durable--state-acked state))
              (crdt-durable--state-pending state)
              (cl-delete-if (lambda (edit) (<= (car edit) seq))
                            (crdt-durable--state-pending state)))
        (crdt-durable--schedule-save)))))

(defun crdt-durable--client-tick (session)
  "Check whether the connection of SESSION still works."
  (let ((process (crdt--session-network-process session)))
    (when (and process (process-live-p process))
      (if (> (- (float-time) (or (process-get process 'crdt-last-heard) 0))
             crdt-durable-timeout)
          ;; runs the sentinel, which calls `crdt-durable--client-closed'
          (delete-process process)
        (when (and (eq (process-status process) 'open)
                   (not (process-get process 'crdt-reconnecting)))
          (crdt--send-string process (crdt--format-message '(ping))))))))

(defun crdt-durable--client-closed (session)
  "Go offline after the connection of SESSION was lost.
Return nil if SESSION doesn't support that."
  (let ((client (crdt--session-durable session)))
    (when (crdt-durable--client-p client)
      (let* ((crdt--session session)
             (process (crdt--session-network-process session))
             (contacts (crdt--session-contact-table session))
             (own-id (crdt--session-local-id session))
             (own-contact (gethash own-id contacts)))
        (maphash
         (lambda (name buffer)
           (when (and buffer (buffer-live-p buffer))
             (with-current-buffer buffer
               (if (not crdt--durable)
                   (progn (puthash name nil (crdt--session-buffer-table session))
                          (crdt-mode 0)
                          (setq crdt--session nil))
                 (when (crdt-durable--state-attached crdt--durable)
                   (setf (crdt-durable--state-attached crdt--durable) nil)
                   (with-demoted-errors "CRDT: %S" (crdt-durable--save)))
                 (setf (crdt-durable--state-incoming-seq crdt--durable) nil
                       (crdt-durable--state-requested crdt--durable) nil)
                 (setq crdt--buffer-sync-callback nil)
                 (crdt--clear-pseudo-cursor-table)
                 (setq crdt--pseudo-cursor-table (make-hash-table)))
               (force-mode-line-update))))
         (crdt--session-buffer-table session))
        (setf (crdt--session-follow-user-id session) nil)
        (clrhash contacts)
        (when own-contact
          (setf (crdt--contact-metadata-focus own-contact) nil)
          (puthash own-id own-contact contacts))
        (when process
          ;; killing the buffer would call us again
          (set-process-sentinel process #'ignore)
          (when (process-buffer process)
            (kill-buffer (process-buffer process))))
        (crdt--refresh-users-maybe)
        (crdt--refresh-sessions-maybe)
        (when (= 0 (crdt-durable--client-attempts client))
          (message "Lost connection to %s, working offline" (crdt--session-urlstr session)))
        (crdt-durable--schedule-reconnect session)
        t))))

(defun crdt-durable--schedule-reconnect (session)
  "Try to connect SESSION again after a while."
  (let* ((client (crdt--session-durable session))
         (attempt (crdt-durable--client-attempts client))
         (delay (or (nth attempt crdt-durable-reconnect-delays)
                    (car (last crdt-durable-reconnect-delays)))))
    (cl-incf (crdt-durable--client-attempts client))
    (when (crdt-durable--client-reconnect-timer client)
      (cancel-timer (crdt-durable--client-reconnect-timer client)))
    (setf (crdt-durable--client-reconnect-timer client)
          (run-at-time delay nil #'crdt-durable-reconnect session))))

(defun crdt-durable--logged-in-p (session)
  "Whether client SESSION is connected, and past the handshake."
  (let ((process (crdt--session-network-process session)))
    (and process (process-live-p process)
         (not (process-get process 'crdt-reconnecting)))))

(defun crdt-durable--drop-connection (session)
  "Close the connection of SESSION, which isn't logged in, without a retry."
  (let ((process (crdt--session-network-process session)))
    (when process
      (set-process-sentinel process #'ignore)
      (delete-process process)
      (when (process-buffer process)
        (kill-buffer (process-buffer process))))))

(defun crdt-durable-reconnect (session &optional ask)
  "Connect SESSION again now, if it's offline. Doesn't block.
If ASK is non-nil, as it is interactively, start over if we're still trying to
log in, and ask for the password if it turns out that we need one."
  (interactive (list (crdt--read-session-maybe 'client) t))
  (when (and ask (crdt-durable--client-p (crdt--session-durable session))
             (not (crdt-durable--logged-in-p session)))
    (crdt-durable--drop-connection session)
    (setf (crdt-durable--client-needs-password (crdt--session-durable session)) nil))
  (let* ((client (crdt--session-durable session))
         (process (crdt--session-network-process session))
         (contacts (crdt--session-contact-table session))
         (url (crdt--session-url session)))
    (unless (crdt-durable--client-p client)
      (user-error "This session doesn't support reconnecting"))
    (when (crdt-durable--client-reconnect-timer client)
      (cancel-timer (crdt-durable--client-reconnect-timer client))
      (setf (crdt-durable--client-reconnect-timer client) nil))
    (unless (and process (process-live-p process))
      ;; `login' moves this to our new user ID
      (puthash nil (gethash (crdt--session-local-id session) contacts) contacts)
      (condition-case err
          (let ((process
                 (apply #'make-network-process
                        :name "CRDT Client"
                        :buffer (generate-new-buffer " *crdt-client*")
                        :host (url-host url) :service (url-portspec url)
                        :nowait t
                        :filter #'crdt--network-filter
                        :filter-multibyte nil
                        :sentinel #'crdt--client-process-sentinel
                        :coding '(binary . utf-8-unix)
                        :plist (list 'crdt-session session
                                     'crdt-client t
                                     'crdt-reconnecting t
                                     'crdt-may-ask ask
                                     'crdt-last-heard (float-time))
                        (when (equal (url-type url) "eins")
                          (list :tls-parameters
                                (cons 'gnutls-x509pki
                                      (gnutls-boot-parameters
                                       :type 'gnutls-x509pki
                                       :hostname (url-host url))))))))
            (set-process-query-on-exit-flag process nil)
            (setf (crdt--session-network-process session) process))
        (error
         (message "Can't connect to %s: %s" (crdt--session-urlstr session)
                  (error-message-string err))
         (crdt-durable--schedule-reconnect session))))))

(defun crdt-durable--client-opened (process)
  "Say hello after PROCESS has connected in the background."
  (when (process-get process 'crdt-reconnecting)
    (crdt--send-string process (crdt--format-message `(hello ,crdt-protocol-version)))))

(defun crdt-durable--find-password (session rejected)
  "Look up the password for SESSION, or ask the user. Return nil if they quit.
REJECTED means that the server didn't accept the last one."
  (let* ((url (crdt--session-url session))
         (host (url-host url))
         (port (url-portspec url))
         (password
          (or (and (not rejected)
                   (require 'auth-source nil t)
                   (with-demoted-errors "CRDT: %S"
                     (auth-source-pick-first-password
                      :host host :port (format "%s" port) :user "crdt")))
              (read-passwd (format "%sPassword for %s:%s: "
                                   (if rejected "The server rejected the password. " "")
                                   host port)))))
    (and password (not (string-empty-p password)) password)))

(defun crdt-durable--need-password (session reason ask)
  "Stop trying to connect SESSION until there's a password.
REASON is `missing' or `rejected'. Ask for one if ASK is non-nil."
  (let ((client (crdt--session-durable session)))
    (when (and (memq session crdt--session-list) (crdt-durable--client-p client))
      (setf (crdt-durable--client-needs-password client) reason)
      (crdt-durable--drop-connection session)
      (dolist (buffer (crdt-durable--buffers session))
        (with-current-buffer buffer (force-mode-line-update)))
      (let ((password (and ask
                           ;; timers normally can't be interrupted
                           (let ((inhibit-quit nil))
                             (condition-case nil
                                 (crdt-durable--find-password
                                  session (eq reason 'rejected))
                               (quit nil))))))
        (cond
         ;; the session may have been stopped or logged in while we were asking
         ((not (and (memq session crdt--session-list)
                    (crdt-durable--client-needs-password client))))
         (password
          (setf (crdt--session-password session) password)
          (crdt-durable-reconnect session t))
         (t
          (message "%s %s, working offline. Connect again to enter it"
                   (crdt--session-urlstr session)
                   (if (eq reason 'rejected) "rejected the password" "needs a password"))))))))

(defun crdt-durable--get-password ()
  "Return a copy of the password for the current session, or nil.
When reconnecting, only use the one we remember. Looking it up could make a
password manager ask for something while the user is busy with something else."
  (let* ((session crdt--session)
         (rejected (process-get crdt--process 'crdt-password-sent)))
    (when rejected (setf (crdt--session-password session) nil))
    (process-put crdt--process 'crdt-password-sent t)
    (cond
     ((crdt--session-password session))
     ((process-get crdt--process 'crdt-reconnecting)
      ;; not from within the process filter
      (run-at-time 0 nil #'crdt-durable--need-password session
                   (if rejected 'rejected 'missing)
                   (process-get crdt--process 'crdt-may-ask)))
     (t (setf (crdt--session-password session)
              (crdt-durable--find-password session rejected))))
    ;; computing the response wipes the string
    (and (crdt--session-password session)
         (copy-sequence (crdt--session-password session)))))

(defun crdt-durable--existing-session (url)
  "Return the durable client session connected to URL, or nil."
  (cl-find-if (lambda (session)
                (and (crdt-durable--client-p (crdt--session-durable session))
                     (equal url (crdt--session-urlstr session))
                     (equal crdt-offline-directory
                            (crdt--session-offline-directory session))))
              crdt--session-list))

(defun crdt-offline--copies ()
  "Return the snapshots of all buffers available offline."
  (let ((directory (crdt-durable--claim-directory
                    (expand-file-name crdt-offline-directory))))
    (cl-loop for file in (directory-files directory t "\\.state\\'")
             for snapshot = (with-demoted-errors "CRDT: %S"
                              (car (crdt-durable--read-forms file)))
             when snapshot collect snapshot)))

(defun crdt-durable--make-offline-session (url server-id)
  "Return a new session for URL which isn't connected.
SERVER-ID is nil if we've never been connected to it."
  (let ((session (crdt--make-session :local-id -1 :local-clock 0
                                     :local-name crdt-default-name
                                     :offline-directory crdt-offline-directory
                                     :urlstr url
                                     :url (url-generic-parse-url url))))
    (crdt-durable--make-session-client session server-id)
    (push session crdt--session-list)
    session))

;;;###autoload
(defun crdt-offline-open (url name)
  "Open the offline copy of buffer NAME from the server at URL.
It's merged once the server can be reached, which we'll keep trying."
  (interactive
   (let* ((choices (mapcar (lambda (copy)
                             (cons (format "%s at %s" (plist-get copy :name)
                                           (plist-get copy :url))
                                   copy))
                           (crdt-offline--copies)))
          (copy (if choices
                    (cdr (assoc (completing-read "Open offline copy: " choices nil t)
                                choices))
                  (user-error "There are no offline copies"))))
     (list (plist-get copy :url) (plist-get copy :name))))
  (let ((copy (or (cl-find-if (lambda (copy) (and (equal url (plist-get copy :url))
                                                  (equal name (plist-get copy :name))))
                              (crdt-offline--copies))
                  (user-error "There's no offline copy of %s from %s" name url)))
        (session (crdt-durable--existing-session url)))
    (unless session
      (setq session (crdt-durable--make-offline-session url (plist-get copy :server-id)))
      (crdt-durable-reconnect session (called-interactively-p 'any)))
    (let* ((table (crdt--session-buffer-table session))
           (buffer (gethash name table)))
      (unless (and buffer (buffer-live-p buffer))
        (setq buffer (generate-new-buffer (format "%s<%s>" name url)))
        (puthash name buffer table)
        (with-current-buffer buffer
          (setq crdt--buffer-network-name name
                crdt--session session)
          (crdt-mode)
          (crdt--request-buffer)))
      (when (called-interactively-p 'any) (pop-to-buffer buffer))
      buffer)))

;;;###autoload
(defun crdt-durable-connect (url &optional password)
  "Connect to the durable server at URL, using PASSWORD if it wants one.
If that's nil and there's no other way to get it, ask for it.

If there are offline copies of the server's buffers, open them. In that case
this doesn't wait for the server, and also works when it can't be reached.
Calling this again reconnects, using the new PASSWORD. Return the session."
  (let* ((url (url-recreate-url (url-generic-parse-url url)))
         (session (crdt-durable--existing-session url)))
    (unless session
      (dolist (copy (crdt-offline--copies))
        (when (equal url (plist-get copy :url))
          (crdt-offline-open url (plist-get copy :name))))
      (setq session (crdt-durable--existing-session url)))
    (if (not session)
        (progn
          (setq session (crdt-connect url crdt-default-name))
          ;; it's asked for once Emacs is idle
          (when password
            (setf (crdt--session-password session) (copy-sequence password))))
      (unless (crdt-durable--logged-in-p session)
        (when password
          (setf (crdt--session-password session) (copy-sequence password)))
        (crdt-durable-reconnect session t))
      (let ((crdt--session session))
        (crdt-list-buffers)))
    session))

(provide 'crdt-durable)
(require 'crdt-org-merge)
(require 'crdt-phone)
(require 'crdt-tasks)
(require 'crdt-files)
;;; crdt-durable.el ends here
