;;; crdt-phone.el --- Share files with phones through Syncthing  -*- lexical-binding: t; -*-

;; This file is part of a fork of crdt.el, see README.org.

;;; Commentary:

;; Each phone has a directory on the server, which contains a copy of every
;; shared file, and which Syncthing shares with only that phone. We put new
;; versions there, and merge what the phone does to them.
;;
;; To merge an edit, we have to know which version it was made to. There are two
;; cases:
;;
;; - Syncthing replaces the file, without making a conflict file. It only does
;;   that if the phone had seen everything we did, so that's the version we put
;;   there last. But an app may still have shown an older one, and overwritten the
;;   file anyway. If it looks like that, we use the older one.
;;
;; - There's a conflict file. The phone had an older version, but we don't know
;;   which. So we keep the old ones, and take the one which has the most in
;;   common with it. What the phone put into the file before and after that edit
;;   also tells us which ones are possible.
;;
;; We merge and delete the conflict files made by Syncthing. The only ones the
;; user gets to see are ours. If the phone changed the same thing as somebody
;; else, we put a conflict file next to the merged one, which only differs in
;; that. An app like Bloom can ask what to do about it, and whatever it does is
;; merged like any other edit. Once the conflict file is gone, we consider the
;; conflict resolved.

;;; Code:

(require 'crdt)

(defvar crdt-durable--diff-tokens)

(defcustom crdt-phone-interval 1
  "Seconds between checks for changes made by phones."
  :type 'number
  :group 'crdt)

(defcustom crdt-phone-delay 2
  "Seconds without edits after which phones get a new version of a file.
What another phone did is passed on immediately, since it's complete already."
  :type 'number
  :group 'crdt)

(defcustom crdt-phone-max-delay 10
  "Seconds after which phones get a new version even if there are more edits."
  :type 'number
  :group 'crdt)

(defcustom crdt-phone-conflict-delay 10
  "Seconds to wait after a phone changed something while there's a conflict.
Resolving it can change several files, and we want to see all of that."
  :type 'number
  :group 'crdt)

(defcustom crdt-phone-max-versions 1000
  "How many old versions of a file to keep for merging what a phone does."
  :type 'integer
  :group 'crdt)

(defcustom crdt-phone-max-stale-versions 300
  "How many old versions an app may still have open when it changes a file."
  :type 'integer
  :group 'crdt)

(defvar crdt-phone--burst 60
  "Versions made within this many seconds of the last are considered one change.")

(cl-defstruct (crdt-phone (:constructor crdt-phone--make))
  name directory
  state-directory
  files)                     ; hash table from buffer names to `crdt-phone--file'

(cl-defstruct (crdt-phone--file (:constructor crdt-phone--make-file))
  path
  prefix                     ; of the files where we store things about this one
  versions                   ; list of `crdt-phone--version', newest first
  current                    ; number of the one that's in the file
  incomplete                 ; whether we had to forget old versions
  uncertain                  ; whether we may have crashed before updating this
  conflict                   ; `crdt-phone--conflict' or nil
  next                       ; (SEQ . CONFLICT) for after merging edit SEQ
  stamp                      ; of the directory and files when we last looked
  tick                       ; `buffer-chars-modified-tick' back then
  changed                    ; (FIRST-TIME . LAST-TIME) of edits it doesn't have
  resolved                   ; number of the version the user resolved a conflict in
  hold)                      ; (STAMP . TIME) while waiting for more changes

;; The text and IDs of a version are in a separate file, since there may be many
(cl-defstruct (crdt-phone--version (:constructor crdt-phone--make-version))
  number hash
  seq                        ; number of the edit if it's from the phone
  time                       ; when the phone made it, in that case
  base                       ; number of the version that's based on, unless it was
                                        ; in a conflict file
  choice)                    ; hash of what was in our conflict file next to it

;; The user has to choose between TEXT and BASE, which are the same except for
;; what's in conflict
(cl-defstruct (crdt-phone--conflict (:constructor crdt-phone--make-conflict))
  file-name
  base                       ; merged text
  text                       ; the same with the phone's version of things
  written)                   ; whether the file was there already

;;; Storage

(defun crdt-phone--data-file (file suffix)
  (concat (crdt-phone--file-prefix file) suffix))

(defun crdt-phone--version-file (file number)
  (crdt-phone--data-file file (format ".%d" number)))

(defun crdt-phone--save (file)
  "Save what we know about FILE."
  (crdt-durable--with-io
    (crdt-durable--write-atomically
     (crdt-phone--data-file file ".phone")
     (prin1-to-string
      (list :epoch (crdt-durable--state-epoch crdt--durable)
            :versions (mapcar (lambda (version)
                                (list (crdt-phone--version-number version)
                                      (crdt-phone--version-hash version)
                                      (crdt-phone--version-seq version)
                                      (crdt-phone--version-time version)
                                      (crdt-phone--version-base version)
                                      (crdt-phone--version-choice version)))
                              (crdt-phone--file-versions file))
            :current (crdt-phone--file-current file)
            :incomplete (crdt-phone--file-incomplete file)
            :resolved (crdt-phone--file-resolved file)
            :conflict (crdt-phone--conflict-to-list (crdt-phone--file-conflict file))
            :next (pcase (crdt-phone--file-next file)
                    (`(,seq . ,conflict)
                     (cons seq (crdt-phone--conflict-to-list conflict)))))))))

(defun crdt-phone--conflict-to-list (conflict)
  (and conflict (list (crdt-phone--conflict-file-name conflict)
                      (crdt-phone--conflict-base conflict)
                      (crdt-phone--conflict-text conflict)
                      (crdt-phone--conflict-written conflict))))

(defun crdt-phone--load (file last-seq)
  "Load what we know about FILE. The phone's edits up to LAST-SEQ were merged."
  (let ((stored (car (crdt-durable--read-forms (crdt-phone--data-file file ".phone")))))
    ;; the IDs mean nothing if the server lost its history
    (unless (equal (plist-get stored :epoch) (crdt-durable--state-epoch crdt--durable))
      (setq stored nil))
    (setf (crdt-phone--file-current file) (plist-get stored :current)
          (crdt-phone--file-incomplete file) (plist-get stored :incomplete)
          (crdt-phone--file-resolved file) (plist-get stored :resolved)
          (crdt-phone--file-versions file)
          (cl-loop for (number hash seq time base choice) in (plist-get stored :versions)
                   ;; if we crashed before merging this one, start over
                   when (and (or (not seq) (<= seq last-seq))
                             (file-exists-p (crdt-phone--version-file file number)))
                   collect (crdt-phone--make-version :number number :hash hash :seq seq
                                                     :time time :base base :choice choice))
          (crdt-phone--file-conflict file)
          (pcase (let ((next (plist-get stored :next)))
                   ;; we crashed while merging this one, see `crdt-phone--merge'
                   (if (and next (<= (car next) last-seq)) (cdr next)
                     (plist-get stored :conflict)))
            (`(,name ,base ,text ,written)
             (crdt-phone--make-conflict :file-name name :base base :text text
                                        :written written)))
          ;; We save a version before using it. So if there's one newer than the
          ;; current one, we don't know which of them the phone changed.
          (crdt-phone--file-uncertain file)
          (cl-some (lambda (version)
                     (> (crdt-phone--version-number version)
                        (or (crdt-phone--file-current file) 0)))
                   (crdt-phone--file-versions file)))
    ;; delete what's not listed
    (dolist (path (file-expand-wildcards (concat (crdt-phone--file-prefix file) ".*")))
      (when (and (string-match "\\.\\([0-9]+\\)\\'" path)
                 (not (crdt-phone--find-version file (string-to-number (match-string 1 path)))))
        (delete-file path)))))

(defun crdt-phone--find-version (file number)
  (cl-find number (crdt-phone--file-versions file) :key #'crdt-phone--version-number))

(defun crdt-phone--read-version (file version)
  "Return the contents of VERSION of FILE, in the form (TEXT . IDS)."
  (let ((ids (car (crdt-durable--read-forms
                   (crdt-phone--version-file file (crdt-phone--version-number version))))))
    (cons (mapconcat #'car ids "") ids)))

(defun crdt-phone--add-version (file text ids &optional seq time base)
  "Remember that the phone may have a version of FILE with TEXT and IDS.
SEQ is the number of the edit which made it, if that's one from the phone. For
TIME and BASE, see `crdt-phone--version'."
  (let ((number (1+ (apply #'max 0 (mapcar #'crdt-phone--version-number
                                           (crdt-phone--file-versions file))))))
    (crdt-durable--with-io
      (crdt-durable--write-atomically (crdt-phone--version-file file number)
                                      (prin1-to-string ids)))
    (push (crdt-phone--make-version :number number :hash (crdt-durable--hash text)
                                    :seq seq :time time :base base)
          (crdt-phone--file-versions file))
    (when (> (length (crdt-phone--file-versions file)) crdt-phone-max-versions)
      (setf (crdt-phone--file-incomplete file) t)
      (crdt-phone--forget-versions
       file (crdt-phone--version-number
             (nth (1- crdt-phone-max-versions) (crdt-phone--file-versions file)))))
    (crdt-phone--save file)
    number))

(defun crdt-phone--forget-versions (file number)
  "Forget all versions of FILE before NUMBER."
  (setf (crdt-phone--file-versions file)
        (cl-remove-if (lambda (version)
                        (when (< (crdt-phone--version-number version) number)
                          (ignore-errors
                            (delete-file (crdt-phone--version-file
                                          file (crdt-phone--version-number version))))
                          t))
                      (crdt-phone--file-versions file))))

;;; Finding out what the phone did

(defun crdt-phone--known-p (file text &optional time)
  "Return the version of FILE with TEXT if that's nothing new.
If it's one the phone made, it has to be from TIME. Otherwise, the user went back
to it, for example to resolve a conflict."
  (let ((hash (crdt-durable--hash text)))
    (cl-find-if (lambda (version)
                  (and (equal hash (crdt-phone--version-hash version))
                       (or (not (crdt-phone--version-seq version))
                           (equal time (crdt-phone--version-time version)))))
                (crdt-phone--file-versions file))))

(defun crdt-phone--find-choice (file text)
  "Return the version of FILE next to which we put a conflict file with TEXT.
If there are several, we can't tell whether the phone had more than the first."
  (cl-find (crdt-durable--hash text) (crdt-phone--file-versions file)
           :key #'crdt-phone--version-choice :test #'equal :from-end t))

(defun crdt-phone--oldest-choice (file)
  "Return the first version of FILE with a conflict file since the phone's last edit.
If we crashed before writing the current conflict file, the phone only had an
earlier one."
  (cl-loop with oldest
           for version in (crdt-phone--file-versions file)
           until (crdt-phone--version-base version)
           when (crdt-phone--version-choice version) do (setq oldest version)
           finally return oldest))

(defun crdt-phone--line-counts (text)
  "Return a table of the lines of TEXT which tell us where it came from.
Two people may well do the same to a heading, like marking it as done, or
scheduling it for today. So only what they wrote counts."
  (let ((counts (make-hash-table :test 'equal)) (case-fold-search nil))
    (dolist (line (split-string text "\n"))
      (unless (string-match-p (rx bos (* blank)
                                  (or eos
                                      (seq ":" (+ (not (any blank ":"))) ":")
                                      (seq (or "SCHEDULED" "DEADLINE" "CLOSED" "CLOCK") ":")))
                              line)
        (setq line (replace-regexp-in-string
                    (rx (or (seq bos (+ "*") (+ blank) (? (+ (any upper "-")) (+ blank))
                                 (? "[#" nonl "]" (+ blank)))
                            (seq bos (* blank) (any "-+") " [" nonl "] ")
                            (seq (+ blank) ":" (+ (any alnum "_@#%:")) ":" (* blank) eos)))
                    "" line t t))
        (cl-incf (gethash line counts 0))))
    counts))

(defun crdt-phone--common-lines (a b)
  "Return how many lines are in both A and B, two tables of lines."
  (let ((common 0))
    (maphash (lambda (line count) (cl-incf common (min count (gethash line b 0)))) a)
    common))

(defun crdt-phone--closest-version (file text time in-file unseen)
  "Return the version of FILE which has the most in common with TEXT.
That's an edit which the phone made at TIME. IN-FILE is non-nil unless it was in
a conflict file. If non-nil, UNSEEN is a version it hadn't seen."
  (let ((counts (crdt-phone--line-counts text))
        (versions (crdt-phone--file-versions file))
        (resolved (and in-file (crdt-phone--file-resolved file)))
        best best-common)
    ;; it deleted the conflict file which we put next to this one
    (when resolved
      (setq versions (cl-remove-if (lambda (version)
                                     (< (crdt-phone--version-number version) resolved))
                                   versions)))
    ;; Whatever the phone put into the file replaced everything older, also on the
    ;; phone. Both times are from its own clock.
    (dolist (version (crdt-phone--file-versions file))
      (when (crdt-phone--version-base version)
        (if (> time (crdt-phone--version-time version))
            (setq versions (cl-remove-if (lambda (other)
                                           (< (crdt-phone--version-number other)
                                              (crdt-phone--version-number version)))
                                         versions))
          ;; This one replaced TEXT, and is based on what it had lost against
          (setq unseen (or (crdt-phone--find-version file (crdt-phone--version-base version))
                           version)))))
    (when unseen
      (setq versions
            (cl-remove-if (lambda (version)
                            (or (>= (crdt-phone--version-number version)
                                    (crdt-phone--version-number unseen))
                                ;; the same text, but with other IDs
                                (equal (crdt-phone--version-hash version)
                                       (crdt-phone--version-hash unseen))))
                          versions)))
    ;; Only what's in TEXT tells us what the phone had. If something is missing,
    ;; it may have deleted it, or never have seen it. So if there are several,
    ;; take the oldest one. If that's wrong, the phone seems to have done what
    ;; someone else did, or something it deleted stays. The other way around, it
    ;; would seem to have deleted what it doesn't know about.
    (dolist (version versions best)
      (let ((common (crdt-phone--common-lines
                     counts (crdt-phone--line-counts
                             (car (crdt-phone--read-version file version))))))
        (when (or (not best) (>= common best-common))
          (setq best version best-common common))))))

(defun crdt-phone--subtract-lines (a b)
  "Return the strings of list A which aren't in list B, or more often than there."
  (let ((counts (make-hash-table :test 'equal)))
    (dolist (line b) (cl-incf (gethash line counts 0)))
    (cl-remove-if (lambda (line) (<= 0 (cl-decf (gethash line counts 0)))) a)))

(defun crdt-phone--line-words (line)
  "Return the words of LINE, without what many headings have in common."
  (let ((case-fold-search nil))
    (split-string (replace-regexp-in-string
                   (rx bos (+ "*") (+ blank) (? (+ (any upper "-")) (+ blank))) "" line t t)
                  "[^[:alnum:]]+" t)))

(defun crdt-phone--date-line-p (line)
  (let ((case-fold-search nil))
    (string-match-p (rx bos (* blank) (or "SCHEDULED" "DEADLINE" "CLOSED") ":") line)))

(defun crdt-phone--distance (old new)
  "Return how much was changed to get from OLD to NEW, roughly in characters.
Moving lines doesn't count. A line which was edited still has some of its words."
  (let* ((a (split-string old "\n" t)) (b (split-string new "\n" t))
         (removed (crdt-phone--subtract-lines a b)) (added (crdt-phone--subtract-lines b a))
         (removed-dates (cl-count-if #'crdt-phone--date-line-p removed))
         (added-dates (cl-count-if #'crdt-phone--date-line-p added))
         ;; These are long, but matter less than any text. Changing one is a bit
         ;; less than adding it.
         (distance (+ (* 4 (min removed-dates added-dates))
                      (* 5 (abs (- removed-dates added-dates))))))
    (setq added (mapcar (lambda (line) (cons line (crdt-phone--line-words line)))
                        (cl-remove-if #'crdt-phone--date-line-p added)))
    (dolist (line (cl-remove-if #'crdt-phone--date-line-p removed))
      (let ((words (crdt-phone--line-words line)) (best 0) match)
        (dolist (other added)
          (let ((common (length (cl-intersection words (cdr other) :test #'equal))))
            (when (> common best) (setq best common match other))))
        (if (not match) (cl-incf distance (length line))
          (setq added (delq match added))
          (cl-loop for (beg end new-beg new-end)
                   in (crdt-durable--diff-strings line (car match) crdt-durable--diff-tokens)
                   do (cl-incf distance (+ (- end beg) (- new-end new-beg)))))))
    (dolist (line added distance) (cl-incf distance (length (car line))))))

(defun crdt-phone--version-saved (file version)
  "Return when we saved VERSION of FILE."
  (or (crdt-phone--time (crdt-phone--version-file file (crdt-phone--version-number version))) 0))

(defun crdt-phone--opened-version (file text current)
  "Return the version of FILE an app probably had open when it wrote TEXT.
It replaced version CURRENT, so the phone had that. But an app which opened the
file earlier may not have loaded it, and would undo everything it didn't know.

When in doubt, that's what we assume. If it's wrong, something the user deleted
comes back, or they get to choose between two versions."
  (let* ((last (crdt-phone--version-number current))
         ;; the app knows what it wrote itself, and what the user chose
         (first (apply #'max (or (crdt-phone--file-resolved file) 0)
                       (cl-loop for version in (crdt-phone--file-versions file)
                                when (crdt-phone--version-base version)
                                collect (crdt-phone--version-number version))))
         ;; newest first
         (versions (seq-take (cl-remove-if-not
                              (lambda (version)
                                (<= first (crdt-phone--version-number version) last))
                              (crdt-phone--file-versions file))
                             crdt-phone-max-stale-versions))
         (hash (crdt-durable--hash text))
         (same (cl-position hash versions :key #'crdt-phone--version-hash :test #'equal)))
    (cond
     ((or (null (cdr versions)) (equal same 0)
          ;; what's in the conflict file is based on what's next to it
          (crdt-phone--find-choice file text))
      current)
     ;; It went back to exactly that one, so it knew about the change after it. If
     ;; that's an older one, it may not have known about later changes.
     (same
      (let* ((newer (nreverse (seq-take versions same))) (result (pop newer)))
        (while (and newer (< (- (crdt-phone--version-saved file (car newer))
                                (crdt-phone--version-saved file result))
                             crdt-phone--burst))
          (setq result (pop newer)))
        result))
     (t
      (let ((mine (crdt-phone--line-counts text))
            (known (make-hash-table :test 'equal))
            candidates best)
        ;; oldest first
        (dolist (version (reverse versions))
          (let* ((old (car (crdt-phone--read-version file version)))
                 (counts (crdt-phone--line-counts old)))
            ;; a line from this version proves that the app had it, or a newer one
            (when (cl-loop for line being the hash-keys of counts using (hash-values count)
                           thereis (and (> count (gethash line known 0))
                                        (> (gethash line mine 0) (gethash line known 0))))
              (setq candidates nil))
            (maphash (lambda (line count)
                       (puthash line (max count (gethash line known 0)) known))
                     counts)
            (push (list version old counts) candidates)))
        ;; newest first
        (pcase-dolist (`(,version ,old ,counts) candidates)
          (let ((distance (crdt-phone--distance old text)))
            (when (or (not best)
                      (< distance (nth 1 best))
                      ;; no way to tell, but it matters
                      (and (= distance (nth 1 best))
                           (not (crdt-phone--same-lines-p counts (nth 2 best)))))
              (setq best (list version distance counts)))))
        (car best))))))

(defun crdt-phone--same-lines-p (a b)
  "Whether A and B, two tables of lines, are the same."
  (and (= (hash-table-count a) (hash-table-count b))
       (cl-loop for line being the hash-keys of a using (hash-values count)
                always (eql count (gethash line b)))))

(defun crdt-phone--conflict-files (file)
  "Return the conflict files for FILE."
  (let* ((path (crdt-phone--file-path file))
         (name (file-name-nondirectory path)))
    (directory-files (file-name-directory path) t
                     (format "\\`%s\\.sync-conflict-.*%s\\'"
                             (regexp-quote (file-name-sans-extension name))
                             (regexp-quote (file-name-extension name t))))))

(defun crdt-phone--look (file)
  "Return something which changes when there may be news about FILE."
  (mapcar #'crdt-durable--file-stamp
          (cons (crdt-phone--file-path file) (crdt-phone--conflict-files file))))

;;; Merging

(defun crdt-phone--text ()
  (save-restriction
    (widen)
    (buffer-substring-no-properties (point-min) (point-max))))

(defun crdt-phone--device (phone)
  "Return the device ID of PHONE for the current buffer, creating it if needed."
  (let ((device (concat "phone " (crdt-phone-name phone))))
    (unless (assoc device (crdt-durable--state-devices crdt--durable))
      (let ((site-id (crdt-durable--state-next-site crdt--durable)))
        (crdt-durable--set-site device site-id)
        (crdt-durable--append (list device 0 (list 'site site-id)))
        (crdt-durable--store-flush (crdt-durable--state-store crdt--durable))))
    device))

(defun crdt-phone--last-seq (device)
  (cddr (assoc device (crdt-durable--state-devices crdt--durable))))

(defun crdt-phone--merge (phone file text version time replaced)
  "Merge TEXT, which PHONE made from VERSION of FILE, into the current buffer.
TIME is when it did that. REPLACED is the version TEXT replaced in the file, or
nil if it was in a conflict file.
Return the number of the version for TEXT."
  (let* ((device (crdt-phone--device phone))
         (seq (1+ (crdt-phone--last-seq device)))
         (ids (cdr (crdt-phone--read-version file version)))
         (current (crdt-durable--dump))
         (messages (mapcar #'car (crdt-durable--import-messages ids text)))
         new-ids merged-ids
         (base (crdt-durable--with-dump ids #'ignore))
         (theirs (crdt-durable--with-dump current #'ignore))
         (mine (crdt-durable--with-dump
                ids (lambda ()
                      (mapc #'crdt-durable--apply messages)
                      (setq new-ids (crdt-durable--dump)))))
         ;; combine all edits, then do it better if we know how to
         (merged (substring-no-properties
                  (crdt-durable--with-dump
                   current (lambda ()
                             (mapc #'crdt-durable--apply messages)
                             (setq merged-ids (crdt-durable--dump))))))
         (better (crdt-durable--better-merge base mine theirs 'theirs))
         (other (and better (> (cdr better) 0)
                     (car (crdt-durable--better-merge base mine theirs 'mine))))
         conflict number)
    (when (and better (not (string= (car better) merged)))
      (setq merged (car better)
            messages (append messages (mapcar #'car (crdt-durable--import-messages
                                                     merged-ids merged)))))
    (setq conflict (crdt-phone--updated-conflict (crdt-phone--file-conflict file) merged))
    (when (and other (not (string= other merged)))
      (setq conflict (crdt-phone--with-conflict file conflict merged other)))
    ;; If we crash after merging it, we have to recognize TEXT, and we mustn't
    ;; forget what's in conflict. So save that first, but only use it if SEQ was
    ;; merged.
    (setf (crdt-phone--file-next file) (cons seq conflict))
    (setq number (crdt-phone--add-version file text new-ids seq time
                                          (and replaced (crdt-phone--version-number replaced))))
    ;; a single entry, so that it's either done or not
    (crdt-durable--append (list device seq (cons 'batch messages)))
    (setf (cddr (assoc device (crdt-durable--state-devices crdt--durable))) seq)
    (crdt-durable--store-flush (crdt-durable--state-store crdt--durable))
    (crdt--without-pending-input
      (dolist (message messages)
        (save-excursion
          (crdt-durable--apply message (crdt--session-local-id crdt--session)))
        (crdt--broadcast-maybe (crdt--format-message message) nil)))
    (crdt-durable--schedule-save)
    (crdt-phone--set-conflict file conflict)
    (setf (crdt-phone--file-next file) nil)
    (crdt-phone--save file)
    number))

(defun crdt-phone--with-conflict (file conflict base text)
  "Return CONFLICT, but also let the user choose between BASE and TEXT.
CONFLICT is nil or already one for BASE, the merged version of FILE."
  (if conflict
      (let ((conflict (copy-crdt-phone--conflict conflict)))
        ;; If both are about the same thing, this leaves a note about it in the
        ;; conflict file, but nowhere else.
        (setf (crdt-phone--conflict-text conflict)
              (car (crdt-org-merge base text (crdt-phone--conflict-text conflict))))
        conflict)
    (let ((name (file-name-nondirectory (crdt-phone--file-path file))))
      (crdt-phone--make-conflict
       :file-name (format "%s.sync-conflict-%s-MERGE00%s" (file-name-sans-extension name)
                          (format-time-string "%Y%m%d-%H%M%S")
                          (file-name-extension name t))
       :base base :text text))))

(defun crdt-phone--updated-conflict (conflict text)
  "Return what CONFLICT is after the merged version changed to TEXT.
That's nil if there's nothing left to choose."
  (when conflict
    (setq conflict (copy-crdt-phone--conflict conflict))
    (unless (string= text (crdt-phone--conflict-base conflict))
      (setf (crdt-phone--conflict-text conflict)
            (car (crdt-org-merge (crdt-phone--conflict-base conflict)
                                 (crdt-phone--conflict-text conflict) text 'mine))
            (crdt-phone--conflict-base conflict) text))
    (unless (string= text (crdt-phone--conflict-text conflict))
      conflict)))

(defun crdt-phone--set-conflict (file conflict)
  "Make CONFLICT, which may be nil, the conflict for FILE."
  (if (and (crdt-phone--file-conflict file) (not conflict))
      (crdt-phone--drop-conflict file)
    (setf (crdt-phone--file-conflict file) conflict)))

(defun crdt-phone--add-conflict (file text)
  "Let the user choose between the current buffer's version of FILE and TEXT."
  (crdt-phone--update-conflict file)
  (unless (string= text (crdt-phone--text))
    (crdt-phone--set-conflict file (crdt-phone--with-conflict
                                    file (crdt-phone--file-conflict file)
                                    (crdt-phone--text) text))))

(defun crdt-phone--update-conflict (file)
  "Update the conflict for FILE after the current buffer changed."
  (crdt-phone--set-conflict file (crdt-phone--updated-conflict
                                  (crdt-phone--file-conflict file) (crdt-phone--text))))

(defun crdt-phone--drop-conflict (file)
  "Forget the conflict for FILE."
  (let ((path (crdt-phone--conflict-path file)))
    ;; in this order, since a missing file means that it's resolved
    (when (file-exists-p path) (delete-file path))
    (setf (crdt-phone--file-conflict file) nil)
    (crdt-phone--save file)))

(defun crdt-phone--conflict-path (file)
  (expand-file-name (crdt-phone--conflict-file-name (crdt-phone--file-conflict file))
                    (file-name-directory (crdt-phone--file-path file))))

;;; Changing the phone's files

(defun crdt-phone--write (file path text)
  "Write TEXT to a new temporary file for PATH, and return its name.
It's outside of the phone's directory, so that Syncthing doesn't see it."
  (let ((temp (crdt-phone--data-file file ".new"))
        (coding-system-for-write 'utf-8-unix)
        (create-lockfiles nil)
        (write-region-inhibit-fsync nil))
    (ignore-errors (delete-file temp))
    (write-region text nil temp nil 'silent)
    (when (file-exists-p path) (set-file-modes temp (file-modes path)))
    temp))

(defun crdt-phone--replace (file expected text)
  "Change the contents of FILE from EXPECTED to TEXT. EXPECTED is nil if it's missing.
Return nil if it contains something else.

Syncthing may replace the file at any time, and we mustn't overwrite that. So
move the file out of the way, and look at what we got."
  (let* ((path (crdt-phone--file-path file))
         (temp (crdt-phone--write file path text))
         (old (crdt-phone--data-file file ".old")))
    (when expected
      (condition-case nil (rename-file path old t)
        (file-missing (setq expected nil))))
    (if (and expected (not (equal expected (crdt-durable--read-file old))))
        (progn (crdt-phone--restore file) nil)
      (prog1 (condition-case nil (progn (rename-file temp path) t)
               (file-already-exists nil))
        (ignore-errors (delete-file old))))))

(defun crdt-phone--restore (file)
  "Put FILE back if we were interrupted while replacing it."
  (let ((old (crdt-phone--data-file file ".old")))
    (when (file-exists-p old)
      (condition-case nil (rename-file old (crdt-phone--file-path file))
        ;; that one is newer
        (file-already-exists (delete-file old))))))

;;; Doing it all

(defun crdt-phone--read-changes (phone file)
  "Merge what PHONE did to FILE. Return the text that's in the file now."
  (let* (;; Syncthing makes the conflict file before it replaces the other one,
         ;; so if there's one for this text, we'll see it
         (text (crdt-durable--read-file (crdt-phone--file-path file)))
         (time (crdt-phone--time (crdt-phone--file-path file)))
         (conflict (crdt-phone--file-conflict file))
         (own (and conflict (crdt-phone--conflict-path file)))
         (others (remove own (crdt-phone--conflict-files file)))
         (current (crdt-phone--find-version file (crdt-phone--file-current file))))
    (when conflict
      (let ((other (crdt-durable--read-file own)))
        (cond (other
               (setf (crdt-phone--conflict-written conflict) t)
               ;; edited by hand
               (unless (equal other (crdt-phone--conflict-text conflict))
                 (setf (crdt-phone--conflict-text conflict) other)))
              ;; deleted, so it's resolved
              ((crdt-phone--conflict-written conflict)
               (let ((version (or (crdt-phone--find-choice
                                   file (crdt-phone--conflict-text conflict))
                                  (crdt-phone--oldest-choice file))))
                 (setf (crdt-phone--file-resolved file)
                       (and version (crdt-phone--version-number version))))
               (crdt-phone--drop-conflict file)))))
    (cond
     ((not text))
     ((and current (equal (crdt-durable--hash text) (crdt-phone--version-hash current))))
     ((and (or others (crdt-phone--file-uncertain file)) (crdt-phone--known-p file text time))
      (setf (crdt-phone--file-current file)
            (crdt-phone--version-number (crdt-phone--known-p file text time))))
     ((not (crdt-phone--file-versions file))
      ;; We never put it there. The phone may have had another copy, or we lost
      ;; our state. We can't tell what's new in it, so leave that to the user.
      (crdt-phone--add-conflict file text))
     (t
      (let ((certain (not (or others (crdt-phone--file-uncertain file) (not current)))))
        (setf (crdt-phone--file-current file)
              (crdt-phone--merge-unknown
               phone file text (and certain current) (or time 0) t
               ;; our version was replaced by one that's not based on it
               (cl-some (lambda (path)
                          (crdt-phone--known-p file (or (crdt-durable--read-file path) "")))
                        others))))))
    (setf (crdt-phone--file-uncertain file) nil)
    (dolist (path others)
      (let ((other (crdt-durable--read-file path)))
        (when other
          (cond ((crdt-phone--known-p file other (crdt-phone--time path)))
                ;; It's ours, but the conflict was resolved already. Syncthing
                ;; brings it back if the phone changed it at the same time.
                ((string-match-p "-MERGE00\\.[^.]*\\'" path)
                 (crdt-phone--add-conflict file other))
                (t (crdt-phone--merge-unknown
                    ;; Syncthing keeps the time of the edit
                    phone file other nil (or (crdt-phone--time path) 0) nil
                    ;; it was replaced by ours, or by something even newer
                    (and current (equal (and text (crdt-durable--hash text))
                                        (crdt-phone--version-hash current))
                         (not (crdt-phone--version-seq current))
                         current))))
          (crdt-phone--save file)
          (delete-file path))))
    text))

(defun crdt-phone--time (path)
  "Return when the file at PATH was changed, or nil if there's none."
  (let ((attributes (file-attributes path)))
    (and attributes (float-time (file-attribute-modification-time attributes)))))

(defun crdt-phone--merge-unknown (phone file text replaced time in-file unseen)
  "Merge TEXT from PHONE into the current buffer. It replaced REPLACED in FILE.
If that's nil, we don't know which version the phone had. TIME and UNSEEN are
like in `crdt-phone--closest-version'. IN-FILE is non-nil unless it was in a
conflict file. Return the number of the version for TEXT."
  (let ((version
         (cond
          (replaced (crdt-phone--opened-version file text replaced))
          ;; The user chose what was in our conflict file. If that's still there,
          ;; it may just have saved its version again without having seen it.
          ((and (not (crdt-phone--file-conflict file))
                (crdt-phone--find-choice file text)))
          ((crdt-phone--closest-version file text time in-file unseen)))))
    (cond
     ((and version
           (not (and (crdt-phone--file-incomplete file)
                     (eq version (car (last (crdt-phone--file-versions file)))))))
      (crdt-phone--merge phone file text version time (or replaced (and in-file version))))
     (t
      ;; it may be based on a version we don't have any more
      (crdt-phone--add-conflict file text)
      (crdt-phone--file-current file)))))

(defun crdt-phone--write-changes (file old)
  "Update FILE, which contains OLD, and its conflict file. Return nil if we can't."
  (let ((text (crdt-phone--text))
        (ids (crdt-durable--dump))
        (current (crdt-phone--find-version file (crdt-phone--file-current file))))
    (crdt-phone--update-conflict file)
    (when (or (not current) (not (equal old text))
              (not (equal ids (cdr (crdt-phone--read-version file current)))))
      ;; don't use IDs which we could forget
      (crdt-durable--store-flush (crdt-durable--state-store crdt--durable))
      (let ((number (crdt-phone--add-version file text ids)))
        (if (or (equal old text) (crdt-phone--replace file old text))
            (setf (crdt-phone--file-current file) number
                  current t)
          (setq current nil))
        (when current (crdt-phone--save file))))
    (when current
      (let ((conflict (crdt-phone--file-conflict file)))
        (when conflict
          (let ((path (crdt-phone--conflict-path file)))
            (unless (equal (crdt-phone--conflict-text conflict) (crdt-durable--read-file path))
              (rename-file (crdt-phone--write file path (crdt-phone--conflict-text conflict))
                           path t))
            (setf (crdt-phone--conflict-written conflict) t
                  (crdt-phone--version-choice
                   (crdt-phone--find-version file (crdt-phone--file-current file)))
                  (crdt-durable--hash (crdt-phone--conflict-text conflict)))
            (crdt-phone--save file))))
      t)))

(defun crdt-phone--done (file)
  "Remember that we've seen the current state of FILE, unless that changed again."
  (let* ((stamp (crdt-phone--look file)) ; first, so we notice what happens after it
         (text (crdt-durable--read-file (crdt-phone--file-path file)))
         (current (crdt-phone--find-version file (crdt-phone--file-current file)))
         (conflict (crdt-phone--file-conflict file)))
    (setf (crdt-phone--file-stamp file)
          (and text current
               (equal (crdt-durable--hash text) (crdt-phone--version-hash current))
               (null (remove (and conflict (crdt-phone--conflict-path file))
                             (crdt-phone--conflict-files file)))
               stamp))))

(defun crdt-phone--sync (phone file &optional now)
  "Synchronize FILE of PHONE with the current buffer.
Unless NOW is non-nil, wait until people stop typing before updating it. Return
non-nil if the phone had something new for the others."
  (crdt-phone--restore file)
  (let ((time (float-time))
        (tick (buffer-chars-modified-tick))
        (stamp (crdt-phone--look file))
        news merged)
    (unless (equal tick (crdt-phone--file-tick file))
      (setf (crdt-phone--file-tick file) tick
            (crdt-phone--file-changed file)
            (cons (or (car (crdt-phone--file-changed file)) time) time)))
    (setq news (not (equal stamp (crdt-phone--file-stamp file))))
    (when (or now (not (crdt-phone--waiting-p file stamp time)))
      (when (or news
                (and (crdt-phone--file-changed file)
                     (or now
                         (> time (+ (cdr (crdt-phone--file-changed file)) crdt-phone-delay))
                         (> time (+ (car (crdt-phone--file-changed file))
                                    crdt-phone-max-delay)))))
        (setf (crdt-phone--file-hold file) nil)
        (let ((text (crdt-phone--read-changes phone file)))
          (setq merged (not (equal tick (buffer-chars-modified-tick))))
          (when (crdt-phone--write-changes file text)
            (crdt-phone--done file)
            (setf (crdt-phone--file-tick file) (buffer-chars-modified-tick)
                  (crdt-phone--file-changed file) nil)))))
    merged))

(defun crdt-phone--waiting-p (file stamp time)
  "Whether the user may just be resolving the conflict for FILE.
That changes more than one file. STAMP is the current state, and TIME is now."
  (and (crdt-phone--file-conflict file)
       (not (equal stamp (crdt-phone--file-stamp file)))
       (progn
         (unless (equal stamp (car (crdt-phone--file-hold file)))
           (setf (crdt-phone--file-hold file) (cons stamp time)))
         (< time (+ (cdr (crdt-phone--file-hold file)) crdt-phone-conflict-delay)))))

(defun crdt-phone--sync-all (session &optional now)
  "Synchronize all phones of SESSION. NOW is like in `crdt-phone--sync'."
  (let ((phones (crdt-durable--server-phones (crdt--session-durable session))))
    (dolist (buffer (crdt-durable--buffers session))
      (with-current-buffer buffer
        ;; If there's something new from one, the others get it right away. When
        ;; that happens in the second round as well, it's soon enough next time.
        (when (crdt-phone--sync-buffer phones now)
          (crdt-phone--sync-buffer phones now))))))

(defun crdt-phone--sync-buffer (phones now)
  "Synchronize the current buffer with PHONES. NOW is like in `crdt-phone--sync'.
Return non-nil if one of them had something new for the others."
  (let (news)
    (dolist (phone phones news)
      (condition-case-unless-debug err
          (when (crdt-phone--sync phone (crdt-phone--get-file phone) now)
            (setq news t)
            (dolist (other phones)
              (unless (eq other phone)
                ;; pretend that it has been waiting for this forever
                (setf (crdt-phone--file-changed (crdt-phone--get-file other)) (cons 0 0)))))
        (error (message "Can't synchronize %s with phone %s: %s"
                        crdt--buffer-network-name (crdt-phone-name phone)
                        (error-message-string err)))))))

(defun crdt-phone--get-file (phone)
  "Return the `crdt-phone--file' for the current buffer and PHONE."
  (or (gethash crdt--buffer-network-name (crdt-phone-files phone))
      (let ((file (crdt-phone--make-file
                   :path (expand-file-name crdt--buffer-network-name (crdt-phone-directory phone))
                   :prefix (expand-file-name (secure-hash 'sha1 crdt--buffer-network-name)
                                             (crdt-phone-state-directory phone)))))
        (crdt-phone--load file (crdt-phone--last-seq (crdt-phone--device phone)))
        (puthash crdt--buffer-network-name file (crdt-phone-files phone)))))

;;;###autoload
(defun crdt-phone-add (session name directory)
  "Share the files of SESSION, a durable server session, with a phone.
Syncthing should share DIRECTORY with the phone called NAME, and with nothing
else. DIRECTORY has to be on the same file system as the server's state."
  (let* ((server (crdt--session-durable session))
         (state-directory (expand-file-name (concat "phone-" name)
                                            (crdt-durable--server-directory server))))
    (make-directory directory t)
    (make-directory state-directory t)
    (push (crdt-phone--make :name name :directory directory :state-directory state-directory
                            :files (make-hash-table :test 'equal))
          (crdt-durable--server-phones server))
    (unless (crdt-durable--server-phone-timer server)
      (setf (crdt-durable--server-phone-timer server)
            (run-at-time crdt-phone-interval crdt-phone-interval
                         #'crdt-phone--sync-all session)))))

(provide 'crdt-phone)
;;; crdt-phone.el ends here
