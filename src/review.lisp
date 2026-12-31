;;;; Hunks: the agent's edits shown where the code is, not only in the chat.
;;;;
;;;; A file that an agent changed, through the editor or straight on disk, is
;;;; always, itself, exactly its real content: the buffer never holds a
;;;; character that is not really there, and review.lisp never writes a file,
;;;; saves a buffer, reverts one or changes one's text. Putting old text back
;;;; into the buffer is exactly where files get damaged, even when that text is
;;;; only there for show. So this is read-only: it tints what changed, moves
;;;; between hunks, lists the files, and shows the old text in a window of
;;;; its own when the editor really saw it. "Accept" only forgets the marks;
;;;; taking a change back is Lem's own undo, for a write through the editor.
;;;;
;;;; The tint is an overlay, not a text property, so it survives the
;;;; buffer's own syntax highlighting repainting the same characters
;;;; (see Lem's src/display/logical-line.lisp: overlays
;;;; composite on top of it, a text property does not).
;;;;
;;;; When the text under a hunk changes for any reason at all — typing,
;;;; undo, redo, a revert, another program, a second edit — it is dropped,
;;;; never moved by position: a buffer-local hook checks after every change.

(in-package :lem-acp)

(defvar *review-edits* t
  "NIL turns this off: a changed file just shows its new text.")

(define-attribute hunk-added-attribute
  (:light :background "#e6ffed")
  (:dark :background "#1b4721"))

(define-attribute hunk-removed-attribute
  (:light :background "#ffeef0")
  (:dark :background "#4b1818"))

(defstruct hunk
  "One changed stretch of a buffer, waiting to be looked at. The old lines
are never in the buffer: REMOVED-LINES holds them as plain strings, when
OLD-KNOWN-P says the editor really saw them (and not only an agent's claim).
ADDED-OVERLAY tints the new lines actually there; it is NIL when the hunk
only removes, and then MARKER-OVERLAY flags the spot instead, without
adding a character anywhere. MARKER-BEFORE and MARKER-AFTER are the lines
right around a removal-only spot, to notice when it no longer makes sense."
  buffer
  at ; where the hunk begins, for sorting and moving between hunks
  removed-lines
  old-known-p
  added-overlay
  added-text ; a snapshot of the new text, to notice if the user changed it
  at-buffer-end-p ; ADDED-OVERLAY ended the buffer when made: see HUNK-DRIFTED-P
  marker-overlay
  marker-before
  marker-after)

(defun buffer-hunks (buffer)
  (buffer-value buffer 'hunks))

(defun (setf buffer-hunks) (hunks buffer)
  (setf (buffer-value buffer 'hunks) hunks))

(defun buffer-hunks-known-p (buffer)
  (buffer-value buffer 'hunks-known-p))

(defun (setf buffer-hunks-known-p) (value buffer)
  (setf (buffer-value buffer 'hunks-known-p) value))

;;; Old and new text, exactly

(defun raw-lines (text)
  "TEXT split into lines, without mangling a single character of it."
  (let ((lines (uiop:split-string text :separator '(#\Newline))))
    (if (equal (first (last lines)) "") (butlast lines) lines)))

(defun join-lines (lines)
  (format nil "~{~A~^~%~}" lines))

(defun ends-with-newline-p (text)
  (and (plusp (length text)) (char= #\Newline (char text (1- (length text))))))

(defun diff-entries (old new)
  "Like DIFF, on the lines of OLD and NEW, but a change of only the final
newline (no line itself added, removed or changed) would otherwise vanish
entirely: DIFF only ever looks at the lines. Force the last line to appear
as both removed and added in that one case, so it still becomes a hunk."
  (let ((old-lines (raw-lines old)) (new-lines (raw-lines new)))
    (if (and new-lines (equal old-lines new-lines)
            (not (eq (ends-with-newline-p old) (ends-with-newline-p new))))
        (append (mapcar (lambda (line) (cons :same line)) (butlast new-lines))
                (list (cons :removed (car (last new-lines)))
                      (cons :added (car (last new-lines)))))
        (diff old-lines new-lines))))

;;; Marking hunks on top of a buffer that is already exactly NEW

(defun advance-lines (point n)
  "Move POINT forward N lines, or to the end of the buffer if there are not
that many: true of a run of added lines that is the last thing in the file,
when NEW does not itself end with a newline."
  (dotimes (i n)
    (unless (line-offset point 1)
      (buffer-end point)
      (return-from advance-lines))))

(defun forget-hunk (hunk)
  "Stop tracking HUNK without changing the buffer: its text is already
right, or was never written there to begin with."
  (let ((buffer (hunk-buffer hunk)))
    (when (hunk-added-overlay hunk) (delete-overlay (hunk-added-overlay hunk)))
    (when (hunk-marker-overlay hunk) (delete-overlay (hunk-marker-overlay hunk)))
    (delete-point (hunk-at hunk))
    (alexandria:removef (buffer-hunks buffer) hunk)))

(defun forget-hunks (buffer)
  (dolist (hunk (copy-list (buffer-hunks buffer))) (forget-hunk hunk)))

(defun apply-hunks (buffer old new old-known-p)
  "BUFFER's text must already be exactly NEW: this never changes a character
of it. Diff NEW against OLD and mark the differences as hunks. Return them."
  (forget-hunks buffer)
  (let ((entries (append (diff-entries old new) (list (cons :same nil))))
        (hunks '()) (removed '()) (added-count 0))
    (with-point ((point (buffer-start-point buffer)))
      (flet ((flush ()
               (when (or removed (plusp added-count))
                 (let ((at (copy-point point :right-inserting))
                       (added-overlay nil) (added-text "") (at-buffer-end-p nil)
                       (marker-overlay nil) (marker-before nil) (marker-after nil))
                   (if (plusp added-count)
                       (with-point ((end point))
                         (advance-lines end added-count)
                         (setf added-text (points-to-string point end))
                         (setf at-buffer-end-p (end-buffer-p end))
                         (setf added-overlay (make-overlay point end 'hunk-added-attribute
                                                           :end-point-kind :right-inserting)))
                       (progn
                         (setf marker-overlay (make-line-overlay point 'hunk-removed-attribute))
                         (setf marker-after (line-string point))
                         (with-point ((before point))
                           (setf marker-before (and (line-offset before -1) (line-string before))))))
                   (push (make-hunk :buffer buffer :at at
                                    :removed-lines (nreverse removed)
                                    :old-known-p old-known-p
                                    :added-overlay added-overlay
                                    :added-text added-text
                                    :at-buffer-end-p at-buffer-end-p
                                    :marker-overlay marker-overlay
                                    :marker-before marker-before
                                    :marker-after marker-after)
                         hunks)
                   (when (plusp added-count) (advance-lines point added-count)))
                 (setf removed '() added-count 0))))
        (dolist (entry entries)
          (destructuring-bind (kind . line) entry
            (case kind
              (:removed (push line removed))
              (:added (incf added-count))
              (:same (flush) (when line (line-offset point 1))))))))
    (setf (buffer-hunks buffer) (nreverse hunks))
    (if (buffer-hunks buffer)
        (watch-for-drift buffer)
        (remove-hook (variable-value 'after-change-functions :buffer buffer)
                     'on-buffer-change-for-review))))

;;; Dropping a hunk the moment it stops making sense, for any reason at all

(defun hunk-drifted-p (hunk)
  "True once the buffer no longer matches what HUNK was built from: the
user's typing, an undo, a revert, another program or a second edit, all
look the same from here, and all mean putting the hunk's old text next to
this spot would no longer be showing the right thing."
  (if (hunk-added-overlay hunk)
      (let* ((overlay (hunk-added-overlay hunk))
             ;; A non-growable overlay does not absorb typing exactly at its
             ;; own end; once something is typed there, that end point is no
             ;; longer the buffer's end, so END-BUFFER-P could not be asked
             ;; now — AT-BUFFER-END-P remembers whether it was true when the
             ;; hunk was made, and if so, every character typed since,
             ;; however far, is still compared.
             (end (if (hunk-at-buffer-end-p hunk)
                     (buffer-end-point (hunk-buffer hunk))
                     (overlay-end overlay))))
        (not (equal (hunk-added-text hunk) (points-to-string (overlay-start overlay) end))))
      (let ((point (hunk-at hunk)))
        (or (not (start-line-p point))
            (not (equal (hunk-marker-after hunk) (line-string point)))
            (not (equal (hunk-marker-before hunk)
                       (with-point ((before point))
                         (and (line-offset before -1) (line-string before)))))))))

(defun prune-hunks (buffer)
  "Drop every hunk in BUFFER that has drifted. Silent: this runs after every
change to the buffer, including the agent's own bulk rewrites, which can
drift many hunks at once — a message here would mean dozens of them for a
single edit, truer to an internal detail than to anything the user did."
  (dolist (hunk (copy-list (buffer-hunks buffer)))
    (when (hunk-drifted-p hunk)
      (forget-hunk hunk)))
  (maybe-disable-review buffer))

(defun on-buffer-change-for-review (start end old-len)
  (declare (ignore end old-len))
  (prune-hunks (point-buffer start)))

(defun watch-for-drift (buffer)
  "Check BUFFER's hunks after every change to it, not only when a review
command happens to run: undo, redo, a revert and another program's write
all go through the same ordinary edit machinery, so this sees them too. A
named function, so it can be removed once no hunk is left to watch for."
  (add-hook (variable-value 'after-change-functions :buffer buffer)
            'on-buffer-change-for-review))

;;; Reconstructing what a buffer's file would be if its hunks were all put
;;; back: not to write it (nothing here ever does), only to compute OLD for
;;; the next diff, so a second edit is shown against the true original.

(defun effective-old (buffer)
  (prune-hunks buffer)
  (let ((hunks (sort (copy-list (buffer-hunks buffer)) #'point< :key #'hunk-at)))
    (with-output-to-string (out)
      (with-point ((from (buffer-start-point buffer)))
        (dolist (hunk hunks)
          (let ((start (if (hunk-added-overlay hunk) (overlay-start (hunk-added-overlay hunk))
                          (hunk-at hunk)))
                (end (if (hunk-added-overlay hunk) (overlay-end (hunk-added-overlay hunk))
                       (hunk-at hunk))))
            (write-string (points-to-string from start) out)
            (write-string (join-lines (hunk-removed-lines hunk)) out)
            (when (and (hunk-removed-lines hunk) (not (end-buffer-p end)))
              (write-char #\Newline out))
            (move-point from end)))
        (write-string (points-to-string from (buffer-end-point buffer)) out)))))

;;; Showing an edit, from either kind of agent

(defun show-edit (buffer old new old-known-p)
  "Mark OLD changed into NEW as hunks in BUFFER, which must already hold
exactly NEW: this never writes to it. OLD-KNOWN-P is the caller's word to
take as it is: it already accounts for any hunk that was pending before
this call, which must be asked about before WRITE-TEXT or a direct edit's
verification runs, not here (both change what BUFFER-HUNKS holds first)."
  (apply-hunks buffer old new old-known-p)
  (setf (buffer-hunks-known-p buffer) old-known-p)
  (with-current-buffer buffer
    (if (buffer-hunks buffer)
        (enable-minor-mode 'acp-review-mode)
        (disable-minor-mode 'acp-review-mode))))

(defun write-text-reviewed (path text)
  "Like WRITE-TEXT, and also show the change as hunks. The write is
WRITE-TEXT's own, unchanged; review.lisp does
not write here either — opening a buffer afterwards, if none was open, only
reads what WRITE-TEXT already wrote.
OLD and whether it is known are both read before WRITE-TEXT runs: writing
replaces the buffer's whole text, which runs the drift watch and can empty
BUFFER-HUNKS before a later check would see it, wrongly turning an edit
that followed an unverified one into one that looks fully known."
  (let* ((buffer (buffer-of-file path))
         (pending-p (and buffer (buffer-hunks buffer)))
         (old-known-p t) (old ""))
    (if pending-p
        (setf old (effective-old buffer) old-known-p (buffer-hunks-known-p buffer))
        (handler-case (setf old (read-text path))
          (file-does-not-exist () (setf old ""))
          (error () (setf old "") (setf old-known-p nil))))
    (write-text path text)
    (when *review-edits*
      (handler-case
          (let ((buffer (or (buffer-of-file path) (ignore-errors (find-file-buffer path)))))
            (when buffer
              (let ((new (buffer-text buffer)))
                (show-edit buffer old new old-known-p)
                (remember-seen path (cons nil (cons old new))))))
        (error (condition)
          (message "Could not show the change to ~A: ~A" path condition))))))

;;; Straight-to-disk edits: read, never written, and only shown once verified

(defun reconcile-partial-diff (disk parts)
  "PARTS is a list of (OLD . NEW), one per diff an agent reported for the
same path in one tool call (some adapters send the changed lines with a
little context, not the whole file, and more than one when an edit touches
several places). DISK is the file's real, current content. Each NEW must be
the whole of DISK (only when PARTS has just the one), or appear in it
exactly once, with no two parts overlapping: replace every one with its OLD
to get the whole previous text. Otherwise NIL: showing only some of the
parts would be showing the wrong thing, so show nothing instead."
  (if (and (null (rest parts)) (equal (cdar parts) disk))
      (cons (caar parts) disk)
      (let ((spans '()))
        (dolist (part parts)
          (destructuring-bind (old . new) part
            (let ((start (search new disk)))
              (unless (and start (not (search new disk :start2 (1+ start))))
                (return-from reconcile-partial-diff nil))
              (push (list start (+ start (length new)) old) spans))))
        (setf spans (sort spans #'< :key #'first))
        (loop :for (this next) :on spans
              :when (and next (> (second this) (first next)))
                :do (return-from reconcile-partial-diff nil))
        (cons (with-output-to-string (out)
                (let ((pos 0))
                  (dolist (span spans)
                    (destructuring-bind (start end old) span
                      (write-string disk out :start pos :end start)
                      (write-string old out)
                      (setf pos end)))
                  (write-string disk out :start pos)))
              disk))))

(defun review-direct-edit (session raw-path real-path parts tool-call-id)
  "PARTS, one or more (OLD . NEW) a tool call reported for REAL-PATH
(RAW-PATH is what the agent itself wrote, before resolving any link: the
one to check against FILES.LISP's own protected names and project bounds,
exactly as CALL-WITH-FILE-ACCESS does, or a link could hide from them).
Never written, saved or reverted: an already-open buffer is read exactly
as it stands, and a closed one is only opened fresh (never reloaded once
open), so a character is never guessed at or re-encoded by hand. When an
open buffer's own text does not already match what the parts describe,
nothing in it is touched at all: the chat says only that it changed."
  (let ((existing-buffer (buffer-of-file real-path)))
    (cond
      ((or (protected-p raw-path (session-directory session))
          (not (inside-p real-path (session-directory session))))
       (message "~A is outside the project, or protected: not shown here." raw-path))
      ((and existing-buffer (buffer-modified-p existing-buffer))
       (message "~A changed on disk, but has text you have not saved: left alone."
               (buffer-name existing-buffer)))
      (t
       (let* ((opened-p (not existing-buffer))
              (buffer (or existing-buffer (ignore-errors (find-file-buffer real-path)))))
         (when (and buffer (buffer-filename buffer))
           (let* ((crlf-p (eq :crlf (ignore-errors (encoding-end-of-line (buffer-encoding buffer)))))
                  (parts (if crlf-p
                            (mapcar (lambda (part)
                                      (cons (remove-returns (car part)) (remove-returns (cdr part))))
                                    parts)
                            parts))
                  (whole (reconcile-partial-diff (buffer-text buffer) parts))
                  (key (cons tool-call-id whole)))
             (cond
               ((null whole)
                ;; A buffer opened only to try this is not left behind: the
                ;; user never asked to see this file.
                (when opened-p (ignore-errors (delete-buffer buffer)))
                (if existing-buffer
                    (message "~A changed on disk; the buffer was left as it is."
                            (buffer-name existing-buffer))
                    (message "The edit to ~A could not be shown in the file." raw-path)))
               ((already-seen-p real-path key))
               (t
                (remember-seen real-path key)
;; The old text here is built from what the agent says it replaced: the
                ;; editor never held it, so it is never shown as known.
                (show-edit buffer (car whole) (cdr whole) nil))))))))))

(defun already-seen-p (path key)
  "True when KEY, a (TOOL-CALL-ID . (OLD . NEW)), was already shown for
PATH: an agent can report a completed tool call more than once, and a hunk
already decided must not come back because of it. Keyed on the call's own
id, not only the text, so the same change happening a second time, in a
different call, is not mistaken for a repeat of the first. A change shown
once through the editor (TOOL-CALL-ID NIL there) also counts as seen for a
tool call that later reports the very same text, since WRITE-TEXT-REVIEWED
already showed it correctly known."
  (let ((seen (buffer-value-by-path path 'seen-diffs)))
    (or (member key seen :test #'equal)
        (and (car key) (member (cons nil (cdr key)) seen :test #'equal)))))

(defun remember-seen (path key)
  (push key (buffer-value-by-path path 'seen-diffs))
  (let ((seen (buffer-value-by-path path 'seen-diffs)))
    (when (> (length seen) 50)
      (setf (buffer-value-by-path path 'seen-diffs) (subseq seen 0 50)))))

(defun buffer-value-by-path (path key)
  (let ((buffer (buffer-of-file path)))
    (and buffer (buffer-value buffer key))))

(defun (setf buffer-value-by-path) (value path key)
  (let ((buffer (or (buffer-of-file path) (ignore-errors (find-file-buffer path)))))
    (when buffer (setf (buffer-value buffer key) value))))

(defun review-tool-update (session tool)
  "Called with every tool call update: shows a completed edit's diff content
as hunks, for the agents that write straight to disk instead of through the
editor. All the diffs of one tool call that name the same file are joined
before anything is shown, so an edit in several places is never shown as
only its first part. Does nothing while a session's old messages are still
arriving: the agent may report edits that were already decided long ago.
TOOL is returned unchanged."
  (when (and *review-edits*
            (not (session-loading-p session))
            (equal "completed" (tool-ref tool "status")))
    (let ((by-path (make-hash-table :test 'equal))
          (tool-call-id (tool-ref tool "toolCallId")))
      (dolist (content (ref-list (tool-fields tool) "content"))
        (when (equal "diff" (ref content "type"))
          (let* ((raw-path (text-of (ref content "path")))
                 (real-path (real-path raw-path)))
            (when real-path
              (push (cons raw-path (cons (text-of (ref content "oldText"))
                                        (text-of (ref content "newText"))))
                    (gethash real-path by-path))))))
      (maphash (lambda (real-path entries)
                (review-direct-edit session (caar entries) real-path
                                    (mapcar #'cdr (nreverse entries)) tool-call-id))
               by-path)))
  tool)

(defun pending-hunk-count ()
  (loop :for buffer :in (buffer-list) :sum (length (buffer-hunks buffer))))

;;; Finding a hunk and moving between them

(defun sorted-hunks (buffer)
  (sort (copy-list (buffer-hunks buffer)) #'point< :key #'hunk-at))

(defun hunk-here (buffer point)
  "The hunk on POINT's line, or NIL: only that one, never the next or the
last, whatever POINT's column."
  (let ((line (line-number-at-point point)))
    (find-if (lambda (h)
               (let ((start-line (line-number-at-point (hunk-at h))))
                 (if (hunk-added-overlay h)
                     (let* ((end (overlay-end (hunk-added-overlay h)))
                            (end-line (line-number-at-point end)))
                       ;; The overlay ends at the START of the line after the
                       ;; hunk, usually: subtract one to get its last real
                       ;; line. But when the hunk is the last thing in the
                       ;; file and NEW has no final newline, the overlay ends
                       ;; ON that same line instead — do not subtract then.
                       (<= start-line line
                          (if (and (start-line-p end) (< start-line end-line))
                              (1- end-line)
                              end-line)))
                     (= start-line line))))
             (sorted-hunks buffer))))

(defun maybe-disable-review (buffer)
  (unless (buffer-hunks buffer)
    (remove-hook (variable-value 'after-change-functions :buffer buffer)
                 'on-buffer-change-for-review)
    (with-current-buffer buffer (disable-minor-mode 'acp-review-mode))))

;;; The minor mode and its keys

(define-minor-mode acp-review-mode
    (:name "ACP-Review"
     :keymap *acp-review-mode-keymap*))

(define-key *acp-review-mode-keymap* "C-c C-h n" 'acp-review-next-hunk)
(define-key *acp-review-mode-keymap* "C-c C-h p" 'acp-review-previous-hunk)
(define-key *acp-review-mode-keymap* "C-c C-h y" 'acp-review-accept)
(define-key *acp-review-mode-keymap* "C-c C-h Y" 'acp-review-accept-all)
(define-key *acp-review-mode-keymap* "C-c C-h o" 'acp-review-show-old)

(define-command acp-review-next-hunk () ()
  "Move to the next change waiting for a look, wrapping around."
  (let ((buffer (current-buffer)))
    (prune-hunks buffer)
    (let ((hunks (sorted-hunks buffer)))
      (when (null hunks) (editor-error "No pending changes in this buffer"))
      (move-point (current-point)
                 (hunk-at (or (find-if (lambda (h) (point< (current-point) (hunk-at h))) hunks)
                              (first hunks)))))))

(define-command acp-review-previous-hunk () ()
  "Move to the previous change waiting for a look, wrapping around."
  (let ((buffer (current-buffer)))
    (prune-hunks buffer)
    (let ((hunks (sorted-hunks buffer)))
      (when (null hunks) (editor-error "No pending changes in this buffer"))
      (move-point (current-point)
                 (hunk-at (or (find-if (lambda (h) (point< (hunk-at h) (current-point)))
                                       (reverse hunks))
                              (car (last hunks))))))))

(define-command acp-review-accept () ()
  "Forget the change at point: its new text is already there."
  (let ((buffer (current-buffer)))
    (prune-hunks buffer)
    (let ((hunk (hunk-here buffer (current-point))))
      (unless hunk (editor-error "No pending change at point"))
      (forget-hunk hunk)
      (maybe-disable-review buffer))))

(define-command acp-review-accept-all () ()
  "Forget every change waiting in this buffer: their new text is already
there. To take one back instead, undo it, the way you would your own typing."
  (let ((buffer (current-buffer)))
    (prune-hunks buffer)
    (let ((hunks (copy-list (buffer-hunks buffer))))
      (when (null hunks) (editor-error "No pending changes in this buffer"))
      (dolist (hunk hunks) (forget-hunk hunk))
      (maybe-disable-review buffer)
      (message "Forgot ~D change~:P." (length hunks)))))

(define-command acp-review-show-old () ()
  "Show the old text of the change at point, in its own window."
  (let* ((buffer (current-buffer))
         (hunk (hunk-here buffer (current-point))))
    (unless hunk (editor-error "No pending change at point"))
    (with-pop-up-typeout-window (stream (make-buffer "*ACP old text*") :erase t)
      ;; Old-known-p is checked first: an agent's claim of no old text at
      ;; all (a null oldText) must still say plainly that it is only a
      ;; claim, not be shown as the stronger, verified "this text is new".
      (write-string (cond ((not (hunk-old-known-p hunk))
                          "(Old text not known: the editor did not see it itself.)")
                         ((null (hunk-removed-lines hunk)) "(Nothing: this text is new.)")
                         (t (join-lines (hunk-removed-lines hunk))))
                   stream))))

;;; The list of files waiting

(defun buffers-with-hunks ()
  (remove-if-not #'buffer-hunks (buffer-list)))

(defun goto-first-hunk (buffer)
  (unless (member buffer (buffer-list))
    (editor-error "That file's buffer was closed"))
  (switch-to-window (pop-to-buffer buffer))
  (let ((hunk (first (buffer-hunks buffer))))
    (when hunk (move-point (buffer-point buffer) (hunk-at hunk)))))

(define-command acp-review () ()
  "List the files with changes waiting for a look. Return goes to the
first one."
  (let ((buffers (buffers-with-hunks)))
    (when (null buffers)
      (editor-error "No changes are waiting for a look"))
    (let ((list-buffer (make-buffer "*ACP review*" :enable-undo-p nil)))
      (erase-buffer list-buffer)
      (dolist (buffer buffers)
        (let ((buffer buffer))
          (lem/button:insert-button (buffer-end-point list-buffer)
                                    (format nil "~A (~D change~:P waiting)"
                                            (buffer-name buffer) (length (buffer-hunks buffer)))
                                    (lambda () (goto-first-hunk buffer))))
        (insert-character (buffer-end-point list-buffer) #\Newline))
      (buffer-start (buffer-point list-buffer))
      (switch-to-window (pop-to-buffer list-buffer)))))
