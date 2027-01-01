;;;; Moving through the conversation: jumping between items, folding them,
;;;; opening a file that an answer points to, and copying one.
;;;;
;;;; An item is a message of the user, an answer, a thought, a tool call, a
;;;; permission question or a plan. Each one is found from a mark kept when it
;;;; was drawn (the START and END of its text), never by reading the text of the
;;;; buffer for a pattern: an answer that happens to start a line with "> " is
;;;; not a user message. Tool calls, questions and plans already keep an AREA
;;;; (chat.lisp); this file keeps the same kind of mark for a user message, an
;;;; answer and a thought, which chat.lisp only streams in, one chunk at a time.
;;;;
;;;; Folding never deletes what the agent sent: a tool call already keeps its
;;;; whole input in its fields, redrawn from there every time (chat.lisp). An
;;;; answer, a thought or a user message has no such structured source, so the
;;;; first time one of them is folded, its exact text AND every property that
;;;; makes it work (colour, and a link's own button) is read once from the
;;;; buffer and kept, as a list of PIECEs; folding and unfolding only ever
;;;; replay that copy. Lem 2.3.0 has no way to draw text that is in the buffer
;;;; but not on the screen (checked: overlays only colour text, and the one
;;;; existing "fold" in this codebase, a finished tool call, works by never
;;;; drawing the hidden lines in the first place), so a folded item's hidden
;;;; lines are, like a folded tool call's, not actually in the buffer; what IS
;;;; guaranteed is that nothing is ever lost: unfolding always puts back the
;;;; exact characters, colours and buttons that were there, a copy of the item
;;;; (C-c C-w) always returns its whole text, folded or not, and copying a
;;;; region (M-w) that touches a folded item gives its whole text too, spliced
;;;; in in place of the one-line summary.

(in-package :lem-acp)

;;; Items: a mark for each one, in the order they were drawn

(defstruct ritem
  "One item of the conversation: KIND is :USER, :ANSWER, :THOUGHT, :TOOL,
:QUESTION, :PLAN or :TOOL-GROUP (several finished tool calls folded as one).
START and END are the marks; END is NIL while a streamed item (user, answer,
thought) is still arriving. RUNS, filled in the first time the item folds or is
copied, is its text as a list of PIECEs, enough to draw it again exactly."
  kind turn start end tool question tools runs (folded nil))

(defun session-items (session)
  (let ((buffer (session-buffer session)))
    (or (buffer-value buffer 'items)
        (setf (buffer-value buffer 'items) (make-array 32 :adjustable t :fill-pointer 0)))))

(defun item-end* (session item)
  "The current end of ITEM: its own, or SESSION's output point while it is
still the one being streamed into."
  (or (ritem-end item) (session-output-point session)))

(defun add-item (session kind start end &key tool question)
  "Add an item that is already whole: a tool call, a question or a plan,
whose AREA is its mark, or a user message that was sent whole."
  (let ((item (make-ritem :kind kind :turn (session-turn session) :start start :end end
                          :tool tool :question question)))
    (vector-push-extend item (session-items session))
    item))

(defun stream-item-kind (key)
  "The kind of item that a stream KEY of ADD-STREAM draws, or NIL for one that
is not an item of its own (notes are not)."
  (case (first key)
    (:message :answer)
    (:thought :thought)
    (:user :user)))

(defun open-stream-item (session point key)
  (let ((kind (stream-item-kind key)))
    (when kind
      (setf (buffer-value (session-buffer session) 'open-item)
            (add-item session kind (copy-point point :right-inserting) nil)))))

(defun close-open-item (session)
  "Freeze the end of whatever item ADD-STREAM last opened, if any: called
every time the buffer may be about to move on to something else. The end is
pulled back before any trailing blank line: an item's own end must never
land exactly where the next item's own text will start, or folding one
later redraws into the very spot the other one just vacated. An item with
nothing left after trimming (an empty chunk) is removed outright — it is
always the last one, since nothing else is added while one is still open."
  (let* ((buffer (session-buffer session))
         (item (buffer-value buffer 'open-item)))
    (when item
      (setf (buffer-value buffer 'open-item) nil)
      (let* ((raw-end (session-output-point session))
             (text (points-to-string (ritem-start item) raw-end))
             (trimmed (string-right-trim '(#\Space #\Tab #\Newline #\Return) text)))
        (if (zerop (length trimmed))
            (decf (fill-pointer (session-items session)))
            (let ((end (copy-point raw-end :right-inserting)))
              (character-offset end (- (length trimmed) (length text)))
              (setf (ritem-end item) end)))))))

;;; The exact text of an item, read once, lazily, from the buffer: one PIECE
;;; per change of colour or of which button (if any) owns the text, so a link
;;; folded and unfolded is still a link, not plain dimmed text.

(defstruct piece text attribute button)

(defun next-any-property-change (point properties limit)
  "Advance POINT to the next position, before LIMIT, where any of PROPERTIES
changes from its value at POINT's own start. Returns POINT, or NIL (POINT
left where it was) if none of them changes before LIMIT."
  (let (found)
    (dolist (prop properties)
      (with-point ((probe point :temporary))
        (when (next-single-property-change probe prop limit)
          (when (or (null found) (point< probe found))
            (setf found (copy-point probe :temporary))))))
    (when found (move-point point found))))

(defun capture-runs (start end)
  "The text between START and END as a list of PIECEs."
  (with-point ((p start) (run-start start))
    (loop :while (point< p end)
          :collect (progn
                     (move-point run-start p)
                     (let ((attribute (text-property-at p :attribute))
                           (button (text-property-at p 'lem/button:button)))
                       (unless (next-any-property-change p '(:attribute lem/button:button) end)
                         (move-point p end))
                       (make-piece :text (points-to-string run-start p)
                                   :attribute attribute :button button))))))

(defun ensure-runs (item)
  (or (ritem-runs item)
      (setf (ritem-runs item) (capture-runs (ritem-start item) (ritem-end item)))))

(defun runs-text (pieces) (format nil "~{~A~}" (mapcar #'piece-text pieces)))

(defun replay-piece (point piece)
  "Put PIECE back at POINT: a plain run with its colour, or, for one that was
a button, a fresh button with the same callback and the same plist (which
carries its own :attribute, the button's uniform one, not necessarily this
particular piece's own — a link's brackets and address are dimmed inside a
button whose own attribute is the link's text colour, so PIECE-ATTRIBUTE is
put back over the button's text once it is inserted). BUTTON-CALLBACK and
BUTTON-PLIST are not exported by LEM/BUTTON, which has no public way to read
a button apart; this is the same kind of internal access the rest of
lem-acp already relies on."
  (if (piece-button piece)
      (with-point ((start point :right-inserting))
        (apply #'lem/button:insert-button point (piece-text piece)
               (lem/button::button-callback (piece-button piece))
               (lem/button::button-plist (piece-button piece)))
        (put-text-property start point :attribute (piece-attribute piece)))
      (put point (piece-text piece) (piece-attribute piece))))

(defun tool-full-text (tool)
  (format nil "[~A] ~A~{~%    ~A~}"
          (tool-status-text tool)
          (one-line (or (tool-ref tool "title") (tool-ref tool "kind") "tool"))
          (mapcar #'car (tool-lines tool))))

(defun question-options-text (question)
  (if (question-answer question)
      (format nil "-> ~A" (question-answer question))
      (format nil "~{~A~^   ~}"
              (loop :for option :in (question-options question)
                    :for n :from 1
                    :collect (format nil "[~D] ~A" n (option-label option))))))

(defun question-full-text (question)
  (format nil "? ~A~{~%    ~A~}~%    ~A"
          (one-line (funcall (question-title question)))
          (mapcar #'car (funcall (question-lines question)))
          (question-options-text question)))

(defun item-text (session item)
  "The whole text of ITEM, whether it is folded or not, or still arriving."
  (case (ritem-kind item)
    (:tool (tool-full-text (ritem-tool item)))
    (:question (question-full-text (ritem-question item)))
    (:tool-group (format nil "~{~A~^~%~%~}" (mapcar #'tool-full-text (ritem-tools item))))
    (:plan (points-to-string (ritem-start item) (item-end* session item)))
    (t (if (ritem-end item)
           (runs-text (ensure-runs item))
           (points-to-string (ritem-start item) (session-output-point session))))))

;;; Finding items and moving between them

(defun item-at-point (session point)
  "The item whose span contains POINT: POINT may equal an item's own END, so
that the cursor left exactly there (as folding leaves it) still finds it."
  (find-if (lambda (item) (and (point<= (ritem-start item) point)
                               (point<= point (item-end* session item))))
           (session-items session)))

(defun next-item (session point &optional kind)
  (find-if (lambda (item) (and (or (null kind) (eq kind (ritem-kind item)))
                               (point< point (ritem-start item))))
           (session-items session)))

(defun previous-item (session point &optional kind)
  "The item before the one POINT is in, not the one before POINT itself: a
tool call that is being updated redraws its own area, which can carry POINT
along to its own end: searching from there, rather than from that item's
own start, would find that same call again instead of the one before it."
  (let* ((here (item-at-point session point))
         (before (if here (ritem-start here) point)))
    (find-if (lambda (item) (and (or (null kind) (eq kind (ritem-kind item)))
                                 (point< (ritem-start item) before)))
             (session-items session) :from-end t)))

(defun waiting-p (item)
  (and (eq (ritem-kind item) :question) (null (question-answer (ritem-question item)))))

(defun turn-at (session point)
  "The turn of the item at POINT, or the conversation's own latest turn when
POINT is past every item (typically, in the input area)."
  (let ((item (item-at-point session point)))
    (if item (ritem-turn item) (session-turn session))))

(defun goto-item (item)
  "Put ITEM's first line near the top of the window. Unfolds nothing."
  (move-point (current-point) (ritem-start item))
  (ignore-errors (window-see (current-window)) (window-recenter (current-window) :line 0)))

(defmacro define-jump (name kind-form text)
  `(define-command ,name () ()
     ,text
     (let* ((session (current-session))
            (item (next-item session (current-point) ,kind-form)))
       (if item (goto-item item) (editor-error "No later item of this kind")))))

(defmacro define-back-jump (name kind-form text)
  `(define-command ,name () ()
     ,text
     (let* ((session (current-session))
            (item (previous-item session (current-point) ,kind-form)))
       (if item (goto-item item) (editor-error "No earlier item of this kind")))))

(define-jump acp-next-item nil "Go to the next item of the conversation.")
(define-back-jump acp-previous-item nil "Go to the previous item of the conversation.")
(define-jump acp-next-user-message :user "Go to the next message you sent.")
(define-back-jump acp-previous-user-message :user "Go to the previous message you sent.")

(define-command acp-next-waiting-question () ()
  "Go to the next question of this conversation that still waits for an answer."
  (let* ((session (current-session))
         (item (find-if (lambda (item) (and (waiting-p item)
                                            (point< (current-point) (ritem-start item))))
                        (session-items session))))
    (if item (goto-item item) (editor-error "No later question waits"))))

(define-command acp-previous-waiting-question () ()
  "Go to the previous question of this conversation that still waits for an answer."
  (let* ((session (current-session))
         (item (find-if (lambda (item) (and (waiting-p item)
                                            (point< (ritem-start item) (current-point))))
                        (session-items session) :from-end t)))
    (if item (goto-item item) (editor-error "No earlier question waits"))))

(define-command acp-first-item () ()
  "Go to the first item of the conversation."
  (let ((items (session-items (current-session))))
    (if (plusp (length items)) (goto-item (aref items 0)) (editor-error "There is nothing yet"))))

(define-command acp-last-item () ()
  "Go to the last item of the conversation."
  (let ((items (session-items (current-session))))
    (if (plusp (length items)) (goto-item (aref items (1- (length items))))
        (editor-error "There is nothing yet"))))

;;; Folding a message, a thought or a user message: hidden lines are not drawn,
;;; the same way a finished tool call already folds; unfolding puts back the
;;; exact pieces, from RITEM-RUNS, read from the buffer once.

(defun stream-summary (pieces)
  (let* ((lines (lines (runs-text pieces)))
         (first (or (first lines) "")))
    (format nil "~A~@[  (~D more line~:P)~]" (one-line first) (and (rest lines) (length (rest lines))))))

(defun fold-stream-item (session item)
  (let ((pieces (ensure-runs item)) (start (ritem-start item)) (end (ritem-end item)))
    (as-agent ((session-buffer session))
      (delete-between-points start end)
      (with-point ((point start :left-inserting))
        (put point (stream-summary pieces) 'dim-attribute)
        (move-point end point))))
  (setf (ritem-folded item) t))

(defun unfold-stream-item (session item)
  (let ((start (ritem-start item)) (end (ritem-end item)))
    (as-agent ((session-buffer session))
      (delete-between-points start end)
      (with-point ((point start :left-inserting))
        (dolist (piece (ritem-runs item)) (replay-piece point piece))
        (move-point end point))))
  (setf (ritem-folded item) nil))

(defun foldable-p (item)
  "True when ITEM can fold or unfold at all: not still arriving, and not a
permission question, which never folds, waiting or answered, and not a plan."
  (and (ritem-end item) (not (eq (ritem-kind item) :question)) (not (eq (ritem-kind item) :plan))))

(defun one-line-p (session item)
  (null (rest (lines (item-text session item)))))

(define-command acp-toggle-item-fold () ()
  "Fold the item under the cursor to one line, or unfold it. A tool call folds
the way a finished one already does; a permission question and a plan never fold."
  (let* ((session (current-session))
         (item (or (item-at-point session (current-point))
                   (editor-error "There is no item here"))))
    (cond
      ((eq (ritem-kind item) :tool-group)
       (move-point (current-point) (ritem-start (unfold-tool-run session item))))
      ((eq (ritem-kind item) :tool)
       (unless (finished-p (ritem-tool item)) (editor-error "This tool call is still running"))
       (setf (tool-open-p (ritem-tool item)) (not (tool-open-p (ritem-tool item))))
       (redraw-area (tool-area (ritem-tool item)))
       (move-point (current-point) (ritem-start item)))
      ((not (foldable-p item)) (editor-error "This does not fold"))
      ((ritem-folded item)
       (unfold-stream-item session item)
       (move-point (current-point) (ritem-start item)))
      ((one-line-p session item) (editor-error "It is already one line"))
      (t
       (fold-stream-item session item)
       (move-point (current-point) (ritem-start item))))))

(define-command acp-fold-thoughts () ()
  "Fold every thought of this conversation to one line."
  (let ((session (current-session)) (count 0))
    (loop :for item :across (session-items session)
          :when (and (eq (ritem-kind item) :thought) (foldable-p item) (not (ritem-folded item))
                     (not (one-line-p session item)))
          :do (fold-stream-item session item) (incf count))
    (if (plusp count) (message "Folded ~D thought~:P" count) (editor-error "No thought folds here"))))

(define-command acp-unfold-everything () ()
  "Unfold every tool call, answer, thought and user message of this conversation."
  (let ((session (current-session)))
    ;; A snapshot: unfolding a group of tool calls changes SESSION-ITEMS itself.
    (loop :for item :in (coerce (session-items session) 'list)
          :do (case (ritem-kind item)
                (:tool-group
                 ;; Open before unfolding, so the calls it wraps show their
                 ;; own output at once: "everything" means that too, not
                 ;; only their titles, with a second C-c C-u needed for it.
                 (dolist (tool (ritem-tools item)) (setf (tool-open-p tool) t))
                 (unfold-tool-run session item))
                (:tool (unless (tool-open-p (ritem-tool item))
                         (setf (tool-open-p (ritem-tool item)) t)
                         (redraw-area (tool-area (ritem-tool item)))))
                (t (when (ritem-folded item) (unfold-stream-item session item)))))))

;;; Folding every tool call of a turn into one line each

(defun foldable-tool-item-p (item)
  (and (eq (ritem-kind item) :tool) (finished-p (ritem-tool item))
       (not (equal (tool-ref (ritem-tool item) "status") "failed"))))

(defun blank-gap-p (end start)
  "True when only blank characters (spaces and bare newlines, the ordinary
spacing ADD-AREA puts between two areas) separate END and START: false when
an editor's own note, or anything else, sits between them."
  (every (lambda (char) (or (char= char #\Newline) (blank-p char))) (points-to-string end start)))

(defun tool-runs-of-turn (session turn)
  "Every maximal run of consecutive, finished, un-failed tool-call items of
TURN, split wherever anything but a blank line sits between two of them, or
a question or anything else of another kind is between them."
  (let ((runs '()) (current '()) (previous-end nil))
    (loop :for item :across (session-items session)
          :do (if (and (= (ritem-turn item) turn) (foldable-tool-item-p item))
                  (progn
                    (when (and current (not (blank-gap-p previous-end (ritem-start item))))
                      (push (nreverse current) runs)
                      (setf current '()))
                    (push item current)
                    (setf previous-end (item-end* session item)))
                  (when current
                    (push (nreverse current) runs)
                    (setf current '() previous-end nil))))
    (when current (push (nreverse current) runs))
    (nreverse runs)))

(defun replace-items (session from to replacement)
  "In SESSION's items, replace the ones at indexes FROM (inclusive) to TO
(exclusive) with the list REPLACEMENT."
  (let* ((items (session-items session))
         (before (loop :for i :below from :collect (aref items i)))
         (after (loop :for i :from to :below (length items) :collect (aref items i))))
    (setf (fill-pointer items) 0)
    (dolist (item (append before replacement after)) (vector-push-extend item items))))

(defun move-area-points (area start end)
  "Point AREA at a fresh START and END. The old ones are left as they are
(degenerate, after the text around them was deleted): nothing needs them any
more, and deleting a point that another mark still depends on is not safe."
  (setf (area-start area) start (area-end area) end))

(defun fold-tool-run (session run)
  (let* ((items (session-items session))
         (from (position (first run) items))
         (to (1+ (position (car (last run)) items)))
         (old-start (ritem-start (first run)))
         (old-end (ritem-end (car (last run))))
         (count (length run))
         group)
    ;; Hidden, so neither a late update nor C-c C-e can draw a grouped call
    ;; into the group's own one line: DRAW-TOOL (chat.lisp) skips it outright.
    (dolist (item run) (setf (tool-hidden (ritem-tool item)) t))
    (as-agent ((session-buffer session))
      (delete-between-points old-start old-end)
      ;; GROUP's own marks are fresh points, never the ones RUN's tool calls
      ;; already use: those stay exactly where DELETE-BETWEEN-POINTS left them,
      ;; and UNFOLD-TOOL-RUN only ever reads GROUP's own marks, never theirs.
      (with-point ((point old-start :left-inserting))
        (let ((start (copy-point point :right-inserting)))
          (put-button point (format nil "[~D tool call~:P]" count) 'dim-attribute
                      (lambda () (unfold-tool-run session group)))
          (setf group (make-ritem :kind :tool-group :turn (ritem-turn (first run))
                                  :start start :end (copy-point point :right-inserting)
                                  :tools (mapcar #'ritem-tool run))))))
    (replace-items session from to (list group))))

(defun unfold-tool-run (session group)
  "Unfold GROUP back into its separate tool calls, each redrawn from its own
kept fields (so a late update that arrived while it was hidden is not lost).
Returns the first of them, to put the cursor back on."
  (let ((start (ritem-start group)) (end (ritem-end group)) (tools (ritem-tools group))
        (turn (ritem-turn group))
        new-items)
    (as-agent ((session-buffer session))
      (delete-between-points start end)
      (with-point ((point start :left-inserting))
        (setf new-items
              (loop :for (tool . more) :on tools
                    :collect (progn
                               (setf (tool-hidden tool) nil)
                               (let ((item-start (copy-point point :right-inserting)))
                                 (funcall (area-draw (tool-area tool)) point)
                                 (let ((item-end (copy-point point :right-inserting)))
                                   (move-area-points (tool-area tool) item-start item-end)
                                   (when more (fresh-line-at point))
                                   (make-ritem :kind :tool :turn turn
                                               :start item-start :end item-end :tool tool))))))
        (move-point end point)
        (let ((at (position group (session-items session))))
          (replace-items session at (1+ at) new-items))))
    (delete-point start)
    (delete-point end)
    (first new-items)))

(define-command acp-fold-tool-calls () ()
  "Fold every finished, un-failed tool call of the turn at point, each
consecutive run into its own one line, \"N tool calls\". A tool call that is
still running or failed is left as it is, and splits the run in two."
  (let* ((session (current-session))
         (turn (turn-at session (current-point)))
         (runs (tool-runs-of-turn session turn)))
    (unless runs (editor-error "No finished tool call in this turn"))
    (dolist (run runs)
      (if (rest run)
          (fold-tool-run session run)
          (let ((tool (ritem-tool (first run))))
            (when (tool-open-p tool) (setf (tool-open-p tool) nil) (redraw-area (tool-area tool))))))
    (message "Folded ~D run~:P of tool calls" (length runs))))

;;; Opening a file that an answer points to

(defun reference-char-p (char) (or (alphanumericp char) (find char "/_.:-~#@+%")))

(defparameter *reference-trailing-punctuation* ".,:)]}"
  "A character that ends a sentence, not a reference, when it is the very
last one scanned: \"cart.py:4.\" still names line 4, not line \"4.\".")

(defun decode-percent (string)
  "STRING with any %XX escape (a file:// address's own) replaced by the
character it names, so \"my%20file.lisp\" reads as \"my file.lisp\"; a
stray '%' not followed by two hex digits is left exactly as it was."
  (with-output-to-string (out)
    (loop :with i := 0
          :while (< i (length string))
          :do (if (and (char= (char string i) #\%) (< (+ i 2) (length string))
                      (digit-char-p (char string (1+ i)) 16) (digit-char-p (char string (+ i 2)) 16))
                  (progn (write-char (code-char (parse-integer string :start (1+ i) :end (+ i 3) :radix 16))
                                      out)
                         (incf i 3))
                  (progn (write-char (char string i) out) (incf i))))))

(defun parse-reference (token)
  "The (path . line) that TOKEN names, such as \"src/chat.lisp:120\",
\"tests/x.lisp:10:5\", \"tests/x.lisp:10-20\" (the first line of a range) or
\"file:///a/b#L10\"; NIL if it names none. A \"file://\" address that does not
continue with '/' names none either: its host would have to be a folder of
the project, which is not what it means. A path with a space in it is not
recognised, by either form: a space ends the scan before the reference is
seen at all."
  (cond
    ((uiop:string-prefix-p "file://" token)
     (let ((rest (subseq token 7)))
       (when (uiop:string-prefix-p "/" rest)
         (let ((hash (position #\# rest)))
           (cons (decode-percent (if hash (subseq rest 0 hash) rest))
                 (and hash (parse-integer rest :start (1+ (or (position #\L rest :start hash) hash))
                                         :junk-allowed t)))))))
    (t
     (let* ((parts (uiop:split-string token :separator ":"))
            (path (first parts))
            (line (second parts))
            (digits (and line (or (position-if-not #'digit-char-p line) (length line)))))
       (when (and line (plusp (length path)) digits (plusp digits))
         (cons path (parse-integer line :end digits)))))))

(defun line-reference-at (point)
  "The (path . line) that the text around POINT names, or NIL."
  (let* ((text (line-string point))
         (column (point-charpos point))
         (start (1+ (or (position-if-not #'reference-char-p text :end column :from-end t) -1)))
         (end (or (position-if-not #'reference-char-p text :start column) (length text)))
         (token (string-right-trim *reference-trailing-punctuation* (subseq text start end))))
    (when (plusp (length token))
      (parse-reference token))))

(defun resolve-reference-path (session path)
  (if (uiop:string-prefix-p "/" path)
      path
      (uiop:native-namestring (merge-pathnames path (uiop:ensure-directory-pathname
                                                      (session-directory session))))))

(defun open-reference-at (session point)
  "If POINT names a file inside the project, that is a regular file of a
sane size and is not protected, open it there, at its line, in another
window, and return T. The same checks as reading a file for the agent
(files.lisp): never a FIFO, a device, a socket or a folder."
  (let ((reference (line-reference-at point)))
    (when reference
      (let* ((path (resolve-reference-path session (car reference)))
             (real (real-path path)))
        (when (and real (ignore-errors (check-regular-file real *largest-file*))
                   (inside-p real (session-directory session))
                   (not (protected-p path (session-directory session))))
          (let ((buffer (find-file-buffer real)))
            (switch-to-window (pop-to-buffer buffer))
            (when (cdr reference) (move-to-line (buffer-point buffer) (cdr reference))))
          t)))))

;;; Copying an item, or the code block under the cursor: a fence is only ever
;;; looked for inside one :ANSWER item, between its own start and end, never
;;; across items, and matched by its own number of backticks, like a real
;;; Markdown parser (render.lisp's own), not by counting backtick-looking
;;; lines regardless of how many of them a block they belong to.

(defun fence-open-p (text)
  "The number of backticks TEXT's fence line opens with, after any leading
spaces (a fence indented inside a list item), or NIL if it is not one."
  (let* ((indent (or (position-if-not #'blank-p text) (length text)))
         (ticks (or (position-if-not (lambda (c) (char= c #\`)) text :start indent) (length text))))
    (when (and (<= 3 (- ticks indent)) (not (find #\` text :start ticks)))
      (- ticks indent))))

(defun fence-close-p (text ticks)
  (let* ((indent (or (position-if-not #'blank-p text) (length text)))
         (trimmed (string-right-trim '(#\Space #\Tab #\Return) (subseq text indent))))
    (and (plusp (length trimmed)) (<= ticks (length trimmed))
         (every (lambda (c) (char= c #\`)) trimmed))))

(defun fence-ticks-at (point from)
  "Scanning forward from FROM, the number of backticks of the fence that is
open exactly at the start of POINT's own line, or NIL: found by replaying
fence open/close in order, like RENDER.LISP's own parser does, so a
three-backtick line inside a four-backtick block is content, not a close."
  (with-point ((p from))
    (let ((ticks nil))
      (loop :while (point< p point)
            :do (let ((text (line-string p)))
                  (if ticks
                      (when (fence-close-p text ticks) (setf ticks nil))
                      (setf ticks (fence-open-p text))))
                (unless (line-offset p 1) (return)))
      ticks)))

(defun code-block-bounds (session point)
  "The (start . end) of the fenced code block POINT is inside, without its
fence lines, or NIL: only ever inside an open :ANSWER item. When no closing
fence is found (an answer cut off before its own closed), the end is the
item's own end, its last line included — not the start of whatever line the
search for a fence happened to stop on, which would drop that last line."
  (let ((item (item-at-point session point)))
    (when (and item (eq (ritem-kind item) :answer) (not (ritem-folded item))
               (not (fence-open-p (line-string point))))
      (let* ((item-start (ritem-start item)) (item-end (item-end* session item))
             (ticks (fence-ticks-at point item-start)))
        (when ticks
          (with-point ((start point) (end point))
            (loop :while (and (line-offset start -1) (not (eql ticks (fence-open-p (line-string start))))))
            (line-offset start 1)
            (let ((end-line (line-number-at-point item-end))
                  closed)
              (loop :do (unless (line-offset end 1) (return))
                    :until (or (setf closed (fence-close-p (line-string end) ticks))
                               (<= end-line (line-number-at-point end))))
              (cons (copy-point start :temporary)
                    (if closed
                        (copy-point (line-start end) :temporary)
                        (copy-point item-end :temporary))))))))))

(define-command acp-copy-item () ()
  "Copy the whole item under the cursor to the kill ring, or, when the cursor
is in a code block, that block without its fence lines."
  (let* ((session (current-session))
         (block (code-block-bounds session (current-point))))
    (if block
        (let ((text (points-to-string (car block) (cdr block))))
          (copy-to-clipboard-with-killring text)
          (message "Copied ~D line~:P" (length (lines text))))
        (let* ((item (or (item-at-point session (current-point))
                        (editor-error "There is no item here")))
               (text (item-text session item)))
          (copy-to-clipboard-with-killring text)
          (message "Copied ~D line~:P" (length (lines text)))))))

;;; Copying a region that touches a folded item: the whole text of that item,
;;; not its one-line summary, which is all the buffer itself holds for it.

(defun region-text (session start end)
  "The text between START and END, except that a folded item, or a group of
tool calls (which is always shown as one line, never only 'folded'),
overlapping it is given in full. The second value is how many were
expanded."
  (when (point< end start) (rotatef start end))
  (let ((items (sort (remove-if-not (lambda (item)
                                      (and (or (ritem-folded item) (eq (ritem-kind item) :tool-group))
                                           (point< (ritem-start item) end)
                                           (point< start (item-end* session item))))
                                    (coerce (session-items session) 'list))
                     #'point< :key #'ritem-start)))
    (values
     (with-output-to-string (out)
       (with-point ((here start))
         (dolist (item items)
           (let ((item-start (point-max here (ritem-start item)))
                 (item-end (point-min end (item-end* session item))))
             (when (point< here item-start) (write-string (points-to-string here item-start) out))
             (write-string (item-text session item) out)
             (move-point here item-end)))
         (when (point< here end) (write-string (points-to-string here end) out))))
     (length items))))

(define-command acp-copy-region (start end) (:region)
  "Copy the text of the region, with the whole text of any folded item it
touches, not its one-line summary."
  (with-killring-context (:appending (continue-flag :kill))
    (multiple-value-bind (text count) (region-text (current-session) start end)
      (copy-to-clipboard-with-killring text)
      (if (plusp count)
          (message "Copied, with ~D folded item~:P in full" count)
          (message "Copied ~D line~:P" (length (lines text))))))
  ;; Lem's own COPY-REGION ends the same way: the region stays selected
  ;; otherwise, unlike every other copy this file adds.
  (lem/buffer/internal::buffer-mark-cancel (current-buffer)))

;;; Help

(defparameter *reading-help*
  "Return sends, or presses a button, or opens a file reference here.
M-Return/C-j new line.  C-c C-c stops the agent.  C-c C-a answers its question.
C-c C-o mode.  C-c C-s a setting.  C-c / a slash command.  M-p/M-n input history.
C-c C-l the log.  C-c C-q ends it.  C-c C-t/C-c C-e one or every tool call.
C-c C-y the agent's plan, for a few seconds.
C-c C-n/C-c C-p next/previous item   C-c C-j u/U next/previous message of yours
C-c C-j q/Q next/previous waiting question   C-c C-j f/l first/last item
C-c C-f fold or unfold the item here   C-c C-j t fold every thought
C-c C-j T fold the tool calls of this turn   C-c C-u unfold everything
C-c C-w copies the item here, or a code block under it   M-w copies the region")

(define-command acp-help () ()
  "Show the keys of this conversation."
  (current-session)
  (message "~A" *reading-help*))

;;; Keys

(define-key *acp-mode-keymap* "C-c C-n" 'acp-next-item)
(define-key *acp-mode-keymap* "C-c C-p" 'acp-previous-item)
(define-key *acp-mode-keymap* "C-c C-j u" 'acp-next-user-message)
(define-key *acp-mode-keymap* "C-c C-j U" 'acp-previous-user-message)
(define-key *acp-mode-keymap* "C-c C-j q" 'acp-next-waiting-question)
(define-key *acp-mode-keymap* "C-c C-j Q" 'acp-previous-waiting-question)
(define-key *acp-mode-keymap* "C-c C-j f" 'acp-first-item)
(define-key *acp-mode-keymap* "C-c C-j l" 'acp-last-item)
(define-key *acp-mode-keymap* "C-c C-f" 'acp-toggle-item-fold)
(define-key *acp-mode-keymap* "C-c C-j t" 'acp-fold-thoughts)
(define-key *acp-mode-keymap* "C-c C-j T" 'acp-fold-tool-calls)
(define-key *acp-mode-keymap* "C-c C-u" 'acp-unfold-everything)
(define-key *acp-mode-keymap* "C-c C-w" 'acp-copy-item)
(define-key *acp-mode-keymap* "M-w" 'acp-copy-region)
(define-key *acp-mode-keymap* "C-c ?" 'acp-help)
