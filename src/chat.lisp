;;;; One conversation: its buffer, and what happens when the agent speaks.
;;;;
;;;; The buffer is read-only text (what was said), then the prompt, then what the
;;;; user is typing. Everything new goes in at OUTPUT-POINT, above the prompt, so
;;;; typing while the agent works is safe. All of this runs in the editor thread.

(in-package :lem-acp)

(defvar *tool-lines* 6
  "Lines of a tool call shown while it runs, before the rest is folded.
Once it is finished, it folds to its one line: C-c C-t opens it again.")

(defvar *options* '()
  "Settings for new conversations: ((agent (option . value)...)...).
For example ((\"opencode\" (\"mode\" . \"plan\"))). M-x acp-set-option shows the names.")

(defparameter *redraw-interval* 0.1
  "Seconds between redraws while a lot of text is arriving.")

(defvar *session-serial* 0
  "The SERIAL of the last session that was created.")

(defclass session ()
  ((name :initarg :name :reader session-name
         :documentation "Name of the agent, to show.")
   (directory :initarg :directory :reader session-directory)
   (buffer :initarg :buffer :reader session-buffer)
   (agent :initform nil :accessor session-agent)
   (id :initform nil :accessor session-id)
   (state :initform :starting :accessor session-state
          :documentation ":STARTING, :READY, :WORKING or :CLOSED.")
   (output-point :accessor session-output-point)
   (input-point :accessor session-input-point)
   (stream :initform nil :accessor session-stream
           :documentation "Which message the text at OUTPUT-POINT belongs to.")
   (tools :initform (make-hash-table :test 'equal) :reader session-tools
          :documentation "Tool call id -> TOOL.")
   (plan :initform nil :accessor session-plan
         :documentation "The area of the plan in this turn, in the transcript: every look.")
   (plan-entries :initform nil :accessor session-plan-entries
                 :documentation "The plan's steps, for the status line and C-c C-y's popup.
NIL between turns that send none, and once the conversation ends: a
leftover plan from an earlier, unrelated turn names no current step
(STYLE-SESSION-CLOSED and SEND-NOW, below, both clear it).")
   (look :initform :plain :accessor session-look
         :documentation "*CHAT-LOOK* as it was when this session's buffer was set up
\(STYLE-SET-UP-BUFFER, style.lisp\); read everywhere instead of the global,
so changing it does not reach back into an open conversation.")
   (turn-time :initform nil :accessor session-turn-time
              :documentation "GET-UNIVERSAL-TIME when the current turn began (SEND-NOW), for
every header drawn during it (style.lisp). NIL while loading an old
conversation: its messages show no time, rather than the loading time.
Also where WORKING-TEXT (style.lisp) counts the seconds from: one clock
for both, not two.")
   (animation-frame :initform 0 :accessor session-animation-frame
                    :documentation "Which frame of *WORKING-ANIMATION* this session's own working
indicator is on; advanced by the one shared timer, TICK-WORKING-ANIMATION
(style.lisp), reset to 0 at the start of every turn.")
   (questions :initform '() :accessor session-questions
              :documentation "Questions without an answer, oldest first.")
   (all-questions :initform '() :accessor session-all-questions
                  :documentation "Every question this session has ever asked, answered or not:
unlike QUESTIONS, never shortened, so a resize can still keep an answered
question's frame the right width (style.lisp).")
   (modes :initform '() :accessor session-modes)
   (mode :initform nil :accessor session-mode)
   (chosen-mode :initform nil :accessor session-chosen-mode
                :documentation "The id of a mode the USER chose (M-x acp-set-mode),
when the agent offers modes of its own, not through an option: carried by
M-x acp-cd. NIL when the mode is the agent's own default, or came from
anywhere other than the user choosing it here.")
   (options :initform '() :accessor session-options
            :documentation "Settings that the agent offers, such as the model.")
   (status :initform (make-status) :accessor session-status
           :documentation "Everything the agent has sent about its model, effort,
context, cost and tokens, each with where it came from and when it last changed.
See src/status.lisp.")
   (chosen-options :initform '() :accessor session-chosen-options
                   :documentation "(id . value) of every setting the USER chose
 (M-x acp-set-option, or a mode that is itself an option), oldest first:
 carried by M-x acp-cd. Not what the agent set on its own, or its defaults.")
   (turn :initform 0 :accessor session-turn
         :documentation "Number of the current turn, to know a late answer.")
   (cancelled-p :initform nil :accessor session-cancelled-p
                :documentation "True after asking the agent to stop this turn.")
   (waiting :initform '() :accessor session-waiting
            :documentation "Messages to send later, oldest first: (text . blocks).")
   (draft-blocks :initform '() :accessor session-draft-blocks
                 :documentation "Context that came back with a message that was not sent.")
   (muted-p :initform nil :accessor session-muted-p
            :documentation "True after abandoning a turn: what still comes is not wanted.")
   (loading-p :initform nil :accessor session-loading-p
              :documentation "True while the agent repeats an old conversation.")
   (replaying-p :initform nil :accessor session-replaying-p
                :documentation "True while M-x acp-cd's SESSION/LOAD repeats a
conversation already in the buffer: unlike MUTED-P, only what would be
drawn again (a message, a thought, a tool call, the plan) is dropped; a
mode, a setting or the commands the agent announces are still kept.")
   (settings-pending :initform 0 :accessor session-settings-pending
                     :documentation "How many SESSION/SET_MODE or
SESSION/SET_CONFIG_OPTION calls are still waiting for an answer: M-x
acp-cd refuses to move while this is above zero, so it never carries a
choice that may not really be in force yet.")
   (carrying-p :initform nil :accessor session-carrying-p
               :documentation "True for the whole span of CARRY-OVER-SETTINGS,
after M-x acp-cd: SEND-PROMPT queues a message rather than send it while
this is true, since only CARRY-OVER-SETTINGS itself empties that queue
once it is done -- a plain M-X ACP-SET-MODE or M-x acp-set-option, which
also raises SESSION-SETTINGS-PENDING but never empties SESSION-WAITING on
its own, must not make SEND-PROMPT queue a message nobody would ever send.")
   (capabilities :initform nil :accessor session-capabilities)
   (auth-methods :initform nil :accessor session-auth-methods
                 :documentation "What INITIALIZE offered to log in with.")
   (command :initarg :command :initform nil :reader session-command
            :documentation "The agent's program and arguments, to say how to log in from a terminal.")
   (start :initarg :start :reader session-start
          :documentation "Called with the session when the agent is ready to open one.")
   (commands :initform '() :accessor session-commands)
   (roots :initform '() :accessor session-roots
          :documentation "Where the agent may go without asking: (action . directory).")
   (history :initarg :history :initform (lem/common/history:make-history) :reader session-history
            :documentation "Earlier messages, for M-p/M-n: a fresh one, unless
M-x acp-cd passes the one of the conversation it moves.")
   (opened :initform (get-universal-time) :reader session-opened
           :documentation "When the conversation started, for M-x acp-list.")
   (serial :initform (incf *session-serial*) :reader session-serial
           :documentation "The order conversations were opened, for M-x acp-list.
BUFFER-LIST is not that order: visiting a buffer moves it to the front.")))

(defun buffer-session (&optional (buffer (current-buffer)))
  (buffer-value buffer 'session))

(defun current-session ()
  (or (buffer-session)
      (editor-error "This is not a conversation with an agent")))

(defun session-embedded-context-p (session)
  (ref (session-capabilities session) "promptCapabilities" "embeddedContext"))

(defun session-open-p (session)
  (not (eq :closed (session-state session))))

;;; Writing in the buffer

(defun move-undo (buffer distance)
  "Move the positions of everything that can be undone in BUFFER.
Lem has WITH-INHIBIT-UNDO for this, but it counts from the end of what is inserted."
  (flet ((move-edit (edit)
           (unless (eq edit :separator)
             (incf (lem/buffer/internal::edit-position edit) distance))))
    (map nil #'move-edit (lem/buffer/internal::buffer-edit-history buffer))
    (map nil #'move-edit (lem/buffer/internal::buffer-redo-stack buffer))))

(defun call-as-agent (buffer function)
  "Call FUNCTION, which changes the part of BUFFER that the user does not write.
Undo must not touch that part, and must still find the text of the user after it."
  (let ((*inhibit-read-only* t)
        (session (buffer-session buffer)))
    (if (not (buffer-enable-undo-p buffer))
        (funcall function)
        (let ((before (when (undo-p buffer)
                        (position-at-point (session-input-point session)))))
          (setf (lem/buffer/internal::buffer-%enable-undo-p buffer) nil)
          (unwind-protect (funcall function)
            (buffer-enable-undo buffer)
            (when before
              (move-undo buffer (- (position-at-point (session-input-point session))
                                   before))))))))

(defun undo-p (buffer)
  "True when there is something to undo or redo in BUFFER."
  (flet ((editp (edit) (not (eq edit :separator))))
    (or (some #'editp (lem/buffer/internal::buffer-edit-history buffer))
        (some #'editp (lem/buffer/internal::buffer-redo-stack buffer)))))

(defun forget-undo (buffer)
  (buffer-disable-undo buffer)
  (buffer-enable-undo buffer))

(defmacro as-agent ((buffer) &body body)
  `(call-as-agent ,buffer (lambda () ,@body)))

(defvar *current-speaker* nil
  "Who PUT is writing for right now: :USER, :AGENT, :TOOL or :THOUGHT, or NIL.
Only read in the BARS look, to colour the margin beside what is written.")

(defun put (point text &optional attribute)
  "Insert read-only TEXT at POINT."
  (as-agent ((point-buffer point))
    (let* ((session (buffer-session (point-buffer point)))
           (start (and *current-speaker* session (eq (session-look session) :bars)
                      (copy-point point :right-inserting))))
      (if attribute
          (insert-string point text :attribute attribute :read-only t)
          (insert-string point text :read-only t))
      (when start
        (put-text-property start point 'acp-speaker *current-speaker*)
        (delete-point start)))))

(defun fresh-line-at (point)
  (unless (start-line-p point)
    (put point (string #\Newline))))

(defun blank-line-at (point)
  "Leave one empty line before POINT, unless it is at the start of the buffer."
  (fresh-line-at point)
  (with-point ((previous point))
    (when (and (line-offset previous -1)
               (not (string= "" (line-string previous))))
      (put point (string #\Newline)))))

(defstruct area
  "A piece of the buffer that is drawn again when it changes."
  start end draw speaker)

(defun add-area (session draw &optional speaker)
  "Add an area in its own lines. DRAW is a function that writes at a point.
SPEAKER, when given, is who this area belongs to: :USER, :AGENT, :TOOL,
:THOUGHT or :QUESTION. It decides the margin and header that STYLE.LISP
draws in the BARS and CARDS looks; it does not matter, and draws nothing, in
the default look."
  (finish-markdown-stream session)
  (let ((point (session-output-point session))
        (*current-speaker* speaker))
    (if (eq :area (session-stream session))
        (fresh-line-at point)
        (blank-line-at point))
    (setf (session-stream session) :area)
    (when speaker (open-segment session point speaker))
    (let ((start (copy-point point :right-inserting)))
      (funcall draw point)
      (make-area :start start
                   :end (copy-point point :right-inserting)
                   :draw draw :speaker speaker))))

(defun redraw-area (area)
  (let ((start (area-start area))
        (end (area-end area))
        (*current-speaker* (area-speaker area)))
    (as-agent ((point-buffer start))
      (delete-between-points start end)
      ;; A newline always separates two areas, so no other point is here.
      (with-point ((point start :left-inserting))
        (funcall (area-draw area) point)
        (move-point end point)))))

(defun stream-speaker (key)
  "Who KEY (the first item of a stream's key, from CHAT.LISP) is speaking for."
  (case (first key)
    (:message :agent)
    (:thought :thought)
    (:user :user)))

(defun add-stream (session key text &optional attribute)
  "Add TEXT to the message KEY, or start that message."
  (let ((point (session-output-point session))
        (*current-speaker* (stream-speaker key)))
    (cond
      ((not (equal key (session-stream session)))
       (finish-markdown-stream session)
       (blank-line-at point)
       (setf (session-stream session) key)
       (open-segment session point *current-speaker*)
       (open-stream-item session point key))
      ;; KEY is unchanged, but late text for it arrived after its own item
      ;; already closed (the turn ended, then more came): a blank line, a new
      ;; header and an item of its own, the same as if the stream had just
      ;; started.
      ((not (buffer-value (session-buffer session) 'open-item))
       (blank-line-at point)
       (open-segment session point *current-speaker*)
       (open-stream-item session point key)))
    (if (and *render-markdown* (null attribute) (eq :message (first key)))
        (render-message-chunk session text)
        (put point text attribute))))

(defun add-note (session text &optional (attribute 'dim-attribute))
  "Add a message from the editor itself."
  (finish-markdown-stream session)
  (let ((point (session-output-point session)))
    (blank-line-at point)
    (put point text attribute)
    (setf (session-stream session) :note)))

(defun set-up-buffer (session)
  (let ((buffer (session-buffer session)))
    (setf (buffer-value buffer 'session) session)
    (with-point ((point (buffer-end-point buffer) :left-inserting))
      (setf (session-output-point session) (copy-point point :left-inserting))
      (with-point ((start point :right-inserting))
        (put point (string #\Newline))
        (put point "> " 'prompt-attribute)
        (setf (session-input-point session) (copy-point point :right-inserting))
        (move-point (session-output-point session) start)))
    (buffer-end (buffer-point buffer))
    (add-hook (variable-value 'before-change-functions :buffer buffer) 'protect-transcript)
    (buffer-enable-undo buffer)
    (style-set-up-buffer session)))

(defun protect-transcript (point change)
  "Lem protects read-only characters, but not the end of a line above the prompt."
  (declare (ignore change))
  (let ((session (buffer-session (point-buffer point))))
    (when (and session
               (not *inhibit-read-only*)
               (point< point (session-input-point session)))
      ;; Backspace at the start of the prompt has already gone to the line above.
      (with-point ((next point))
        (when (and (character-offset next 1)
                   (same-line-p next (session-input-point session))
                   (not (same-line-p next point)))
          (move-point point (session-input-point session))))
      (error 'read-only-error))))

(defun input-string (session)
  (points-to-string (session-input-point session)
                    (buffer-end-point (session-buffer session))))

(defun set-input (session text)
  (let ((buffer (session-buffer session)))
    (delete-between-points (session-input-point session) (buffer-end-point buffer))
    (insert-string (buffer-end-point buffer) text)
    (buffer-end (buffer-point buffer))))

;;; Tool calls

(defstruct tool
  (fields (make-hash-table :test 'equal))
  area
  (open-p nil)
  (hidden nil))

(defun tool-ref (tool &rest keys)
  (apply #'ref (tool-fields tool) keys))

(defun merge-fields (tool update)
  "Updates carry only what changed."
  (maphash (lambda (key value)
             (when value
               (setf (gethash key (tool-fields tool)) value)))
           update))

(defun tool-command (tool)
  "The whole command that a tool call runs, or NIL."
  (let ((command (tool-ref tool "rawInput" "command")))
    (typecase command
      (string command)
      ;; Quoted, to tell one name with spaces from two names.
      (cons (format nil "~{~A~^ ~}"
                    (mapcar (lambda (word) (uiop:escape-sh-token (text-of word))) command))))))

(defun content-lines (content)
  (let ((type (ref content "type")))
    (cond ((equal type "diff")
           (cons (cons (one-line (ref content "path")) 'title-attribute)
                 (diff-lines (ref content "oldText") (ref content "newText"))))
          ((equal type "content")
           (let ((block (ref content "content")))
             (if (equal "text" (ref block "type"))
                 (mapcar #'list (lines (ref block "text")))
                 (list (cons (format nil "[~A]" (ref block "type")) 'dim-attribute))))))))

(defun tool-lines (tool &optional everythingp)
  "What a tool call does, as a list of (text . attribute).
With EVERYTHINGP, also what the agent sent and is not in the rest."
  (handler-case (append (describe-tool tool)
                        (when everythingp
                          (undescribed-input tool)))
    ;; Not in the shape that the protocol says: show it as it came.
    (error () (list (cons (to-json (tool-fields tool)) 'dim-attribute)))))

(defun describe-tool (tool)
  (let* ((command (tool-command tool))
         (content (ref-list (tool-fields tool) "content"))
         (lines (append
                 (when command
                   (loop :for line :in (lines command)
                         :for prefix := "$ " :then "  "
                         :collect (cons (concatenate 'string prefix line) 'title-attribute)))
                 (loop :for location :in (ref-list (tool-fields tool) "locations")
                       :for path := (ref location "path")
                       :unless (find path content :key (lambda (content) (ref content "path"))
                                                  :test #'equal)
                       :collect (cons (format nil "~A~@[:~A~]" (one-line path)
                                              (ref location "line"))
                                      'dim-attribute))
                 (loop :for part :in content :append (content-lines part)))))
    (or lines
        (let ((input (tool-ref tool "rawInput")))
          (when (and (hash-table-p input) (plusp (hash-table-count input)))
            (list (cons (to-json input) 'dim-attribute)))))))

(defun undescribed-input (tool)
  "The parts of the input that DESCRIBE-TOOL leaves out: they may contradict the rest."
  (let* ((input (tool-ref tool "rawInput"))
         (content (ref-list (tool-fields tool) "content"))
         (locations (ref-list (tool-fields tool) "locations"))
         (shown (append (list (tool-ref tool "title"))
                        (mapcar (lambda (location) (ref location "path")) locations)
                        (loop :for part :in content
                              :append (list (ref part "path") (ref part "oldText")
                                            (ref part "newText")
                                            (ref part "content" "text"))))))
    (flet ((describe-value (key value)
             (loop :for line :in (or (lines value) '(""))
                   :for prefix := (format nil "~A: " (one-line key)) :then "  "
                   :collect (cons (concatenate 'string prefix line) 'dim-attribute))))
      (cond ((null input) '())
            ((not (hash-table-p input))
             (describe-value "input" input))
            ;; Without anything else, DESCRIBE-TOOL shows it whole.
            ((or (tool-command tool) content locations)
             (loop :for key :being :each :hash-key :of input :using (:hash-value value)
                   :unless (or (null value)
                               (and (equal key "command") (tool-command tool))
                               ;; Only the same text: a part of it could pass unseen.
                               (member value shown :test #'equal))
                     :append (describe-value key value)))))))

(defun squeeze-spaces (string)
  "STRING with the number of spaces in place of long runs, which push text out of sight."
  (with-output-to-string (out)
    (loop :with i := 0
          :while (< i (length string))
          :do (let* ((end (or (position-if-not #'blank-p string :start i)
                              (length string)))
                     (count (- end i)))
                (cond ((zerop count)
                       (write-char (char string i) out)
                       (incf i))
                      (t
                       (if (< (if (zerop i) 80 20) count)
                           (format out " (~D spaces) " count)
                           (write-string string out :start i :end end))
                       (setf i end)))))))

(defun squeeze-lines (lines)
  "LINES with nothing that could hide a part of them from who reads quickly."
  (flet ((emptyp (line)
           (every #'blank-p (text-of (car line)))))
    (loop :while lines
          :append (let ((count (or (position-if-not #'emptyp lines) (length lines))))
                    (cond ((< 2 count)
                           (setf lines (nthcdr count lines))
                           (list (cons (format nil "(~D empty lines)" count) 'dim-attribute)))
                          (t
                           (destructuring-bind (text . attribute) (pop lines)
                             (list (cons (squeeze-spaces (text-of text)) attribute)))))))))

(defun put-lines (point lines)
  (loop :for (text . attribute) :in lines
        :do (put point (string #\Newline))
            (put point (format nil "    ~A" text) attribute)))

(defun put-button (point text attribute callback)
  (as-agent ((point-buffer point))
    (lem/button:insert-button point text callback :attribute attribute)))

(defun tool-status-text (tool)
  "The word drawn for TOOL's status: not always the protocol's own word."
  (let ((status (or (tool-ref tool "status") "pending")))
    (cond ((equal status "in_progress") "running")
          ((equal status "completed") "done")
          (t status))))

(defun draw-tool (session tool point)
  ;; A tool call folded into a group (reading.lisp) draws nothing: its own
  ;; area is left exactly as the deletion around it left it, and the group's
  ;; own line is what is on screen until it is unfolded again.
  (when (tool-hidden tool) (return-from draw-tool))
  (let* ((status (or (tool-ref tool "status") "pending"))
         ;; A pending tool that needs permission is described in the question.
         (lines (unless (equal status "pending") (tool-lines tool)))
         ;; Once it is finished, it folds to its one line, so an old chat stays short.
         ;; A failed call does not: the reason for the failure is what the user needs.
         (foldp (and (finished-p tool) (not (equal status "failed")) (not (tool-open-p tool))))
         ;; How many lines folding would hide, open or not: that decides the button.
         (hideable (if (and (finished-p tool) (not (equal status "failed")))
                       (length lines)
                       (max 0 (- (length lines) *tool-lines*))))
         (shown (cond ((tool-open-p tool) lines)
                      (foldp '())
                      ((<= (length lines) *tool-lines*) lines)
                      (t (subseq lines 0 *tool-lines*))))
         (hidden (- (length lines) (length shown)))
         (start (copy-point point :right-inserting))
         (state-attribute (if (equal status "failed") 'error-attribute 'dim-attribute)))
    (if (eq (session-look session) :cards)
        (put-card-tool-line point (one-line (or (tool-ref tool "title") (tool-ref tool "kind") "tool"))
                            (tool-status-text tool) state-attribute)
        (progn
          (put point (format nil "[~A] " (tool-status-text tool)) state-attribute)
          (put point (one-line (or (tool-ref tool "title") (tool-ref tool "kind") "tool"))
               'title-attribute)))
    (put-lines point shown)
    (when (or (plusp hidden) (and (tool-open-p tool) (plusp hideable)))
      (put point (format nil "~%    "))
      (put-button point
                  (if (tool-open-p tool) "[show less]" (format nil "[~D more line~:P]" hidden))
                  'dim-attribute
                  (lambda ()
                    (setf (tool-open-p tool) (not (tool-open-p tool)))
                    (redraw-area (tool-area tool)))))
    (put-text-property start point 'acp-tool tool)
    (delete-point start)))

(defun finished-p (tool)
  (not (member (or (tool-ref tool "status") "pending") '("pending" "in_progress")
               :test #'equal)))

(defun update-tool (session update &key newp)
  "Create or change the tool call that UPDATE names, and return it.
With NEWP, one that finished is not changed: the agent is using its name again."
  (let* ((update (if (hash-table-p update) update (object)))
         (id (ref update "toolCallId"))
         (tool (and id (gethash id (session-tools session)))))
    (cond ((and tool (not (and newp (finished-p tool))))
           (merge-fields tool update)
           (redraw-area (tool-area tool))
           (dolist (question (session-questions session))
             (when (eq tool (question-tool question))
               (redraw-area (question-area question)))))
          (t
           (setf tool (make-tool))
           (when id
             (setf (gethash id (session-tools session)) tool))
           (merge-fields tool update)
           (setf (tool-area tool)
                 (add-area session (lambda (point) (draw-tool session tool point)) :tool))
           (add-item session :tool (area-start (tool-area tool)) (area-end (tool-area tool))
                     :tool tool)))
    tool))

(defun mark-unfinished-tools (session status)
  "The protocol sends no news of tools that were stopped, so mark them here."
  (loop :for tool :being :each :hash-value :of (session-tools session)
        :unless (finished-p tool)
        :do (setf (gethash "status" (tool-fields tool)) status)
            (redraw-area (tool-area tool))))

;;; Questions

(defstruct question
  "TITLE and LINES are functions: an agent may ask first and give the details later.
FRAME-TOP and FRAME-BOTTOM are the frame's own two lines, in BARS and
CARDS: their own small AREAs, so a resize can keep them the right width
without ever touching AREA (the question's body), and so without ever
moving a point inside it (style.lisp)."
  title lines options callback area tool one-per-line
  frame-top frame-bottom
  (answer nil))

(defstruct option
  label value)

(defun freeze-question (question)
  "Keep QUESTION as it is, whatever comes later."
  (setf (question-title question) (constantly (funcall (question-title question)))
        (question-lines question) (constantly (funcall (question-lines question)))
        (question-tool question) nil))

(defun question-contents (question)
  "All that QUESTION shows, to know if it changed."
  (cons (funcall (question-title question))
        (mapcar #'car (funcall (question-lines question)))))

(defun question-text (question)
  "What QUESTION asks, in one line."
  (flet ((cut (text)
           (if (< 70 (length text))
               (format nil "~A..." (subseq text 0 67))
               text)))
    (let ((lines (funcall (question-lines question))))
      (format nil "~A~@[  ~A~]~@[ (and ~D more line~:P)~]"
              (cut (funcall (question-title question)))
              (when lines (cut (one-line (car (first lines)))))
              (when (rest lines) (length (rest lines)))))))

(defparameter *long-question* 12
  "From this number of lines on the screen, a question says it next to its answers.")

(defun screen-lines (lines)
  "About how many lines LINES take on a screen."
  (loop :for (text) :in lines
        :sum (max 1 (ceiling (length text) 80))))

(defun draw-question (session question point)
  ;; In BARS and CARDS, a question cannot be missed: a framed box above and
  ;; below it, on their own lines, and its choices each on their own line.
  ;; What it asks does not change: the title and the lines are exactly what
  ;; PLAIN shows. The frame's own two lines are their own small AREAs (kept
  ;; on QUESTION itself), redrawn on a resize without ever touching this
  ;; body or moving a point inside it.
  (let* ((framed (not (eq (session-look session) :plain))))
    (when framed
      (let ((start (copy-point point :right-inserting)))
        (put-frame-top point (chat-width session))
        (setf (question-frame-top question)
              (make-area :start start :end (copy-point point :right-inserting)
                        :draw (lambda (p) (put-frame-top p (chat-width session)))
                        :speaker :question)))
      (put point (string #\Newline)))
    (put point (format nil "? ~A" (funcall (question-title question))) 'question-attribute)
    (let ((lines (funcall (question-lines question))))
      (put-lines point lines)
      (when (< *long-question* (screen-lines lines))
        (put point (format nil "~%    (About ~D lines: read them from the question mark)"
                           (screen-lines lines))
             'question-attribute)))
    (put point (format nil "~%    "))
    (if (question-answer question)
        (put point (format nil "-> ~A" (question-answer question)) 'dim-attribute)
        (loop :for option :in (question-options question)
              :for number :from 1
              :do (let ((option option))
                    (put-button point
                                (format nil "[~D] ~A" number (option-label option))
                                'question-attribute
                                (lambda () (answer session question option))))
                  (put point (if (or framed (question-one-per-line question))
                                 (format nil "~%    ")
                                 "   "))))
    (when framed
      (put point (string #\Newline))
      (let ((start (copy-point point :right-inserting)))
        (put-frame-bottom point (chat-width session))
        (setf (question-frame-bottom question)
              (make-area :start start :end (copy-point point :right-inserting)
                        :draw (lambda (p) (put-frame-bottom p (chat-width session)))
                        :speaker :question))))))

(defun ask (session title lines options callback &key tool one-per-line)
  "Ask the user something. CALLBACK gets the value of the option, or NIL if cancelled.
TITLE and LINES can be functions. The question is drawn again when TOOL changes.
Clears any popup message first — C-c C-y's plan, say — so nothing of ours
is ever left covering a question that just arrived."
  (clear-message)
  (let ((question (make-question :title (if (functionp title) title (constantly title))
                                 :lines (if (functionp lines) lines (constantly lines))
                                 :tool tool :one-per-line one-per-line
                                 :options options :callback callback)))
    (setf (question-area question)
          (add-area session (lambda (point) (draw-question session question point)) :question))
    (add-item session :question (area-start (question-area question)) (area-end (question-area question))
              :question question)
    (alexandria:appendf (session-questions session) (list question))
    (alexandria:appendf (session-all-questions session) (list question))
    ;; On the screen, the message would cover the question.
    (unless (get-buffer-windows (session-buffer session))
      (message "~A asks: ~A" (session-name session)
               (question-text question)))))

(defun answer (session question option)
  "Answer QUESTION with OPTION, or cancel it when OPTION is NIL."
  (when (member question (session-questions session))
    (alexandria:removef (session-questions session) question)
    (setf (question-answer question) (if option (option-label option) "Cancelled"))
    (redraw-area (question-area question))
    (funcall (question-callback question) (and option (option-value option)))))

(defun cancel-questions (session)
  (dolist (question (session-questions session))
    (answer session question nil)))

;;; Requests from the agent

(defparameter *plain-labels*
  '(("allow_once" "allow" "allow once")
    ("allow_always" "always allow" "allow always")
    ("reject_once" "reject" "reject once" "deny")
    ("reject_always" "always reject" "reject always"))
  "Names that already say what an option does.")

(defun permission-label (option)
  "The name of OPTION. When the name does not say what it does, that too."
  (let ((name (one-line (ref option "name")))
        (kind (text-of (ref option "kind"))))
    (if (or (string= kind "")
            (member name (rest (assoc kind *plain-labels* :test #'string=))
                    :test #'string-equal))
        name
        (format nil "~A (~A)" name (substitute #\Space #\_ (one-line kind))))))

(defun ask-permission (session id params)
  (let ((call (ref params "toolCall")))
    ;; Two questions about the same call: each one keeps what it asked.
    (dolist (question (session-questions session))
      (when (and (question-tool question)
                 (eq (question-tool question)
                     (gethash (ref call "toolCallId") (session-tools session))))
        (freeze-question question)))
    (let* ((tool (update-tool session call :newp t))
           (agent (session-agent session))
           (choices (ref-list params "options"))
           (options (loop :for choice :in choices
                          :collect (make-option :label (permission-label choice)
                                                :value choice))))
      (flet ((reply (choice)
               (when (and (uiop:string-prefix-p "reject" (text-of (ref choice "kind")))
                          (not (finished-p tool)))
                 (setf (gethash "status" (tool-fields tool)) "rejected")
                 (redraw-area (tool-area tool)))
               (respond agent id
                        (object "outcome"
                                (if choice
                                    (object "outcome" "selected"
                                            "optionId" (ref choice "optionId"))
                                    (object "outcome" "cancelled"))))))
        (if options
            (ask session
                 (lambda ()
                   (format nil "Allow this~@[ (~A)~]? ~A"
                           (tool-ref tool "kind")
                           (squeeze-spaces (one-line (tool-ref tool "title")))))
                 ;; Everything, never folded: this is what the user is agreeing to.
                 (lambda () (squeeze-lines (tool-lines tool t)))
                 options
                 #'reply
                 :tool tool)
            (reply nil))))))

(defun allowed-p (session action real)
  (or (and (not (too-wide-p (session-directory session)))
           (inside-p real (session-directory session)))
      (loop :for (allowed . directory) :in (session-roots session)
            :thereis (and (eq action allowed) (below-p real directory)))))

(defun call-with-file-access (session id action path function)
  "Call FUNCTION with the real path if the agent may do ACTION, :READ or :WRITE, on PATH."
  (let* ((agent (session-agent session))
         (real (real-path path))
         (protectedp (and real (eq action :write) (protected-p path (session-directory session))))
         (parent (and real (parent-of real))))
    (labels ((run ()
               (handler-case
                   (if (equal real (real-path path)) ; a link can change while the user reads
                       (respond agent id (funcall function real))
                       (error "The path changed"))
                 (file-does-not-exist ()
                   (respond-error agent id +resource-not-found+
                                  (format nil "File not found: ~A" real)))
                 (error (condition)
                   (respond-error agent id +internal-error+ (princ-to-string condition)))))
             (refuse ()
               (respond-error agent id +internal-error+ "The user did not allow it")))
      (cond
        ((null real)
         (respond-error agent id +invalid-params+
                        "The path must be absolute, without '..' or control characters"))
        ((and (not protectedp)
              (allowed-p session action real))
         (run))
        (t
         (ask session
              (format nil "Let ~A ~(~A~) this file? ~A"
                      (session-name session) action
                      (cond (protectedp
                             "It can run commands or change permissions")
                            ((too-wide-p (session-directory session))
                             "This conversation has no project folder")
                            (t
                             "It is outside the project")))
              (list (cons (visible real) 'title-attribute))
              (append (list (make-option :label "Allow once" :value :once))
                      (unless (or protectedp (too-wide-p parent))
                        (list (make-option :label (format nil "Allow to ~(~A~) all of ~A"
                                                          action (visible parent))
                                           :value :directory)))
                      (list (make-option :label "Reject" :value :reject)))
              (lambda (value)
                (case value
                  (:once (run))
                  (:directory (push (cons action parent) (session-roots session))
                   (run))
                  (t (refuse))))))))))

(defun on-request (session id method params)
  "Do what the agent asks. It always gets an answer, because it waits for one."
  (handler-case (do-request session id method params)
    (error (condition)
      (respond-error (session-agent session) id +internal-error+
                     (princ-to-string condition)))))

(defun do-request (session id method params)
  (cond
    ((session-muted-p session)
     (if (equal method "session/request_permission")
         (respond (session-agent session) id
                  (object "outcome" (object "outcome" "cancelled")))
         (error "The user stopped this")))
    ((equal method "session/request_permission")
     (ask-permission session id params))
    ((equal method "fs/read_text_file")
     (call-with-file-access
      session id :read (ref params "path")
      (lambda (path)
        (object "content" (read-text path (ref params "line") (ref params "limit"))))))
    ((equal method "fs/write_text_file")
     (unless (stringp (ref params "content"))
       (error "The content is not text"))
     (call-with-file-access
      session id :write (ref params "path")
      (lambda (path)
        (write-text-reviewed path (ref params "content"))
        (object))))
    (t
     (respond-error (session-agent session) id +method-not-found+
                    (format nil "Not supported: ~A" method)))))

;;; Notifications from the agent

(defun block-text (block)
  (let ((type (ref block "type")))
    (cond ((equal type "text") (visible (ref block "text") :messagep t))
          ((equal type "resource_link") (format nil "[~A]" (one-line (ref block "uri"))))
          (type (format nil "[~A]" (one-line type)))
          (t ""))))

(defun draw-plan (entries point)
  (put point "Plan" 'title-attribute)
  (dolist (entry entries)
    (let ((status (ref entry "status")))
      (put point (format nil "~%    [~A] ~A"
                         (cond ((equal status "completed") "x")
                               ((equal status "in_progress") "~")
                               (t " "))
                         (one-line (ref entry "content")))
           (when (equal status "completed") 'dim-attribute)))))

(defun update-plan (session entries)
  ;; The plan is part of the transcript in every look, not in a window of its
  ;; own (style.lisp says why). STYLE-UPDATE-PLAN only keeps the status line's own
  ;; summary current.
  (let ((draw (lambda (point) (draw-plan entries point))))
    (cond ((session-plan session)
           (setf (area-draw (session-plan session)) draw)
           (redraw-area (session-plan session)))
          (t
           (setf (session-plan session) (add-area session draw))
           (add-item session :plan (area-start (session-plan session)) (area-end (session-plan session))))))
  (style-update-plan session entries))

(defun for-this-session-p (session params)
  "False for the news of a sub-agent, which has its own session."
  (or (null (session-id session))
      (null (ref params "sessionId"))
      (equal (session-id session) (ref params "sessionId"))))

(defparameter *drawn-update-kinds*
  '("agent_message_chunk" "user_message_chunk" "agent_thought_chunk"
    "tool_call" "tool_call_update" "plan")
  "SESSION/UPDATE kinds that put something new on the screen: dropped, not
drawn again, while SESSION-REPLAYING-P, since the text is already there
from before M-x acp-cd. Everything else (the commands the agent announces,
a mode or a setting, the usage) still updates SESSION as usual.")

(defun on-notification (session method params)
  (when (and (equal method "session/update")
             (not (session-muted-p session))
             (for-this-session-p session params))
    (let* ((update (ref params "update"))
           (kind (ref update "sessionUpdate")))
      (flet ((is (name) (equal kind name)))
        (cond
          ((and (session-replaying-p session) (member kind *drawn-update-kinds* :test #'equal))
           (values))
          ((is "agent_message_chunk")
           (add-stream session (list :message (ref update "messageId"))
                       (block-text (ref update "content"))))
          ((and (is "user_message_chunk") (session-loading-p session))
           (let ((key (list :user (ref update "messageId"))))
             (unless (equal key (session-stream session))
               (add-stream session key "> " 'prompt-attribute))
             (add-stream session key (block-text (ref update "content"))
                         'prompt-attribute)))
          ((is "agent_thought_chunk")
           (add-stream session (list :thought (ref update "messageId"))
                       (block-text (ref update "content"))
                       'dim-attribute))
          ((or (is "tool_call") (is "tool_call_update"))
           (review-tool-update session (update-tool session update :newp (is "tool_call"))))
          ((is "plan")
           (update-plan session (ref-list update "entries")))
          ((is "available_commands_update")
           (setf (session-commands session) (ref-list update "availableCommands")))
          ((is "current_mode_update")
           (setf (session-mode session) (ref update "currentModeId")))
          ((is "config_option_update")
           (setf (session-options session) (ref-list update "configOptions")))))
      (note-session-update session kind update))))

;;; Settings of the session, such as the model

(defun option-values (option)
  "The values of OPTION as a list, also when the agent sends them in groups."
  (loop :for entry :in (ref-list option "options")
        :append (or (ref-list entry "options")
                    (list entry))))

(defun option-value-name (option)
  "The name of the current value of OPTION."
  (let ((value (ref option "currentValue")))
    (one-line (or (ref (find value (option-values option)
                             :key (lambda (entry) (ref entry "value")) :test #'equal)
                       "name")
                  value))))

(defun option-of-category (session category)
  (find category (session-options session)
        :key (lambda (option) (ref option "category")) :test #'equal))

(defun change-option (session option-id value &optional user-chosen)
  "Ask the agent to set OPTION-ID to VALUE. With USER-CHOSEN, remember that
the user picked it (M-x acp-cd carries only these), once the agent confirms it.
SESSION-SETTINGS-PENDING counts this call, so M-x acp-cd can refuse to move
while it is still unanswered."
  (incf (session-settings-pending session))
  (set-option (session-agent session) (session-id session) option-id value
              (lambda (result)
                (decf (session-settings-pending session))
                (when user-chosen
                  (setf (session-chosen-options session)
                        (cons (cons option-id value)
                              (remove option-id (session-chosen-options session)
                                      :key #'car :test #'equal))))
                (when (ref-list result "configOptions")
                  (setf (session-options session) (ref-list result "configOptions")))
                (note-change-result session result))
              (lambda (code message data)
                (decf (session-settings-pending session))
                (funcall (on-error session "The change of settings") code message data))))

;;; Life of a session

(defvar *last-redraw* 0)

(defun call-in-editor (session function)
  "Run FUNCTION in the editor thread, if the conversation still exists."
  (send-event
   (lambda ()
     (when (session-open-p session)
       (handler-case (funcall function)
         (error (condition)
           ;; In the chat, so that a report can include it.
           (ignore-errors
            (add-note session (format nil "Problem in lem-acp: ~A" condition)
                      'error-attribute))))
       (let ((now (/ (get-internal-real-time) internal-time-units-per-second)))
         (when (or (zerop (event-queue-length))
                   (< *redraw-interval* (- now *last-redraw*)))
           (setf *last-redraw* now)
           (redraw-display)))))))

(defun strip-provider-and-comment (name)
  "NAME without its provider (\"X / \") or its comment (\" (...)\"), the
parts of a long model name that are safe to drop before any other
shortening: STATUS-LINE's own narrow-window cut (SHORTEN-MIDDLE) must start
from this, never from the raw name, or it cuts into the part worth keeping
to make room for a provider or a comment it was about to drop anyway."
  (let* ((name (text-of name))
         (slash (search " / " name))
         (name (if slash (subseq name (+ slash 3)) name))
         (comment (search " (" name)))
    (if comment (subseq name 0 comment) name)))

(defun short-name (name)
  "NAME without its provider and its comment, for the modeline. Counted in
columns, not characters: a wide one (for example, in Japanese) counts for
two, the way it actually prints."
  (let ((name (strip-provider-and-comment name)))
    (if (< 24 (string-width name))
        (format nil "~A..." (subseq name 0 (or (wide-index name 21) (length name))))
        name)))

(defun status-text (session &optional width)
  "The status line, cut to WIDTH columns when given. Its parts live in
status.lisp: see STATUS-LINE."
  (status-line session width))

(defun on-error (session what)
  "A function that shows an error answer to WHAT."
  (lambda (code message data)
    (unless (eql code +connection-closed+) ; ON-EXIT tells it better
      (add-note session
                (format nil "~A failed: ~A~@[ (~A)~]"
                        what message
                        (let ((details (or (ref data "details") (ref data "message"))))
                          (and (stringp details) details)))
                'error-attribute)
      (when (eql code +auth-required+)
        (offer-login session)))))

(defun on-exit (session code)
  (unless (get-buffer-windows (session-buffer session))
    (message "~A exited~@[ with code ~D~]" (session-name session) code))
  (end-session session
               (format nil "~A exited~@[ with code ~D~].~{~%    ~A~}"
                       (session-name session) code
                       (mapcar #'visible (last (agent-log (session-agent session)) 5)))
               (if (eql code 0) 'dim-attribute 'error-attribute)))

(defun end-session (session note &optional (attribute 'dim-attribute))
  "Close SESSION and leave everything in its place. The buffer stays, to read it."
  (when (session-open-p session)
    ;; Closed first, because cancelling a question can start something. The agent
    ;; stops later, so that it gets the answers.
    (setf (session-state session) :closed)
    (cancel-questions session)
    (image-session-closed session)
    (style-session-closed session)
    (when (session-agent session)
      (stop-agent (session-agent session)))
    (mark-unfinished-tools session "stopped")
    (finish-markdown-stream session)
    (add-note session note attribute)
    (return-waiting session)))

(defun on-failed-start (session what)
  "Like ON-ERROR; also ends the session, unless the error was an auth-required
with a method the protocol itself can retry (OFFER-LOGIN's button), which
stays open so that pressing it can start over."
  (lambda (code message data)
    (unless (eql code +connection-closed+)
      (funcall (on-error session what) code message data)
      (unless (and (eql code +auth-required+) (usable-auth-methods session))
        (end-session session "The conversation could not start.")))))

(defun directory-label (directory)
  "The last part of DIRECTORY, short enough for a buffer name: what M-x
acp-list also shows as the project."
  (or (first (last (uiop:split-string (string-right-trim "/" directory) :separator "/")))
      directory))

(defun open-session (name command directory &optional (start #'start-new))
  "Start COMMAND and return a session whose buffer is ready to show.
START opens a new conversation or an old one, when the agent is ready."
  (let* ((label (directory-label directory))
         (buffer (make-buffer (unique-buffer-name (format nil "*acp: ~A (~A)*" name label))
                              :enable-undo-p nil
                              :directory directory))
         (session (make-instance 'session :name name :directory directory
                                         :buffer buffer :start start :command command)))
    (handler-case
        (setf (session-agent session)
              (start-agent command
                           :directory directory
                           :dispatch (lambda (function) (call-in-editor session function))
                           :on-notification (lambda (method params)
                                              (on-notification session method params))
                           :on-request (lambda (id method params)
                                         (on-request session id method params))
                           :on-exit (lambda (code) (on-exit session code))))
      (error (condition)
        (delete-buffer buffer)
        (editor-error "~A did not start: ~A" name condition)))
    (set-up-buffer session)
    (add-note session
              (format nil "~A in ~A~:[~;~%~A~]" name directory (too-wide-p directory)
                      *too-wide-legend*))
    (initialize (session-agent session)
                (lambda (result) (on-initialized session result))
                (on-failed-start session "The start"))
    session))

(defun on-initialized (session result)
  (let ((version (ref result "protocolVersion")))
    (cond
      ((eql version +protocol-version+)
       (setf (session-capabilities session) (ref result "agentCapabilities"))
       (setf (session-auth-methods session) (ref-list result "authMethods"))
       (note-agent-info session (ref result "agentInfo"))
       (funcall (session-start session) session))
      (t
       (end-session session
                    (format nil "~A speaks version ~A of the protocol; this program speaks ~A."
                            (session-name session) version +protocol-version+)
                    'error-attribute)))))

(defun start-new (session &optional on-ready-extra)
  "Open a brand new conversation. ON-READY-EXTRA, when given, is called with
SESSION once it is ready, after everything else here: M-x acp-cd uses it to
set the mode and settings the user had chosen again. In that case
ON-READY-EXTRA, not this function, decides when to send what is waiting
(it may be asynchronous, such as CARRY-OVER-SETTINGS, which must answer
before a queued message goes out in the right mode); with no ON-READY-EXTRA
at all, nothing else needs to decide this, so SEND-WAITING runs right away."
  (new-session (session-agent session)
               (session-directory session)
               (lambda (result)
                 (cond ((ref result "sessionId")
                        (setf (session-id session) (ref result "sessionId"))
                        ;; Before the messages that wait, which must use them.
                        (setf (session-options session) (ref-list result "configOptions"))
                        ;; Before the loop below, which must know whether "model" is one
                        ;; of these options or only ever in RESULT's own "models" field.
                        (note-models session (ref result "models"))
                        (loop :for (id . value) :in (rest (assoc (session-name session) *options*
                                                                 :test #'equal))
                              :do (if (equal id "model")
                                      (change-model session value)
                                      (change-option session id value)))
                        (on-ready session result)
                        (if on-ready-extra
                            (funcall on-ready-extra session)
                            (send-waiting session)))
                       (t
                        (end-session session "The agent did not open a conversation."
                                     'error-attribute))))
               (on-failed-start session "The new conversation")
               :extra (image-mcp-servers session)))

(defun on-ready (session result)
  "SESSION is ready: its modes and options, as of this exchange. Does not
send what is waiting: callers that have their own settings to set again
first (M-x acp-cd) must call SEND-WAITING themselves, once that is done,
so that a message queued during the move goes out in the right mode."
  (setf (session-modes session) (ref-list result "modes" "availableModes")
        (session-mode session) (ref result "modes" "currentModeId")
        (session-options session) (ref-list result "configOptions")
        (session-state session) :ready)
  (note-options session)
  (note-models session (ref result "models")))

;;; Old conversations

(defparameter *page* 8
  "Old conversations shown at a time. The numbers of the answers have one digit.")

(defun start-old (session)
  "Let the user choose an old conversation of the project."
  (cond
    ((not (or (ref (session-capabilities session) "loadSession")
              (ref (session-capabilities session) "sessionCapabilities" "resume")))
     (add-note session (format nil "~A cannot open old conversations. This is a new one."
                               (session-name session)))
     (start-new session))
    ((not (ref (session-capabilities session) "sessionCapabilities" "list"))
     (add-note session
               (format nil "~A does not say which old conversations it has. This is a new one."
                               (session-name session)))
     (start-new session))
    (t
     (get-old-sessions session nil '()))))

(defun same-directory-p (session info)
  (let ((directory (ref info "cwd")))
    (or (null directory)
        (equal (real-path directory) (real-path (cwd (session-directory session)))))))

(defparameter *most-pages* 20
  "Pages that are asked for in a row. Some agents never say that they ended.")

(defun get-old-sessions (session next-page found &optional (pages *most-pages*))
  (list-sessions (session-agent session) (session-directory session) next-page
                 (lambda (result)
                   (let ((found (append found
                                        (remove-if-not (lambda (info)
                                                         (same-directory-p session info))
                                                       (ref-list result "sessions"))))
                         (following (ref result "nextCursor")))
                     (cond ((and following (plusp pages) (<= (length found) *page*))
                            (get-old-sessions session following found (1- pages)))
                           (found
                            (ask-which session (newest-first found)
                                       (and (plusp pages) following)))
                           (t
                            (add-note session "There are no old conversations here. This is new.")
                            (start-new session)))))
                 (lambda (code message data)
                   (funcall (on-error session "The list of conversations") code message data)
                   (unless (eql code +connection-closed+)
                     (start-new session)))))

(defun newest-first (sessions)
  (stable-sort (copy-list sessions) #'string>
               :key (lambda (info) (text-of (ref info "updatedAt")))))

(defun local-date (date)
  "DATE, such as 2026-02-01T10:00:00Z, as local date and time. NIL if it is not like that."
  (ignore-errors
   (flet ((number (start end) (parse-integer date :start start :end end)))
     (multiple-value-bind (second minute hour day month year)
         (decode-universal-time
          (encode-universal-time 0 (number 14 16) (number 11 13)
                                 (number 8 10) (number 5 7) (number 0 4)
                                 (if (alexandria:ends-with #\Z date) 0 nil)))
       (declare (ignore second))
       (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D" year month day hour minute)))))

(defun describe-session (info)
  (let ((title (one-line (or (ref info "title") (ref info "sessionId")))))
    (format nil "~@[~A  ~]~A"
            (local-date (ref info "updatedAt"))
            (if (< 60 (length title))
                (format nil "~A..." (subseq title 0 60))
                title))))

(defun ask-which (session sessions next-page)
  (let ((shown (subseq sessions 0 (min *page* (length sessions))))
        (rest (nthcdr *page* sessions)))
    (ask session
         "Which conversation?"
         '()
         (append (loop :for info :in shown
                       :collect (make-option :label (describe-session info) :value info))
                 (when (or rest next-page)
                   (list (make-option :label "Older" :value :older))))
         (lambda (value)
           (cond ((eq value :older)
                  (if (or (nthcdr *page* rest) (null next-page))
                      (ask-which session rest next-page)
                      (get-old-sessions session next-page rest)))
                 (value
                  (open-old session (ref value "sessionId")))
                 (t
                  (when (session-open-p session)
                    (start-new session)))))
         :one-per-line t)))

(defun open-old (session id)
  (let ((loadp (ref (session-capabilities session) "loadSession")))
    ;; Known before the answer: the old messages come first, with this id.
    (setf (session-id session) id
          (session-loading-p session) loadp)
    (flet ((done ()
             (setf (session-loading-p session) nil)
             (mark-unfinished-tools session "stopped")))
      (funcall (if loadp #'load-session #'resume-session)
               (session-agent session) id (session-directory session)
               (lambda (result)
                 (done)
                 (add-note session (if loadp
                                       "The conversation continues here."
                                       "The agent remembers the conversation, but cannot show it."))
                 (on-ready session result)
                 (send-waiting session))
               (lambda (code message data)
                 (done)
                 (funcall (on-error session "Opening the conversation") code message data)
                 (unless (eql code +connection-closed+)
                   (setf (session-id session) nil)
                   (start-new session)))
               :extra (image-mcp-servers session)))))

;;; Turns

(defun send-prompt (session text &optional blocks)
  "Send TEXT, and BLOCKS of extra context, as one message, now or when the
agent is free. :READY is not enough on its own while SESSION-CARRYING-P:
M-x acp-cd's own CARRY-OVER-SETTINGS is still setting a mode or a setting
the user had chosen again, and sending now could go out in whatever the
agent's own default is instead -- CARRY-OVER-SETTINGS is also the only
caller that ever empties SESSION-WAITING again, once it is done. An
ordinary M-x acp-set-mode or M-x acp-set-option also raises
SESSION-SETTINGS-PENDING (so M-x acp-cd still refuses to move while either
is still unanswered), but neither empties SESSION-WAITING on its own, so
checking that counter here, instead of SESSION-CARRYING-P, would queue a
message forever after a plain setting change with nothing left to send it."
  (ecase (session-state session)
    (:closed (editor-error "This conversation has ended"))
    ((:starting :working)
     (alexandria:appendf (session-waiting session) (list (cons text blocks)))
     (message "Waiting for ~A: ~A" (session-name session)
              (text-of (one-line text))))
    (:ready
     (if (session-carrying-p session)
         (alexandria:appendf (session-waiting session) (list (cons text blocks)))
         (send-now session text blocks)))))

(defun send-waiting (session)
  (when (and (session-waiting session) (eq :ready (session-state session)))
    (destructuring-bind (text . blocks) (pop (session-waiting session))
      (send-now session text blocks))))

(defun return-waiting (session)
  "Put the messages that were not sent back where the user writes."
  (when (session-waiting session)
    (let ((texts (append (mapcar #'car (session-waiting session))
                         (unless (string= "" (input-string session))
                           (list (input-string session)))))
          (blocks (mapcan (lambda (entry) (copy-list (cdr entry)))
                          (session-waiting session))))
      (setf (session-waiting session) '())
      (when blocks
        (alexandria:appendf (session-draft-blocks session) blocks)
        (add-note session "The selected text goes with your next message. C-c C-c drops it."))
      (set-input session (format nil "~{~A~^~%~}" texts)))))

(defun send-now (session text blocks)
  (setf (session-state session) :working
        (session-cancelled-p session) nil
        (session-muted-p session) nil
        (session-plan session) nil
        ;; A turn that sends no plan of its own must not keep showing an
        ;; earlier, unrelated one: cleared here, at the start, not left
        ;; for UPDATE-PLAN to overwrite only if this turn happens to call
        ;; it.
        (session-plan-entries session) nil
        ;; A resumed conversation's old messages arrive straight through
        ;; ON-NOTIFICATION, never through here, so this never runs while
        ;; SESSION-LOADING-P is true: they keep SESSION-TURN-TIME's
        ;; initial NIL, and so no time at all (style.lisp).
        (session-turn-time session) (get-universal-time)
        ;; Each new turn restarts the working animation's own cycle.
        (session-animation-frame session) 0)
  ;; A new turn's own tokens are not known yet: the last one's must not say
  ;; otherwise while this one works, or linger if this one sends none.
  (forget-status session :turn-tokens)
  (ensure-working-timer)
  (finish-markdown-stream session)
  ;; The '@' mentions of TEXT are read again here, not kept from when the message was
  ;; typed: one that waited its turn, or came back after the user cancelled, must
  ;; reflect what TEXT reads now, including a mention the user has since deleted.
  (let* ((blocks (append (mention-blocks session text) blocks))
         (point (session-output-point session))
         (turn (incf (session-turn session)))
         (*current-speaker* :user))
    (blank-line-at point)
    (open-segment session point :user)
    (with-point ((start point :right-inserting))
      (put point (format nil "> ~A" text) 'prompt-attribute)
      (dolist (block blocks)
        (put point (format nil "~%  [~A]" (or (ref block "resource" "uri")
                                              (ref block "uri")
                                              "with the selected text"))
             'dim-attribute))
      (add-item session :user (copy-point start :right-inserting) (copy-point point :right-inserting)))
    (setf (session-stream session) :user)
    (prompt (session-agent session)
            (session-id session)
            (cons (object "type" "text" "text" text) blocks)
            (lambda (result)
              (note-turn-usage session turn (ref result "usage"))
              (on-turn-end session turn (ref result "stopReason")))
            (lambda (code message data)
              (when (= turn (session-turn session))
                (return-waiting session)
                (on-turn-end session turn nil)
                (funcall (on-error session "The message") code message data))))))

(defun on-turn-end (session turn reason)
  ;; The answer to a turn that the user abandoned comes late, or never.
  (when (= (1+ turn) (session-turn session))
    (setf (session-muted-p session) nil))
  (when (= turn (session-turn session))
    (finish-markdown-stream session)
    (when (eq :working (session-state session))
      (setf (session-state session) :ready
            (session-cancelled-p session) nil))
    (cancel-questions session)
    (unless (equal reason "end_turn")
      (mark-unfinished-tools session "stopped"))
    (let ((note (cond ((equal reason "cancelled") "Stopped.")
                      ((equal reason "refusal") "The agent refused to continue.")
                      ((equal reason "max_tokens") "Stopped: the answer reached its size limit.")
                      ((equal reason "max_turn_requests") "Stopped: too many steps in one turn."))))
      (when note
        (add-note session note)))
    ;; A null REASON means the agent died or the message failed: ON-EXIT says so.
    (unless (or (session-waiting session)
                (get-buffer-windows (session-buffer session))
                (null reason))
      (message "~A finished" (session-name session)))
    (send-waiting session)))

(defun cancel-turn (session)
  "Ask the agent to stop. The second time, stop waiting for it."
  ;; First: whichever branch below runs, or none of them (an early error, or
  ;; nothing to do), a running evaluation must still be asked to stop.
  (image-stop-all session "Stopped: the agent was asked to stop.")
  (when (and (session-draft-blocks session) (eq :ready (session-state session)))
    (setf (session-draft-blocks session) '())
    (add-note session "The selected text will not be sent.")
    (return-from cancel-turn))
  (when (member (session-state session) '(:ready :closed))
    (editor-error "~A is not working" (session-name session)))
  (return-waiting session)
  (cond ((eq :starting (session-state session))
         (if (session-questions session)
             (cancel-questions session)
             (end-session session "You stopped it before it was ready.")))
        ((session-cancelled-p session)
         (incf (session-turn session))
         (cancel-questions session)
         (mark-unfinished-tools session "stopped")
         (add-note session (format nil "~A did not say that it stopped. It may still be working."
                                   (session-name session)))
         (setf (session-cancelled-p session) nil
               (session-muted-p session) t
               (session-state session) :ready)
         ;; SEND-NOW clears MUTED-P when a new message is sent, and ON-TURN-END
         ;; can too, on a late answer to the old turn: either would otherwise
         ;; let "always" quietly survive being muted.
         (image-clear-approval session))
        (t
         (setf (session-cancelled-p session) t)
         (cancel (session-agent session) (session-id session))
         (cancel-questions session))))

(defun close-session (session)
  (when (session-open-p session)
    (setf (session-state session) :closed)
    (image-session-closed session)
    (style-session-closed session)
    (when (session-agent session)
      (stop-agent (session-agent session)))))
