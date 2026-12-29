;;;; One conversation: its buffer, and what happens when the agent speaks.
;;;;
;;;; The buffer is read-only text (what was said), then the prompt, then what the
;;;; user is typing. Everything new goes in at OUTPUT-POINT, above the prompt, so
;;;; typing while the agent works is safe. All of this runs in the editor thread.

(in-package :lem-acp)

(defparameter *tool-lines* 6
  "Lines of a tool call shown before the rest is folded.")

(defparameter *redraw-interval* 0.1
  "Seconds between redraws while a lot of text is arriving.")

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
         :documentation "The area of the plan in this turn.")
   (questions :initform '() :accessor session-questions
              :documentation "Questions without an answer, oldest first.")
   (modes :initform '() :accessor session-modes)
   (mode :initform nil :accessor session-mode)
   (commands :initform '() :accessor session-commands)
   (embedded-context-p :initform nil :accessor session-embedded-context-p)
   (roots :initform '() :accessor session-roots
          :documentation "Directories outside the project that the user allowed.")
   (history :initform (lem/common/history:make-history) :reader session-history)))

(defun buffer-session (&optional (buffer (current-buffer)))
  (buffer-value buffer 'session))

(defun current-session ()
  (or (buffer-session)
      (editor-error "This is not a conversation with an agent")))

(defun session-open-p (session)
  (not (eq :closed (session-state session))))

;;; Writing in the buffer

(defun put (point text &optional attribute)
  "Insert read-only TEXT at POINT."
  (let ((*inhibit-read-only* t))
    (if attribute
        (insert-string point text :attribute attribute :read-only t)
        (insert-string point text :read-only t))))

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
  start end draw)

(defun add-area (session draw)
  "Add an area in its own lines. DRAW is a function that writes at a point."
  (let ((point (session-output-point session)))
    (if (eq :area (session-stream session))
        (fresh-line-at point)
        (blank-line-at point))
    (setf (session-stream session) :area)
    (let ((start (copy-point point :right-inserting)))
      (funcall draw point)
      (make-area :start start
                   :end (copy-point point :right-inserting)
                   :draw draw))))

(defun redraw-area (area)
  (let ((*inhibit-read-only* t)
        (start (area-start area))
        (end (area-end area)))
    (delete-between-points start end)
    ;; A newline always separates two areas, so no other point is here.
    (with-point ((point start :left-inserting))
      (funcall (area-draw area) point)
      (move-point end point))))

(defun add-stream (session key text &optional attribute)
  "Add TEXT to the message KEY, or start that message."
  (let ((point (session-output-point session)))
    (unless (equal key (session-stream session))
      (blank-line-at point)
      (setf (session-stream session) key))
    (put point text attribute)))

(defun add-note (session text &optional (attribute 'dim-attribute))
  "Add a message from the editor itself."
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
    (buffer-end (buffer-point buffer))))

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
  (open-p nil))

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
      (cons (format nil "~{~A~^ ~}" command)))))

(defun content-lines (content)
  (let ((type (ref content "type")))
    (cond ((equal type "diff")
           (cons (cons (ref content "path") 'title-attribute)
                 (diff-lines (ref content "oldText") (ref content "newText"))))
          ((equal type "content")
           (let ((block (ref content "content")))
             (if (equal "text" (ref block "type"))
                 (mapcar #'list (lines (ref block "text")))
                 (list (cons (format nil "[~A]" (ref block "type")) 'dim-attribute))))))))

(defun tool-lines (tool)
  "What a tool call does, as a list of (text . attribute)."
  (let* ((command (tool-command tool))
         (content (tool-ref tool "content"))
         (lines (append
                 (when command
                   (loop :for line :in (lines command)
                         :for prefix := "$ " :then "  "
                         :collect (cons (concatenate 'string prefix line) 'title-attribute)))
                 (loop :for location :in (tool-ref tool "locations")
                       :for path := (ref location "path")
                       :unless (find path content :key (lambda (content) (ref content "path"))
                                                  :test #'equal)
                       :collect (cons (format nil "~A~@[:~D~]" path (ref location "line"))
                                      'dim-attribute))
                 (mapcan #'content-lines content))))
    (or lines
        (let ((input (tool-ref tool "rawInput")))
          (when (and (hash-table-p input) (plusp (hash-table-count input)))
            (list (cons (to-json input) 'dim-attribute)))))))

(defun put-lines (point lines)
  (loop :for (text . attribute) :in lines
        :do (put point (string #\Newline))
            (put point (format nil "    ~A" text) attribute)))

(defun put-button (point text attribute callback)
  (let ((*inhibit-read-only* t))
    (lem/button:insert-button point text callback :attribute attribute)))

(defun draw-tool (tool point)
  (let* ((status (or (tool-ref tool "status") "pending"))
         ;; A pending tool that needs permission is described in the question.
         (lines (unless (equal status "pending") (tool-lines tool)))
         (hidden (- (length lines) *tool-lines*)))
    (put point (format nil "[~A] " (cond ((equal status "in_progress") "running")
                                         ((equal status "completed") "done")
                                         (t status)))
         (if (equal status "failed") 'error-attribute 'dim-attribute))
    (put point (one-line (or (tool-ref tool "title") (tool-ref tool "kind") "tool"))
         'title-attribute)
    (put-lines point (if (or (tool-open-p tool) (<= hidden 1))
                         lines
                         (subseq lines 0 *tool-lines*)))
    (when (< 1 hidden)
      (put point (format nil "~%    "))
      (put-button point
                  (if (tool-open-p tool) "[show less]" (format nil "[~D more lines]" hidden))
                  'dim-attribute
                  (lambda ()
                    (setf (tool-open-p tool) (not (tool-open-p tool)))
                    (redraw-area (tool-area tool)))))))

(defun update-tool (session update)
  "Create or change the tool call that UPDATE names, and return it."
  (let* ((id (ref update "toolCallId"))
         (tool (gethash id (session-tools session))))
    (cond (tool
           (merge-fields tool update)
           (redraw-area (tool-area tool)))
          (t
           (setf tool (make-tool)
                 (gethash id (session-tools session)) tool)
           (merge-fields tool update)
           (setf (tool-area tool)
                 (add-area session (lambda (point) (draw-tool tool point))))))
    tool))

(defun mark-unfinished-tools (session status)
  "The protocol sends no news of tools that were stopped, so mark them here."
  (loop :for tool :being :each :hash-value :of (session-tools session)
        :when (member (or (tool-ref tool "status") "pending") '("pending" "in_progress")
                      :test #'equal)
        :do (setf (gethash "status" (tool-fields tool)) status)
            (redraw-area (tool-area tool))))

;;; Questions

(defstruct question
  title lines options callback area
  (answer nil))

(defstruct option
  label value)

(defun draw-question (session question point)
  (put point (format nil "? ~A" (question-title question)) 'question-attribute)
  (put-lines point (question-lines question))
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
                (put point "   "))))

(defun ask (session title lines options callback)
  "Ask the user something. CALLBACK gets the value of the option, or NIL if cancelled."
  (let ((question (make-question :title title :lines lines
                                 :options options :callback callback)))
    (setf (question-area question)
          (add-area session (lambda (point) (draw-question session question point))))
    (alexandria:appendf (session-questions session) (list question))
    ;; On the screen, the message would cover the question.
    (unless (get-buffer-windows (session-buffer session))
      (message "~A asks: ~A" (session-name session) title))))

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

(defun ask-permission (session id params)
  (let* ((tool (update-tool session (ref params "toolCall")))
         (agent (session-agent session)))
    (ask session
         (format nil "Allow this~@[ (~A)~]? ~A"
                 (tool-ref tool "kind")
                 (one-line (tool-ref tool "title")))
         ;; Everything, never folded: this is what the user is agreeing to.
         (tool-lines tool)
         (loop :for option :in (ref params "options")
               :collect (make-option :label (one-line (ref option "name"))
                                     :value (ref option "optionId")))
         (lambda (value)
           (respond agent id
                    (object "outcome"
                            (if value
                                (object "outcome" "selected" "optionId" value)
                                (object "outcome" "cancelled"))))))))

(defun call-with-file-access (session id action path function)
  "Call FUNCTION with the real path if the agent may do ACTION, :READ or :WRITE, on PATH."
  (let* ((agent (session-agent session))
         (real (real-path path))
         (protectedp (and real (eq action :write) (protected-p real))))
    (labels ((run ()
               (handler-case (respond agent id (funcall function real))
                 (error (condition)
                   (respond-error agent id +internal-error+ (princ-to-string condition)))))
             (refuse ()
               (respond-error agent id +internal-error+ "The user did not allow it")))
      (cond
        ((null real)
         (respond-error agent id +invalid-params+ "The path must be absolute, without '..'"))
        ((and (not protectedp)
              (some (lambda (root) (inside-p real root))
                    (cons (session-directory session) (session-roots session))))
         (run))
        (t
         (ask session
              (format nil "Let ~A ~(~A~) this file? ~:[It is outside the project~;It can run commands or change permissions~]"
                      (session-name session) action protectedp)
              (list (cons real 'title-attribute))
              (append (list (make-option :label "Allow once" :value :once))
                      (unless protectedp
                        (list (make-option :label (format nil "Allow all of ~A in this session"
                                                          (parent-of real))
                                           :value :directory)))
                      (list (make-option :label "Reject" :value :reject)))
              (lambda (value)
                (case value
                  (:once (run))
                  (:directory (push (parent-of real) (session-roots session))
                   (run))
                  (t (refuse))))))))))

(defun on-request (session id method params)
  (cond
    ((equal method "session/request_permission")
     (ask-permission session id params))
    ((equal method "fs/read_text_file")
     (call-with-file-access
      session id :read (ref params "path")
      (lambda (path)
        (object "content" (read-text path (ref params "line") (ref params "limit"))))))
    ((equal method "fs/write_text_file")
     (call-with-file-access
      session id :write (ref params "path")
      (lambda (path)
        (write-text path (ref params "content"))
        (object))))
    (t
     (respond-error (session-agent session) id +method-not-found+
                    (format nil "Not supported: ~A" method)))))

;;; Notifications from the agent

(defun block-text (block)
  (let ((type (ref block "type")))
    (cond ((equal type "text") (ref block "text"))
          ((equal type "resource_link") (format nil "[~A]" (ref block "uri")))
          (t (format nil "[~A]" type)))))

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
  (let ((draw (lambda (point) (draw-plan entries point))))
    (cond ((session-plan session)
           (setf (area-draw (session-plan session)) draw)
           (redraw-area (session-plan session)))
          (t
           (setf (session-plan session) (add-area session draw))))))

(defun on-notification (session method params)
  (when (equal method "session/update")
    (let* ((update (ref params "update"))
           (kind (ref update "sessionUpdate")))
      (flet ((is (name) (equal kind name)))
        (cond
          ((is "agent_message_chunk")
           (add-stream session (list :message (ref update "messageId"))
                       (or (block-text (ref update "content")) "")))
          ((is "agent_thought_chunk")
           (add-stream session (list :thought (ref update "messageId"))
                       (or (block-text (ref update "content")) "")
                       'dim-attribute))
          ((or (is "tool_call") (is "tool_call_update"))
           (update-tool session update))
          ((is "plan")
           (update-plan session (ref update "entries")))
          ((is "available_commands_update")
           (setf (session-commands session) (ref update "availableCommands")))
          ((is "current_mode_update")
           (setf (session-mode session) (ref update "currentModeId"))))))))

;;; Life of a session

(defvar *last-redraw* 0)

(defun call-in-editor (session function)
  "Run FUNCTION in the editor thread, if the conversation still exists."
  (send-event
   (lambda ()
     (when (session-open-p session)
       (handler-case (funcall function)
         (error (condition)
           (message "lem-acp: ~A" condition)))
       (let ((now (/ (get-internal-real-time) internal-time-units-per-second)))
         (when (or (zerop (event-queue-length))
                   (< *redraw-interval* (- now *last-redraw*)))
           (setf *last-redraw* now)
           (redraw-display)))))))

(defun status-text (session)
  (format nil " ~@[~A, ~]~A "
          (let ((mode (find (session-mode session) (session-modes session)
                            :key (lambda (mode) (ref mode "id")) :test #'equal)))
            (ref mode "name"))
          (cond ((session-questions session) "needs an answer")
                (t (string-downcase (session-state session))))))

(defun on-error (session what)
  "A function that shows an error answer to WHAT."
  (lambda (code message data)
    (unless (eql code +connection-closed+) ; ON-EXIT tells it better
      (add-note session
                (format nil "~A failed: ~A~@[ (~A)~]~@[~%~A~]"
                        what message
                        (let ((details (or (ref data "details") (ref data "message"))))
                          (and (stringp details) details))
                        (when (eql code +auth-required+)
                          (format nil "Log in with the agent's own program in a terminal, then start it again.")))
                'error-attribute))))

(defun on-exit (session code)
  (cancel-questions session)
  (mark-unfinished-tools session "stopped")
  (add-note session
            (format nil "~A exited~@[ with code ~D~].~{~%    ~A~}"
                    (session-name session) code
                    (last (agent-log (session-agent session)) 5))
            (if (eql code 0) 'dim-attribute 'error-attribute))
  (setf (session-state session) :closed))

(defun open-session (name command directory)
  "Start COMMAND and return a session whose buffer is ready to show."
  (let* ((buffer (make-buffer (unique-buffer-name (format nil "*acp: ~A*" name))
                              :enable-undo-p nil
                              :directory directory))
         (session (make-instance 'session :name name :directory directory :buffer buffer)))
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
    (add-note session (format nil "~A in ~A" name directory))
    (initialize (session-agent session)
                (lambda (result) (on-initialized session result))
                (on-error session "The start"))
    session))

(defun on-initialized (session result)
  (let ((version (ref result "protocolVersion")))
    (cond
      ((eql version +protocol-version+)
       (setf (session-embedded-context-p session)
             (ref result "agentCapabilities" "promptCapabilities" "embeddedContext"))
       (new-session (session-agent session)
                    (session-directory session)
                    (lambda (result) (on-ready session result))
                    (on-error session "The new session")))
      (t
       (add-note session
                 (format nil "~A speaks version ~A of the protocol; this program speaks version ~A."
                         (session-name session) version +protocol-version+)
                 'error-attribute)
       (stop-agent (session-agent session))))))

(defun on-ready (session result)
  (setf (session-id session) (ref result "sessionId")
        (session-modes session) (ref result "modes" "availableModes")
        (session-mode session) (ref result "modes" "currentModeId")
        (session-state session) :ready))

(defun send-prompt (session text &optional blocks)
  "Send TEXT, and BLOCKS of extra context, as one message."
  (ecase (session-state session)
    (:starting (editor-error "~A is still starting" (session-name session)))
    (:working (editor-error "~A is still working. C-c C-c stops it" (session-name session)))
    (:closed (editor-error "This conversation has ended"))
    (:ready
     (setf (session-state session) :working
           (session-plan session) nil)
     (let ((point (session-output-point session)))
       (blank-line-at point)
       (put point (format nil "> ~A" text) 'prompt-attribute)
       (dolist (block blocks)
         (put point (format nil "~%  [~A]" (or (ref block "resource" "uri") "with the selected text"))
              'dim-attribute))
       (setf (session-stream session) :user))
     (prompt (session-agent session)
             (session-id session)
             (cons (object "type" "text" "text" text) blocks)
             (lambda (result) (on-turn-end session (ref result "stopReason")))
             (let ((show (on-error session "The message")))
               (lambda (code message data)
                 (on-turn-end session nil)
                 (funcall show code message data)))))))

(defun on-turn-end (session reason)
  (when (eq :working (session-state session))
    (setf (session-state session) :ready))
  (cancel-questions session)
  (unless (equal reason "end_turn")
    (mark-unfinished-tools session "stopped"))
  (let ((note (cond ((equal reason "cancelled") "Stopped.")
                    ((equal reason "refusal") "The agent refused to continue.")
                    ((equal reason "max_tokens") "Stopped: the answer reached its size limit.")
                    ((equal reason "max_turn_requests") "Stopped: too many steps in one turn."))))
    (when note
      (add-note session note))))

(defun cancel-turn (session)
  (unless (eq :working (session-state session))
    (editor-error "~A is not working" (session-name session)))
  (cancel (session-agent session) (session-id session))
  (cancel-questions session))

(defun close-session (session)
  (when (session-open-p session)
    (setf (session-state session) :closed)
    (when (session-agent session)
      (stop-agent (session-agent session)))))
