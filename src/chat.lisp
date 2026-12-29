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
   (options :initform '() :accessor session-options
            :documentation "Settings that the agent offers, such as the model.")
   (usage :initform nil :accessor session-usage
          :documentation "Percentage of the context window in use.")
   (turn :initform 0 :accessor session-turn
         :documentation "Number of the current turn, to know a late answer.")
   (cancelled-p :initform nil :accessor session-cancelled-p
                :documentation "True after asking the agent to stop this turn.")
   (waiting :initform '() :accessor session-waiting
            :documentation "Messages to send later, oldest first: (text . blocks).")
   (loading-p :initform nil :accessor session-loading-p
              :documentation "True while the agent repeats an old conversation.")
   (capabilities :initform nil :accessor session-capabilities)
   (start :initarg :start :reader session-start
          :documentation "Called with the session when the agent is ready to open one.")
   (commands :initform '() :accessor session-commands)
   (roots :initform '() :accessor session-roots
          :documentation "Directories outside the project that the user allowed.")
   (history :initform (lem/common/history:make-history) :reader session-history)))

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
  (handler-case (describe-tool tool)
    ;; Not in the shape that the protocol says: show it as it came.
    (error () (list (cons (to-json (tool-fields tool)) 'dim-attribute)))))

(defun describe-tool (tool)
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
                 (loop :for part :in content :append (content-lines part)))))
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
           (redraw-area (tool-area tool))
           (dolist (question (session-questions session))
             (when (eq tool (question-tool question))
               (redraw-area (question-area question)))))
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
  "TITLE and LINES are functions: an agent may ask first and give the details later."
  title lines options callback area tool one-per-line
  (answer nil))

(defstruct option
  label value)

(defun draw-question (session question point)
  (put point (format nil "? ~A" (funcall (question-title question))) 'question-attribute)
  (put-lines point (funcall (question-lines question)))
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
                (put point (if (question-one-per-line question)
                               (format nil "~%    ")
                               "   ")))))

(defun ask (session title lines options callback &key tool one-per-line)
  "Ask the user something. CALLBACK gets the value of the option, or NIL if cancelled.
TITLE and LINES can be functions. The question is drawn again when TOOL changes."
  (let ((question (make-question :title (if (functionp title) title (constantly title))
                                 :lines (if (functionp lines) lines (constantly lines))
                                 :tool tool :one-per-line one-per-line
                                 :options options :callback callback)))
    (setf (question-area question)
          (add-area session (lambda (point) (draw-question session question point))))
    (alexandria:appendf (session-questions session) (list question))
    ;; On the screen, the message would cover the question.
    (unless (get-buffer-windows (session-buffer session))
      (message "~A asks: ~A" (session-name session)
               (funcall (question-title question))))))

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
         (agent (session-agent session))
         (options (loop :for option :in (ref params "options")
                        :collect (make-option :label (one-line (ref option "name"))
                                              :value (ref option "optionId")))))
    (flet ((reply (value)
             (respond agent id
                      (object "outcome"
                              (if value
                                  (object "outcome" "selected" "optionId" value)
                                  (object "outcome" "cancelled"))))))
      (if options
          (ask session
               (lambda ()
                 (format nil "Allow this~@[ (~A)~]? ~A"
                         (tool-ref tool "kind")
                         (one-line (tool-ref tool "title"))))
               ;; Everything, never folded: this is what the user is agreeing to.
               (lambda () (tool-lines tool))
               options
               #'reply
               :tool tool)
          (reply nil)))))

(defun call-with-file-access (session id action path function)
  "Call FUNCTION with the real path if the agent may do ACTION, :READ or :WRITE, on PATH."
  (let* ((agent (session-agent session))
         (real (real-path path))
         (protectedp (and real (eq action :write) (protected-p real))))
    (labels ((run ()
               (handler-case (respond agent id (funcall function real))
                 (file-does-not-exist ()
                   (respond-error agent id +resource-not-found+
                                  (format nil "File not found: ~A" real)))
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
              (format nil "Let ~A ~(~A~) this file? ~A"
                      (session-name session) action
                      (if protectedp
                          "It can run commands or change permissions"
                          "It is outside the project"))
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
  "Do what the agent asks. It always gets an answer, because it waits for one."
  (handler-case (do-request session id method params)
    (error (condition)
      (respond-error (session-agent session) id +internal-error+
                     (princ-to-string condition)))))

(defun do-request (session id method params)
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

(defun for-this-session-p (session params)
  "False for the news of a sub-agent, which has its own session."
  (or (null (session-id session))
      (null (ref params "sessionId"))
      (equal (session-id session) (ref params "sessionId"))))

(defun on-notification (session method params)
  (when (and (equal method "session/update")
             (for-this-session-p session params))
    (let* ((update (ref params "update"))
           (kind (ref update "sessionUpdate")))
      (flet ((is (name) (equal kind name)))
        (cond
          ((is "agent_message_chunk")
           (add-stream session (list :message (ref update "messageId"))
                       (or (block-text (ref update "content")) "")))
          ((and (is "user_message_chunk") (session-loading-p session))
           (let ((key (list :user (ref update "messageId"))))
             (unless (equal key (session-stream session))
               (add-stream session key "> " 'prompt-attribute))
             (add-stream session key (or (block-text (ref update "content")) "")
                         'prompt-attribute)))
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
           (setf (session-mode session) (ref update "currentModeId")))
          ((is "config_option_update")
           (setf (session-options session) (ref update "configOptions")))
          ((is "usage_update")
           (let ((used (ref update "used")) (size (ref update "size")))
             (when (and (realp used) (realp size) (plusp size))
               (setf (session-usage session) (round (* 100 used) size))))))))))

;;; Settings of the session, such as the model

(defun option-values (option)
  "The values of OPTION as a list, also when the agent sends them in groups."
  (loop :for entry :in (ref option "options")
        :append (if (ref entry "options")
                    (ref entry "options")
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

(defun change-option (session option-id value)
  (set-option (session-agent session) (session-id session) option-id value
              (lambda (result)
                (when (ref result "configOptions")
                  (setf (session-options session) (ref result "configOptions"))))
              (on-error session "The change of settings")))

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

(defun current-mode-name (session)
  (let ((option (option-of-category session "mode")))
    (if option
        (option-value-name option)
        (ref (find (session-mode session) (session-modes session)
                   :key (lambda (mode) (ref mode "id")) :test #'equal)
             "name"))))

(defun short-name (name)
  "NAME without its provider and its comment, for the modeline."
  (let* ((name (text-of name))
         (slash (search " / " name))
         (name (if slash (subseq name (+ slash 3)) name))
         (comment (search " (" name))
         (name (if comment (subseq name 0 comment) name)))
    (if (< 24 (length name))
        (format nil "~A..." (subseq name 0 21))
        name)))

(defun status-text (session)
  "The state goes first: the end of a long modeline is not visible."
  (let ((mode (current-mode-name session))
        (model (option-of-category session "model")))
    (format nil " ~A~@[, ~D waiting~]~@[, ~A~]~@[, ~A~]~@[, ~D% full~] "
            (cond ((session-questions session) "needs an answer")
                  ((session-cancelled-p session) "stopping")
                  (t (string-downcase (session-state session))))
            (and (session-waiting session) (length (session-waiting session)))
            (and mode (short-name mode))
            (and model (short-name (option-value-name model)))
            (session-usage session))))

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
                          "If you are not logged in, do it with the agent's own program in a terminal."))
                'error-attribute))))

(defun on-exit (session code)
  (cancel-questions session)
  (mark-unfinished-tools session "stopped")
  (add-note session
            (format nil "~A exited~@[ with code ~D~].~{~%    ~A~}"
                    (session-name session) code
                    (last (agent-log (session-agent session)) 5))
            (if (eql code 0) 'dim-attribute 'error-attribute))
  (return-waiting session)
  (setf (session-state session) :closed))

(defun open-session (name command directory &optional (start #'start-new))
  "Start COMMAND and return a session whose buffer is ready to show.
START opens a new conversation or an old one, when the agent is ready."
  (let* ((buffer (make-buffer (unique-buffer-name (format nil "*acp: ~A*" name))
                              :enable-undo-p nil
                              :directory directory))
         (session (make-instance 'session :name name :directory directory
                                         :buffer buffer :start start)))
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
       (setf (session-capabilities session) (ref result "agentCapabilities"))
       (funcall (session-start session) session))
      (t
       (add-note session
                 (format nil "~A speaks version ~A of the protocol; this program speaks version ~A."
                         (session-name session) version +protocol-version+)
                 'error-attribute)
       (stop-agent (session-agent session))))))

(defun start-new (session)
  (new-session (session-agent session)
               (session-directory session)
               (lambda (result)
                 (setf (session-id session) (ref result "sessionId"))
                 (on-ready session result)
                 (loop :for (id . value) :in (rest (assoc (session-name session) *options*
                                                          :test #'equal))
                       :do (change-option session id value)))
               (on-error session "The new conversation")))

(defun on-ready (session result)
  (setf (session-modes session) (ref result "modes" "availableModes")
        (session-mode session) (ref result "modes" "currentModeId")
        (session-options session) (ref result "configOptions")
        (session-state session) :ready)
  (send-waiting session))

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
     (add-note session (format nil "~A does not say which old conversations it has. This is a new one."
                               (session-name session)))
     (start-new session))
    (t
     (get-old-sessions session nil '()))))

(defun same-directory-p (session info)
  (let ((directory (ref info "cwd")))
    (or (null directory)
        (equal (real-path directory) (real-path (cwd (session-directory session)))))))

(defun get-old-sessions (session next-page found)
  (list-sessions (session-agent session) (session-directory session) next-page
                 (lambda (result)
                   (let ((found (append found
                                        (remove-if-not (lambda (info)
                                                         (same-directory-p session info))
                                                       (ref result "sessions"))))
                         (following (ref result "nextCursor")))
                     (cond ((and following (not (equal following next-page)) (<= (length found) *page*))
                            (get-old-sessions session following found))
                           (found
                            (ask-which session (newest-first found) following))
                           (t
                            (add-note session "There are no old conversations here. This is a new one.")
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
                 (on-ready session result))
               (lambda (code message data)
                 (done)
                 (funcall (on-error session "Opening the conversation") code message data)
                 (unless (eql code +connection-closed+)
                   (setf (session-id session) nil)
                   (start-new session)))))))

;;; Turns

(defun send-prompt (session text &optional blocks)
  "Send TEXT, and BLOCKS of extra context, as one message, now or when the agent is free."
  (ecase (session-state session)
    (:closed (editor-error "This conversation has ended"))
    ((:starting :working)
     (alexandria:appendf (session-waiting session) (list (cons text blocks))))
    (:ready
     (send-now session text blocks))))

(defun send-waiting (session)
  (when (and (session-waiting session) (eq :ready (session-state session)))
    (destructuring-bind (text . blocks) (pop (session-waiting session))
      (send-now session text blocks))))

(defun return-waiting (session)
  "Put the messages that were not sent back where the user writes."
  (when (session-waiting session)
    (let ((texts (append (mapcar #'car (session-waiting session))
                         (unless (string= "" (input-string session))
                           (list (input-string session))))))
      (setf (session-waiting session) '())
      (set-input session (format nil "~{~A~^~%~}" texts)))))

(defun send-now (session text blocks)
  (setf (session-state session) :working
        (session-cancelled-p session) nil
        (session-plan session) nil)
  (let ((point (session-output-point session))
        (turn (incf (session-turn session))))
    (blank-line-at point)
    (put point (format nil "> ~A" text) 'prompt-attribute)
    (dolist (block blocks)
      (put point (format nil "~%  [~A]" (or (ref block "resource" "uri") "with the selected text"))
           'dim-attribute))
    (setf (session-stream session) :user)
    (prompt (session-agent session)
            (session-id session)
            (cons (object "type" "text" "text" text) blocks)
            (lambda (result) (on-turn-end session turn (ref result "stopReason")))
            (lambda (code message data)
              (when (= turn (session-turn session))
                (return-waiting session)
                (on-turn-end session turn nil)
                (funcall (on-error session "The message") code message data))))))

(defun on-turn-end (session turn reason)
  ;; The answer to a turn that the user abandoned comes late, or never.
  (when (= turn (session-turn session))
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
    (unless (or (session-waiting session)
                (get-buffer-windows (session-buffer session)))
      (message "~A finished" (session-name session)))
    (send-waiting session)))

(defun cancel-turn (session)
  "Ask the agent to stop. The second time, stop waiting for it."
  (unless (eq :working (session-state session))
    (editor-error "~A is not working" (session-name session)))
  (return-waiting session)
  (cond ((session-cancelled-p session)
         (incf (session-turn session))
         (cancel-questions session)
         (mark-unfinished-tools session "stopped")
         (add-note session (format nil "~A did not confirm that it stopped. It may still be working."
                                   (session-name session)))
         (setf (session-cancelled-p session) nil
               (session-state session) :ready))
        (t
         (setf (session-cancelled-p session) t)
         (cancel (session-agent session) (session-id session))
         (cancel-questions session))))

(defun close-session (session)
  (when (session-open-p session)
    (setf (session-state session) :closed)
    (when (session-agent session)
      (stop-agent (session-agent session)))))
