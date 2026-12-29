;;;; The client side of the Agent Client Protocol (https://agentclientprotocol.com).
;;;;
;;;; An agent is a child process. Both sides write JSON-RPC 2.0 messages, one per
;;;; line. This file knows nothing about Lem: whoever starts the agent passes
;;;; functions to receive what it says, and a DISPATCH function that decides in
;;;; which thread they run.

(defpackage :lem-acp/client
  (:use :cl)
  (:export
   ;; JSON
   :object
   :ref
   :to-json
   ;; connection
   :agent
   :start-agent
   :stop-agent
   :stop-agents-now
   :agent-alive-p
   :agent-log
   :request
   :notify
   :respond
   :respond-error
   ;; protocol
   :+protocol-version+
   :+method-not-found+
   :+invalid-params+
   :+internal-error+
   :+auth-required+
   :+resource-not-found+
   :+connection-closed+
   :initialize
   :new-session
   :cwd
   :list-sessions
   :load-session
   :resume-session
   :set-option
   :prompt
   :cancel
   :set-mode))
(in-package :lem-acp/client)

(defconstant +protocol-version+ 1)

(defconstant +method-not-found+ -32601)
(defconstant +invalid-params+ -32602)
(defconstant +internal-error+ -32603)
(defconstant +auth-required+ -32000)
(defconstant +resource-not-found+ -32002)

(defconstant +connection-closed+ -1
  "Error code given to requests that were waiting when the agent exited.
It never travels on the wire.")

;;; JSON

(defun object (&rest keys-and-values)
  "A JSON object. A value of :OMIT leaves its key out."
  (let ((table (make-hash-table :test 'equal)))
    (loop :for (key value) :on keys-and-values :by #'cddr
          :unless (eq value :omit)
          :do (setf (gethash key table) value))
    table))

(defun ref (object &rest keys)
  "The value found by following KEYS inside nested objects, or NIL."
  (loop :for key :in keys
        :do (setf object (when (hash-table-p object)
                           (gethash key object))))
  object)

(defun to-json (value)
  "VALUE as JSON on a single line."
  (with-output-to-string (out)
    (yason:encode value (yason:make-json-output-stream out :indent nil))))

(defun parse-message (line)
  "The JSON object in LINE, or NIL when LINE is something else."
  (let ((value (ignore-errors
                (let ((yason:*parse-object-as-alist* nil)
                      (yason:*parse-json-arrays-as-vectors* nil)
                      (yason:*parse-json-booleans-as-symbols* nil)
                      (yason:*parse-json-null-as-keyword* nil))
                  (yason:parse line)))))
    (when (hash-table-p value)
      value)))

;;; Connection

(defparameter *log-length* 500
  "How many lines of the agent's log are kept.")

(defclass agent ()
  ((process
    :initarg :process
    :reader agent-process)
   (dispatch
    :initarg :dispatch
    :reader agent-dispatch
    :documentation "Called with a function of no arguments, which it must run.")
   (on-notification
    :initarg :on-notification
    :reader agent-on-notification)
   (on-request
    :initarg :on-request
    :reader agent-on-request)
   (on-exit
    :initarg :on-exit
    :reader agent-on-exit)
   (lock
    :initform (bt2:make-lock :name "lem-acp agent")
    :reader agent-lock
    :documentation "Protects the slots below.")
   (outbox
    :initform '()
    :accessor agent-outbox
    :documentation "Lines to write, oldest first. :CLOSE ends the input of the agent.")
   (outbox-changed
    :initform (bt2:make-condition-variable :name "lem-acp outbox")
    :reader agent-outbox-changed)
   (pending
    :initform (make-hash-table :test 'eql)
    :reader agent-pending
    :documentation "Request id -> (on-result . on-error).")
   (last-id
    :initform 0
    :accessor agent-last-id)
   (closed
    :initform nil
    :accessor agent-closed-p)
   (log
    :initform '()
    :accessor agent-log-lines
    :documentation "Newest line first.")))

(defun start-agent (command &key directory
                                 (dispatch #'funcall)
                                 (on-notification (constantly nil))
                                 (on-request (constantly nil))
                                 (on-exit (constantly nil)))
  "Run COMMAND, a list of strings, in DIRECTORY and return the agent.

ON-NOTIFICATION is called with (method params).
ON-REQUEST is called with (id method params); answer with RESPOND or RESPOND-ERROR.
ON-EXIT is called once with the exit code, after every pending request has failed.

They run where DISPATCH runs them, in the order the messages arrived."
  (let* ((process (uiop:launch-program command
                                       :directory directory
                                       :input :stream
                                       :output :stream
                                       :error-output :stream
                                       :external-format (utf-8)))
         (agent (make-instance 'agent
                               :process process
                               :dispatch dispatch
                               :on-notification on-notification
                               :on-request on-request
                               :on-exit on-exit)))
    (bt2:make-thread (lambda () (read-log agent))
                     :name "lem-acp log")
    (bt2:make-thread (lambda () (read-messages agent))
                     :name "lem-acp reader")
    (bt2:make-thread (lambda () (write-messages agent))
                     :name "lem-acp writer")
    agent))

(defun utf-8 ()
  "An encoding that never signals on bad bytes, where the Lisp has one."
  #+sbcl '(:utf-8 :replacement #\?)
  #-sbcl :utf-8)

(defun agent-alive-p (agent)
  (not (agent-closed-p agent)))

(defun stop-agent (agent)
  "Ask the agent to exit by closing its input, and make sure that it does."
  (let ((process (agent-process agent)))
    (bt2:make-thread
     (lambda ()
       (put-in-outbox agent :close)
       (loop :repeat 20
             :while (uiop:process-alive-p process)
             :do (sleep 0.1))
       (when (uiop:process-alive-p process)
         (ignore-errors (uiop:terminate-process process))
         (sleep 1)
         (when (uiop:process-alive-p process)
           (ignore-errors (uiop:terminate-process process :urgent t)))))
     :name "lem-acp stop"))
  (values))

(defun stop-agents-now (agents &optional (seconds 1))
  "For when the program is about to end: give AGENTS a moment, then terminate them."
  (flet ((running ()
           (remove-if-not (lambda (agent) (uiop:process-alive-p (agent-process agent)))
                          agents)))
    (dolist (agent agents)
      (put-in-outbox agent :close))
    (loop :repeat (* 20 seconds)
          :while (running)
          :do (sleep 0.05))
    (dolist (agent (running))
      (ignore-errors (uiop:terminate-process (agent-process agent))))))

(defun dispatch (agent function)
  (funcall (agent-dispatch agent) function))

(defun add-to-log (agent line)
  (bt2:with-lock-held ((agent-lock agent))
    (push line (agent-log-lines agent))
    (when (< *log-length* (length (agent-log-lines agent)))
      (setf (agent-log-lines agent)
            (subseq (agent-log-lines agent) 0 *log-length*)))))

(defun agent-log (agent)
  "What the agent wrote to its error output, oldest line first."
  (bt2:with-lock-held ((agent-lock agent))
    (reverse (agent-log-lines agent))))

(defun read-line-or-nil (stream)
  (ignore-errors (read-line stream nil nil)))

(defun read-log (agent)
  (loop :with stream := (uiop:process-info-error-output (agent-process agent))
        :for line := (read-line-or-nil stream)
        :while line
        :do (add-to-log agent line)))

(defun read-messages (agent)
  (loop :with stream := (uiop:process-info-output (agent-process agent))
        :for line := (read-line-or-nil stream)
        :while line
        :do (let ((message (parse-message line)))
              (if message
                  (receive agent message)
                  ;; Some agents print banners or warnings here. Not fatal.
                  (unless (string= "" (string-trim '(#\Space #\Tab #\Return) line))
                    (add-to-log agent line)))))
  (finish agent))

(defun finish (agent)
  (let ((waiting '())
        (code (ignore-errors (uiop:wait-process (agent-process agent)))))
    (bt2:with-lock-held ((agent-lock agent))
      (setf (agent-closed-p agent) t)
      (maphash (lambda (id callbacks) (push (cons id callbacks) waiting))
               (agent-pending agent))
      (clrhash (agent-pending agent)))
    (loop :for (nil . (nil . on-error)) :in (sort waiting #'< :key #'car)
          :do (let ((on-error on-error))
                (dispatch agent
                          (lambda ()
                            (funcall on-error +connection-closed+ "The agent exited" nil)))))
    (put-in-outbox agent :close)
    (dispatch agent (lambda () (funcall (agent-on-exit agent) code)))))

(defun receive (agent message)
  (multiple-value-bind (id idp) (gethash "id" message)
    (let ((method (ref message "method")))
      (cond ((and method idp)
             (dispatch agent
                       (lambda ()
                         (funcall (agent-on-request agent)
                                  id method (ref message "params")))))
            (method
             (dispatch agent
                       (lambda ()
                         (funcall (agent-on-notification agent)
                                  method (ref message "params")))))
            (idp
             (receive-response agent id message))))))

(defun receive-response (agent id message)
  (let ((callbacks (bt2:with-lock-held ((agent-lock agent))
                     (prog1 (gethash id (agent-pending agent))
                       (remhash id (agent-pending agent)))))
        (failure (ref message "error")))
    (when callbacks
      (destructuring-bind (on-result . on-error) callbacks
        (dispatch agent
                  (if failure
                      (lambda ()
                        (funcall on-error
                                 (ref failure "code")
                                 (or (ref failure "message") "Unknown error")
                                 (ref failure "data")))
                      (lambda ()
                        (funcall on-result (ref message "result")))))))))

(defun put-in-outbox (agent item)
  (bt2:with-lock-held ((agent-lock agent))
    (setf (agent-outbox agent) (append (agent-outbox agent) (list item)))
    (bt2:condition-notify (agent-outbox-changed agent))))

(defun write-messages (agent)
  "Write what is in the outbox. In its own thread: an agent that does not read
would otherwise stop the editor as soon as the pipe is full."
  (loop :with stream := (uiop:process-info-input (agent-process agent))
        :for item := (bt2:with-lock-held ((agent-lock agent))
                       (loop :until (agent-outbox agent)
                             :do (bt2:condition-wait (agent-outbox-changed agent)
                                                     (agent-lock agent)))
                       (pop (agent-outbox agent)))
        :until (eq item :close)
        ;; A closed agent is not an error here: ON-EXIT reports it.
        :do (ignore-errors
             (write-line item stream)
             (finish-output stream))
        :finally (ignore-errors (close stream))))

(defun send (agent message)
  "Leave MESSAGE to be written, and return at once."
  (put-in-outbox agent (to-json message)))

(defun request (agent method params on-result &optional (on-error (constantly nil)))
  "Call METHOD on the agent.
ON-RESULT is called with the result, or ON-ERROR with (code message data)."
  (let ((id (bt2:with-lock-held ((agent-lock agent))
              (unless (agent-closed-p agent)
                (let ((id (incf (agent-last-id agent))))
                  (setf (gethash id (agent-pending agent)) (cons on-result on-error))
                  id)))))
    (if id
        (send agent (object "jsonrpc" "2.0" "id" id "method" method "params" params))
        (dispatch agent
                  (lambda ()
                    (funcall on-error +connection-closed+ "The agent exited" nil))))
    id))

(defun notify (agent method params)
  (send agent (object "jsonrpc" "2.0" "method" method "params" params)))

(defun respond (agent id result)
  (send agent (object "jsonrpc" "2.0" "id" id "result" result)))

(defun respond-error (agent id code message)
  (send agent (object "jsonrpc" "2.0" "id" id
                      "error" (object "code" code "message" message))))

;;; Protocol methods

(defun initialize (agent on-result on-error &key (name "lem-acp") (version "0.2.0"))
  (request agent "initialize"
           (object "protocolVersion" +protocol-version+
                   "clientInfo" (object "name" name "title" "Lem" "version" version)
                   "clientCapabilities"
                   (object "fs" (object "readTextFile" 'yason:true
                                        "writeTextFile" 'yason:true)
                           "terminal" 'yason:false))
           on-result on-error))

(defun cwd (directory)
  "DIRECTORY as agents compare it: without the last slash."
  (let ((trimmed (string-right-trim "/" directory)))
    (if (string= trimmed "") "/" trimmed)))

(defun new-session (agent directory on-result on-error)
  (request agent "session/new"
           (object "cwd" (cwd directory) "mcpServers" #())
           on-result on-error))

(defun list-sessions (agent directory cursor on-result on-error)
  "Ask for the old sessions of DIRECTORY. CURSOR is NIL for the first page."
  (request agent "session/list"
           (object "cwd" (cwd directory) "cursor" (or cursor :omit))
           on-result on-error))

(defun load-session (agent session-id directory on-result on-error)
  "Open an old session. The agent sends its messages again before the result."
  (request agent "session/load"
           (object "sessionId" session-id "cwd" (cwd directory) "mcpServers" #())
           on-result on-error))

(defun resume-session (agent session-id directory on-result on-error)
  "Open an old session without its messages."
  (request agent "session/resume"
           (object "sessionId" session-id "cwd" (cwd directory) "mcpServers" #())
           on-result on-error))

(defun prompt (agent session-id blocks on-result on-error)
  "Send BLOCKS, a list of content blocks. ON-RESULT is called when the turn ends."
  (request agent "session/prompt"
           (object "sessionId" session-id "prompt" (coerce blocks 'vector))
           on-result on-error))

(defun cancel (agent session-id)
  "Stop the current turn. The pending prompt still gets its result."
  (notify agent "session/cancel" (object "sessionId" session-id)))

(defun set-mode (agent session-id mode-id on-result on-error)
  (request agent "session/set_mode"
           (object "sessionId" session-id "modeId" mode-id)
           on-result on-error))

(defun set-option (agent session-id option-id value on-result on-error)
  (request agent "session/set_config_option"
           (object "sessionId" session-id "configId" option-id "value" value)
           on-result on-error))
