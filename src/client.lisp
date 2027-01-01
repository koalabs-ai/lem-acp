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
   :parse-message
   ;; connection
   :agent
   :start-agent
   :stop-agent
   :stop-agents-now
   :running-agents
   :ref-list
   :agent-alive-p
   :agent-log
   :request
   :notify
   :respond
   :respond-error
   ;; protocol
   :*mcp-servers*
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
   :set-model
   :prompt
   :cancel
   :set-mode
   :authenticate))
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

(defun ref-list (object &rest keys)
  "Like REF, for a list of objects. What is not an object is left out."
  (let ((value (apply #'ref object keys)))
    (when (listp value)
      (remove-if-not #'hash-table-p value))))

(defun to-json (value)
  "VALUE as JSON on a single line."
  (with-output-to-string (out)
    (yason:encode value (yason:make-json-output-stream out :indent nil))))

(defparameter *deepest* 500
  "Objects inside objects that are accepted. The parser would exhaust the stack.")

(defun too-deep-p (line)
  (let ((depth 0) (stringp nil) (escapedp nil))
    (loop :for character :across line
          :do (cond (escapedp (setf escapedp nil))
                    (stringp (case character
                               (#\\ (setf escapedp t))
                               (#\" (setf stringp nil))))
                    (t (case character
                         (#\" (setf stringp t))
                         ((#\[ #\{) (when (< *deepest* (incf depth))
                                      (return t)))
                         ((#\] #\}) (decf depth))))))))

(defun repair-surrogates (line)
  "Replace the halves of characters that some agents leave when they cut a text."
  (if (not (search "\\ud" line :test #'char-equal))
      line
      (let ((line (copy-seq line))
            (i 0))
        (flet ((code (i)
                 (when (and (<= (+ i 6) (length line))
                            (char= #\\ (char line i))
                            (char-equal #\u (char line (1+ i))))
                   (parse-integer line :start (+ i 2) :end (+ i 6) :radix 16 :junk-allowed t))))
          (loop :while (< i (length line))
                :do (let ((code (code i)))
                      (cond ((and code (<= #xD800 code #xDBFF)
                                  (<= #xDC00 (or (code (+ i 6)) 0) #xDFFF))
                             (incf i 12))
                            ((and code (<= #xD800 code #xDFFF))
                             (replace line "\\ufffd" :start1 i)
                             (incf i 6))
                            ((char= #\\ (char line i))
                             (incf i 2))
                            (t (incf i))))))
        line)))

(defun parse-message (line)
  "The JSON object in LINE, or NIL when LINE is something else."
  (let ((value (unless (too-deep-p line)
                 (ignore-errors
                  (let ((yason:*parse-object-as-alist* nil)
                        (yason:*parse-json-arrays-as-vectors* nil)
                        (yason:*parse-json-booleans-as-symbols* nil)
                        (yason:*parse-json-null-as-keyword* nil))
                    (yason:parse (repair-surrogates line)))))))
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
    :documentation "Lines to write, newest first. :CLOSE ends the input of the agent.")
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
   (last-heard
    :initform 0
    :accessor agent-last-heard
    :documentation "When the last message arrived.")
   (log
    :initform '()
    :accessor agent-log-lines
    :documentation "Newest line first.")))

(defvar *running* '()
  "Agents whose program has not ended, also those that were told to.")

(defvar *running-lock* (bt2:make-lock :name "lem-acp running agents"))

(defun running-agents ()
  (bt2:with-lock-held (*running-lock*)
    (copy-list *running*)))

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
    (bt2:with-lock-held (*running-lock*)
      (push agent *running*))
    (bt2:make-thread (lambda () (watch agent))
                     :name "lem-acp watcher")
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
    (dolist (urgent '(nil t))
      (when (running)
        (dolist (agent (running))
          (ignore-errors (uiop:terminate-process (agent-process agent) :urgent urgent)))
        (loop :repeat 10
              :while (running)
              :do (sleep 0.05))))))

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
  (let ((stream (uiop:process-info-error-output (agent-process agent))))
    (loop :for line := (read-line-or-nil stream)
          :while line
          :do (add-to-log agent line))
    (ignore-errors (close stream))))

(defun id-from-raw-line (line)
  "The raw \"id\" field of LINE, read as plain text, for a line PARSE-MESSAGE
could not read as JSON at all (for example, a number too big for a float:
no agent is known to send this, but the parser does refuse the whole line).
NIL unless LINE looks like a genuine response object: starts with \"{\",
has a \"result\" or an \"error\", has no \"method\" — a request, ours or
the agent's own, always has one, a response never does, and a plain log
line can otherwise happen to contain literal text matching \"id\": —
and, even then, has exactly one \"id\": in it: a result that itself
carries a field of that name (a tool call's own id, inside \"result\")
makes the line ambiguous, not a license to guess which one is the
envelope's own."
  (let ((trimmed (string-left-trim '(#\Space #\Tab) line)))
    (when (and (plusp (length trimmed)) (char= #\{ (char trimmed 0))
               (or (search "\"result\"" line) (search "\"error\"" line))
               (not (search "\"method\"" line)))
      (let ((from (search "\"id\":" line)))
        (when (and from (not (search "\"id\":" line :start2 (+ from 5))))
          (let ((end (position-if (lambda (c) (find c ",}")) line :start (+ from 5))))
            (when end
              (parse-integer (string-trim " \"" (subseq line (+ from 5) end)) :junk-allowed t))))))))

(defun fail-unparsed (agent id)
  "Like RECEIVE-RESPONSE, for a line that named a pending request's own ID
but could not be read as JSON at all: that request would otherwise wait
forever for an answer that is never going to come."
  (let ((callbacks (bt2:with-lock-held ((agent-lock agent))
                     (prog1 (gethash id (agent-pending agent))
                       (remhash id (agent-pending agent))))))
    (when callbacks
      (destructuring-bind (on-result . on-error) callbacks
        (declare (ignore on-result))
        (dispatch agent
                  (lambda ()
                    (funcall on-error +internal-error+ "Could not read the agent's answer" nil)))))))

(defun read-messages (agent)
  (let ((stream (uiop:process-info-output (agent-process agent))))
    (loop :for line := (read-line-or-nil stream)
          :while line
          :do (setf (agent-last-heard agent) (get-internal-real-time))
              (let ((message (parse-message line)))
                (if message
                    (receive agent message)
                    (progn
                      (let ((id (id-from-raw-line line)))
                        (when id (fail-unparsed agent id)))
                      ;; Some agents print banners or warnings here. Not fatal,
                      ;; and logged regardless of whether it also named a
                      ;; pending request: either can be true on its own.
                      (when (string/= "" (string-trim '(#\Space #\Tab #\Return) line))
                        (add-to-log agent (subseq line 0 (min 1000 (length line)))))))))
    (ignore-errors (close stream))
    (finish agent)))

(defun watch (agent)
  "Notice that the program ended. Its output can stay open after that, if it left
another program running."
  ;; Not UIOP:WAIT-PROCESS: FINISH calls that from another thread, and SBCL's
  ;; PROCESS-WAIT, run by two threads on one process, closes a descriptor twice.
  (loop :while (uiop:process-alive-p (agent-process agent))
        :do (sleep 0.1))
  (bt2:with-lock-held (*running-lock*)
    (setf *running* (remove agent *running*)))
  (let ((end (get-internal-real-time)))
    (loop :repeat 40 ; what it left running may never be quiet
          :until (or (agent-closed-p agent)
                     (< internal-time-units-per-second
                        (- (get-internal-real-time) (max end (agent-last-heard agent)))))
          :do (sleep 0.1)))
  (finish agent))

(defun finish (agent)
  "Tell everybody, once, that there will be no more messages."
  (let ((waiting '())
        (process (agent-process agent)))
    (when (bt2:with-lock-held ((agent-lock agent))
            (unless (agent-closed-p agent)
              (setf (agent-closed-p agent) t)
              (maphash (lambda (id callbacks) (push (cons id callbacks) waiting))
                       (agent-pending agent))
              (clrhash (agent-pending agent))
              t))
      ;; Without output it is of no use, even if it did not end.
      (loop :repeat 20
            :while (uiop:process-alive-p process)
            :do (sleep 0.05))
      (let ((code (if (uiop:process-alive-p process)
                      (progn (stop-agent agent) nil)
                      (ignore-errors (uiop:wait-process process)))))
        (loop :for (nil . (nil . on-error)) :in (sort waiting #'< :key #'car)
              :do (let ((on-error on-error))
                    (dispatch agent
                              (lambda ()
                                (funcall on-error +connection-closed+ "The agent exited" nil)))))
        (put-in-outbox agent :close)
        (dispatch agent (lambda () (funcall (agent-on-exit agent) code)))))))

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
  (when (stringp id) ; it was a number when it left
    (setf id (parse-integer id :junk-allowed t)))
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
                                 (or (ref failure "message")
                                     (if (stringp failure) failure "Unknown error"))
                                 (ref failure "data")))
                      (lambda ()
                        (funcall on-result (ref message "result")))))))))

(defun put-in-outbox (agent item)
  (bt2:with-lock-held ((agent-lock agent))
    (push item (agent-outbox agent))
    (bt2:condition-notify (agent-outbox-changed agent))))

(defun write-messages (agent)
  "Write what is in the outbox. In its own thread: an agent that does not read
would otherwise stop the editor as soon as the pipe is full."
  (let ((stream (uiop:process-info-input (agent-process agent))))
    (loop :for items := (bt2:with-lock-held ((agent-lock agent))
                          (loop :until (agent-outbox agent)
                                :do (bt2:condition-wait (agent-outbox-changed agent)
                                                        (agent-lock agent)))
                          (nreverse (shiftf (agent-outbox agent) '())))
          ;; A closed agent is not an error here: ON-EXIT reports it.
          :do (ignore-errors
               (dolist (item items)
                 (when (eq item :close)
                   (return))
                 (write-line item stream))
               (finish-output stream))
          :until (member :close items))
    (ignore-errors (close stream))))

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
                           "terminal" 'yason:false
                           ;; Partial: lem-acp shows the command of a "terminal" AuthMethod
                           ;; for the user to run, but never launches it itself.
                           "auth" (object "terminal" 'yason:true)))
           on-result on-error))

(defun cwd (directory)
  "DIRECTORY as agents compare it: without the last slash."
  (let ((trimmed (string-right-trim "/" directory)))
    (if (string= trimmed "") "/" trimmed)))

;; Exported, so that other packages can offer their tools.
(defvar *mcp-servers* '()
  "Tool servers for every agent: (name program argument...), with full paths.")

(defun mcp-servers (&optional extra)
  "EXTRA, like *MCP-SERVERS*, for one call only: a tool server tied to one session."
  (map 'vector
       (lambda (server)
         (destructuring-bind (name program &rest arguments) server
           (object "name" name "command" program
                   "args" (coerce arguments 'vector) "env" #())))
       (append *mcp-servers* extra)))

(defun new-session (agent directory on-result on-error &key extra)
  (request agent "session/new"
           (object "cwd" (cwd directory) "mcpServers" (mcp-servers extra))
           on-result on-error))

(defun list-sessions (agent directory cursor on-result on-error)
  "Ask for the old sessions of DIRECTORY. CURSOR is NIL for the first page."
  (request agent "session/list"
           (object "cwd" (cwd directory) "cursor" (or cursor :omit))
           on-result on-error))

(defun load-session (agent session-id directory on-result on-error &key extra)
  "Open an old session. The agent sends its messages again before the result."
  (request agent "session/load"
           (object "sessionId" session-id "cwd" (cwd directory) "mcpServers" (mcp-servers extra))
           on-result on-error))

(defun resume-session (agent session-id directory on-result on-error &key extra)
  "Open an old session without its messages."
  (request agent "session/resume"
           (object "sessionId" session-id "cwd" (cwd directory) "mcpServers" (mcp-servers extra))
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

(defun set-model (agent session-id model-id on-result on-error)
  "Change the model, for an agent that sends a \"models\" field instead of a
model config option (none of which is in the published protocol): the
method that goes with that field. Its own result confirms nothing useful."
  (request agent "session/set_model"
           (object "sessionId" session-id "modelId" model-id)
           on-result on-error))

(defun authenticate (agent method-id on-result on-error)
  "Log in with one of the methods that INITIALIZE offered, by its id.
Only for a method of type \"agent\" (the default): a \"terminal\" one is run by
the user, outside the protocol."
  (request agent "authenticate" (object "methodId" method-id) on-result on-error))
