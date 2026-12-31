;;;; A small tool server for every agent: the running Lisp image itself. Off by
;;;; default, because it can run code. Two kinds of tool: LOOK (describe a
;;;; symbol, find symbols by name — read-only, never asks) and RUN (evaluate,
;;;; macroexpand, run a system's tests — each one runs code, so each one always
;;;; asks, every time, except that "evaluate" alone can be told "always" for
;;;; the rest of one conversation).
;;;;
;;;; The image is this running Lem, not whatever lem-lisp-mode happens to be
;;;; connected to. That connection is the user's own choice (to this Lem, to
;;;; another one, by swank or by micros) and following it correctly would mean
;;;; re-implementing most of lem-lisp-mode's own RPC here, for a connection that
;;;; may not even be open. Lem's own image always is, so that is what answers.
;;;;
;;;; The server speaks the Model Context Protocol on a Unix socket under
;;;; XDG_RUNTIME_DIR, private to this user. bin/image-bridge.lisp is the small,
;;;; library-free program an agent starts to reach it; it is told where the
;;;; socket is and which conversation it speaks for by a private file (mode
;;;; 600), whose path is its only argument — not an environment variable (many
;;;; MCP clients do not pass the parent's environment to the servers they
;;;; start) and not the command line (where `ps` shows it to every user on the
;;;; machine). The bridge only moves bytes; every decision stays here, in Lem.

(in-package :lem-acp)

(defvar *image-tools* nil
  "True to offer lem-acp-image, a tool server with DESCRIBE_SYMBOL and
FIND_SYMBOLS (read-only, answer at once) and EVALUATE, MACROEXPAND and RUN_TESTS
(each runs code, so each always asks in the chat first, every time). Only
EVALUATE can be told \"Always run any code in this conversation\", which lasts
until the conversation ends, is abandoned, or *IMAGE-TOOLS* is turned off.
Off by default: it can run code, and can end Lem the way any bug in any form
can (a time limit and a [Stop] button do not always win against that).")

(defparameter *evaluation-timeout* 10
  "Seconds before an evaluation is stopped by itself.")

(defparameter *test-timeout* 60
  "Seconds before a RUN_TESTS call is stopped by itself: longer than
*EVALUATION-TIMEOUT*, because it compiles and loads files first.")

(defparameter *code-limit* 20000
  "Characters of code accepted by EVALUATE or MACROEXPAND.")

(defparameter *code-depth-limit* 200
  "Parentheses nested in code accepted by EVALUATE or MACROEXPAND.")

(defparameter *output-limit* 20000
  "Characters kept of what a tool call printed or returned; the rest is cut.")

(defparameter *output-tail-limit* 4000
  "Characters of the END of what RUN_TESTS printed, kept on top of the first
*OUTPUT-LIMIT*: a test framework's own pass-or-fail line is usually its last,
and a run that prints more than *OUTPUT-LIMIT* characters would otherwise lose
it to the cut.")

(defparameter *max-pending* 9
  "Questions waiting for an answer, plus evaluations running, that one
conversation may have at once: more than this is refused outright.")

;;; The socket: one per running Lem, shared by every conversation that offers
;;; the tools.

(defvar *image-server* nil)
(defvar *image-socket-path* nil)
(defvar *image-registry-lock* (bt2:make-lock :name "lem-acp image registry"))
(defvar *image-sessions* (make-hash-table :test 'equal)
  "Token -> IMAGE-CONVERSATION, for the conversations that offered the tools.
Protected by *IMAGE-REGISTRY-LOCK*.")

(defstruct image-conversation
  session
  file-path
  (lock (bt2:make-lock :name "lem-acp image conversation"))
  (connections '())    ; open socket streams, to close when the session ends
  (workers '())        ; (thread . finish-function) still running
  (package nil)        ; where EVALUATE and MACROEXPAND read and run code
  (pending 0))         ; questions waiting plus evaluations running, right now

(defun image-socket-directory ()
  (let ((base (or (uiop:getenv "XDG_RUNTIME_DIR")
                  (error "XDG_RUNTIME_DIR is not set"))))
    (uiop:ensure-directory-pathname (format nil "~A/lem-acp" (string-right-trim "/" base)))))

(defun new-token (&optional (bytes 24))
  "A value that nobody could guess: BYTES of it, from the system's own entropy."
  (let ((state (make-random-state t)))
    (with-output-to-string (out)
      (dotimes (i bytes)
        (format out "~(~2,'0X~)" (random 256 state))))))

(defun process-alive-p (pid)
  (handler-case (progn (sb-posix:kill pid 0) t)
    (error () nil)))

(defun clean-stale-files (directory)
  "Sockets and auth files left by a Lem that did not exit cleanly."
  (dolist (file (ignore-errors (uiop:directory-files directory)))
    (let ((name (file-namestring file)))
      (cond
        ((and (uiop:string-prefix-p "image-" name) (uiop:string-suffix-p name ".sock"))
         (let ((pid (ignore-errors
                     (parse-integer name :start (length "image-")
                                         :end (- (length name) (length ".sock"))))))
           (when (and pid (not (process-alive-p pid)))
             (ignore-errors (delete-file file)))))
        ((uiop:string-suffix-p name ".auth")
         (let ((pid (ignore-errors
                     (parse-integer name :start (length "image-")
                                         :end (position #\- name :start (length "image-"))))))
           (when (and pid (not (process-alive-p pid)))
             (ignore-errors (delete-file file)))))))))

(defun stop-image-server ()
  (when *image-server*
    (ignore-errors (sb-bsd-sockets:socket-close *image-server*))
    (setf *image-server* nil))
  (when *image-socket-path*
    (ignore-errors (delete-file *image-socket-path*))
    (setf *image-socket-path* nil)))

(defun ensure-image-server ()
  "Start the socket if it is not running yet, and return its path."
  (or *image-socket-path*
      (let ((directory (image-socket-directory)))
        (ensure-directories-exist directory)
        (sb-posix:chmod (uiop:native-namestring directory) #o700)
        (clean-stale-files directory)
        (let* ((path (format nil "~Aimage-~D.sock" (uiop:native-namestring directory) (sb-posix:getpid)))
               (socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
          (ignore-errors (delete-file path))
          (sb-bsd-sockets:socket-bind socket path)
          (sb-posix:chmod path #o600)
          (sb-bsd-sockets:socket-listen socket 8)
          (setf *image-server* socket
                *image-socket-path* path)
          (add-hook *exit-editor-hook* 'stop-image-server)
          (bt2:make-thread
           (lambda ()
             (loop :while (eq socket *image-server*)
                   :do (let ((client (handler-case (sb-bsd-sockets:socket-accept socket) (error () nil))))
                         (if client
                             (bt2:make-thread (lambda () (serve-image-connection client))
                                              :name "lem-acp image connection")
                             (return)))))
           :name "lem-acp image server")
          path))))

(defun image-bridge-path ()
  (uiop:native-namestring (asdf:system-relative-pathname "lem-acp" "bin/image-bridge.lisp")))

(defun write-auth-file (directory socket-path token)
  "A private file naming SOCKET-PATH and TOKEN, so the bridge needs neither an
environment variable nor the token itself on its command line. Its own name
carries this Lem's pid, not the token, so CLEAN-STALE-FILES can tell a stale
one from one that belongs to a living Lem."
  (let ((path (format nil "~Aimage-~D-~A.auth" (uiop:native-namestring directory)
                      (sb-posix:getpid) (new-token 8))))
    (with-open-file (out path :direction :output :if-exists :supersede :if-does-not-exist :create)
      (format out "~A~%~A~%" socket-path token))
    (sb-posix:chmod path #o600)
    path))

(defun image-mcp-servers (session)
  "Extra tool servers for SESSION's session/new, load-session or resume-session;
NIL when *IMAGE-TOOLS* is off, so nothing new is offered."
  (when *image-tools*
    (handler-case
        (let* ((socket-path (ensure-image-server))
               (directory (image-socket-directory))
               (token (new-token))
               (file-path (write-auth-file directory socket-path token))
               (conversation (make-image-conversation :session session :file-path file-path)))
          (bt2:with-lock-held (*image-registry-lock*)
            (setf (gethash token *image-sessions*) conversation))
          (list (list "lem-acp-image" "sbcl" "--script" (image-bridge-path) file-path)))
      (error (condition)
        (add-note session
                  (format nil "The image tools could not start: ~A" condition)
                  'error-attribute)
        nil))))

(defun image-conversation-of (token)
  (bt2:with-lock-held (*image-registry-lock*)
    (gethash token *image-sessions*)))

(defun image-add-connection (conversation socket)
  (bt2:with-lock-held ((image-conversation-lock conversation))
    (push socket (image-conversation-connections conversation))))

(defun image-remove-connection (conversation socket)
  (bt2:with-lock-held ((image-conversation-lock conversation))
    (setf (image-conversation-connections conversation)
          (remove socket (image-conversation-connections conversation)))))

(defparameter *image-stop-tag* '#:image-stop
  "Caught around every run; THROWing it cannot be intercepted by the code being
run, the way signalling a condition could be by a broad HANDLER-CASE
or IGNORE-ERRORS loop in that code.")

(defparameter *value-print-stop-tag* '#:value-print-stop
  "Caught around printing one already-computed VALUE (see PRINT-VALUE-LIMITED):
unlike code that might still be running, when there is nothing left to run,
going on too long printing one value can just stop, rather than merely drop
what comes after the way LIMITED-OUTPUT-STREAM does for output from code that
is still running.")

(defvar *image-running* nil
  "True only while *IMAGE-STOP-TAG*'s CATCH could still receive a THROW. An
interrupt that arrives once this is false — the worker has already left that
CATCH, by finishing normally, by an earlier THROW, or by signalling its own
way out — does nothing at all: THROWing to a tag that no longer exists is
itself unhandled, and can end Lem, not only the one evaluation, the way
letting it try to open SBCL's own debugger in a thread with no terminal to
show it on also can. Checked by the interrupt, and by the worker's own
debugger hooks, bound for its whole lifetime so a condition from outside the
CATCH is refused the same careful way, not left to the default hook.")

(defvar *image-interrupted* '()
  "The workers that were sent an interrupt which has not run yet.")
(defvar *image-interrupted-lock* (bt2:make-lock :name "lem-acp image interrupts"))

(defun image-interrupt-worker (worker message)
  "Interrupt WORKER with MESSAGE, unless an interrupt sent before is still
waiting to run in it: SBCL ends the whole program (\"maximum interrupt nesting
depth exceeded\") when several pile up in one thread, which a busy machine and
a few quick requests to stop are enough for."
  (when (bt2:with-lock-held (*image-interrupted-lock*)
          (setf *image-interrupted*
                (remove-if-not #'bt2:thread-alive-p *image-interrupted*))
          (unless (member worker *image-interrupted*)
            (push worker *image-interrupted*)
            t))
    (ignore-errors
     (bt2:interrupt-thread
      worker
      (lambda ()
        (bt2:with-lock-held (*image-interrupted-lock*)
          (setf *image-interrupted* (remove worker *image-interrupted*)))
        (when *image-running*
          (throw *image-stop-tag* (values message t))))))))

(defun image-stop-worker (worker finish message &optional (grace 2))
  "Ask WORKER to stop with MESSAGE; after GRACE seconds, if it has not,
DESTROY-THREAD it and answer anyway. That can itself fail to end a thread
whose own cleanup code refuses to unwind (a BLOCK and a RETURN-FROM in an
UNWIND-PROTECT's cleanup form can swallow any non-local exit, not only this
one's); when it does, DRAW-RUN is what notices and says so, not this message."
  (image-interrupt-worker worker message)
  (bt2:make-thread
   (lambda ()
     (sleep grace)
     (when (bt2:thread-alive-p worker)
       (ignore-errors (bt2:destroy-thread worker))
       (sleep 0.2) ; DESTROY-THREAD is not necessarily synchronous
       (funcall finish
                (if (bt2:thread-alive-p worker)
                    "It would not stop. It may still be running."
                    "Stopped: it would not end.")
                t)))
   :name "lem-acp image stop"))

(defun image-stop-all (session message)
  "Stop every evaluation running for SESSION, such as when the agent is asked
to stop, or the conversation ends."
  (bt2:with-lock-held (*image-registry-lock*)
    (maphash (lambda (token conversation)
               (declare (ignore token))
               (when (eq (image-conversation-session conversation) session)
                 (dolist (entry (image-conversation-workers conversation))
                   (destructuring-bind (worker . finish) entry
                     (image-stop-worker worker finish message)))))
             *image-sessions*)))

(defun image-session-closed (session)
  "Drop SESSION's tokens, close its open connections, stop its evaluations and
remove its scratch package: called once, from END-SESSION, not left for the
next conversation to clean up lazily."
  (let ((conversations '()))
    (bt2:with-lock-held (*image-registry-lock*)
      (maphash (lambda (token conversation)
                 (when (eq (image-conversation-session conversation) session)
                   (push conversation conversations)
                   (remhash token *image-sessions*)))
               *image-sessions*))
    (dolist (conversation conversations)
      (ignore-errors (delete-file (image-conversation-file-path conversation)))
      (dolist (entry (image-conversation-workers conversation))
        (destructuring-bind (worker . finish) entry
          (image-stop-worker worker finish "Stopped: the conversation ended.")))
      (dolist (socket (image-conversation-connections conversation))
        ;; SOCKET-SHUTDOWN, not CLOSE: the connection's own thread is likely
        ;; blocked reading the next line, in a different thread than this
        ;; one, and only a shutdown (not a close) reliably wakes it.
        (ignore-errors (sb-bsd-sockets:socket-shutdown socket :direction :io)))
      (when (image-conversation-package conversation)
        (ignore-errors (delete-package (image-conversation-package conversation)))))
    (image-clear-approval session)))

;;; The connection: one per agent that starts the bridge.

(defparameter *token-line-limit* (* 1024 1024)
  "Characters accepted for the first line of a connection (the token).")

(defparameter *message-line-limit* (* 4 1024 1024)
  "Characters accepted for one message after that: more than *CODE-LIMIT* can
ever need once JSON-encoded and quoted, but still bounded, so one unbounded
line cannot fill the heap before any limit on the code itself even applies.")

(defun read-limited-line (stream limit)
  "The next line of STREAM, like READ-LINE: NIL at end of file, or :TOO-LONG
instead of ever growing past LIMIT characters."
  (handler-case
      (let ((out (make-string-output-stream)) (count 0) (saw-any nil))
        (loop
          (let ((character (read-char stream nil nil)))
            (cond ((null character) (return (and saw-any (get-output-stream-string out))))
                  ((char= character #\Newline) (return (get-output-stream-string out)))
                  ((>= count limit) (return :too-long))
                  (t (setf saw-any t)
                     (incf count)
                     (write-char character out))))))
    (serious-condition () nil)))

(defun image-tool-defs ()
  (list (object "name" "evaluate"
                "description" "Evaluate one or more top-level Lisp forms in the running Lem, in a scratch package of this conversation's own. Always asks the user first, showing the exact text that will run; only this tool can be told \"Always run any code in this conversation\". A name defined in the user's own init.lisp (package lem-user) usually needs the lem-user:: prefix here (two colons: such names are usually not exported, and lem-user: with one colon only reads an exported one), unlike in describe_symbol."
                "inputSchema" (object "type" "object"
                                      "properties" (object "code" (object "type" "string" "description" "Top-level forms"))
                                      "required" #("code")))
        (object "name" "describe_symbol"
                "description" "Documentation, the argument list, and where a symbol of the running Lem is defined. A bare name (no package prefix) is looked up in lem-user, where the user's own init.lisp runs. Read-only: runs at once, without asking."
                "inputSchema" (object "type" "object"
                                      "properties" (object "name" (object "type" "string" "description" "Such as lem:find-file or cl:mapcar"))
                                      "required" #("name")))
        (object "name" "macroexpand"
                "description" "Expand one macro call, once, in the same scratch package as evaluate. This runs the macro's own code, like evaluating would, so it always asks the user first, every time."
                "inputSchema" (object "type" "object"
                                      "properties" (object "code" (object "type" "string" "description" "A single form"))
                                      "required" #("code")))
        (object "name" "find_symbols"
                "description" "Symbols of the running Lem whose name contains a piece of text, in any package. Read-only: runs at once, without asking."
                "inputSchema" (object "type" "object"
                                      "properties" (object "query" (object "type" "string" "description" "Part of a name"))
                                      "required" #("query")))
        (object "name" "run_tests"
                "description" "Run the tests of an ASDF system: this compiles and loads its files first, then runs them, which is as much access as evaluating. Always asks the user first, every time."
                "inputSchema" (object "type" "object"
                                      "properties" (object "system" (object "type" "string" "description" "Such as lem-acp/tests"))
                                      "required" #("system")))))

(defun image-answer (conversation method params)
  "The result for METHOD, or NIL when there is no such method."
  (cond ((equal method "initialize")
         (object "protocolVersion" (or (ref params "protocolVersion") "2025-06-18")
                 "capabilities" (object "tools" (object))
                 "serverInfo" (object "name" "lem-acp-image" "version" "0.3.0")
                 "instructions"
                 "Tools of the running Lem (Common Lisp). describe_symbol and find_symbols are read-only and answer at once. evaluate, macroexpand and run_tests each run code and always ask the user in the chat first, every time (except evaluate, which the user can tell to always run for the rest of the conversation); the answer can take a while, so wait for it instead of asking again."))
        ((equal method "ping") (object))
        ((equal method "tools/list") (object "tools" (coerce (image-tool-defs) 'vector)))
        ((equal method "tools/call")
         (multiple-value-bind (text failed)
             (handler-case (image-call-tool conversation (ref params "name") (ref params "arguments"))
               (error (condition) (values (princ-to-string condition) t)))
           (object "content" (vector (object "type" "text" "text" (limit-output text)))
                   "isError" (if failed 'yason:true 'yason:false))))
        (t nil)))

(defun handle-image-message (conversation message)
  "The line to answer MESSAGE with, or NIL when it needs none."
  (let ((id (gethash "id" message)))
    (when id
      (let ((result (image-answer conversation (gethash "method" message) (gethash "params" message))))
        (to-json (if result
                     (object "jsonrpc" "2.0" "id" id "result" result)
                     (object "jsonrpc" "2.0" "id" id
                             "error" (object "code" -32601 "message" "Not supported"))))))))

(defun image-send-reply (write-lock stream text)
  (ignore-errors
   (bt2:with-lock-held (write-lock)
     (write-line text stream)
     (finish-output stream))))

(defun image-parse-error-reply (message)
  (to-json (object "jsonrpc" "2.0" "id" :null "error" (object "code" -32700 "message" message))))

(defun serve-image-connection (client)
  (let ((stream (sb-bsd-sockets:socket-make-stream
                 client :input t :output t :buffering :full
                 ;; :REPLACEMENT, not a plain :UTF-8: a byte sequence that is
                 ;; not valid UTF-8 (a lone surrogate, say) would otherwise
                 ;; signal on the read itself, silently losing the reply that
                 ;; IGNORE-ERRORS further down was supposed to still send.
                 :external-format '(:utf-8 :replacement #\?)))
        (write-lock (bt2:make-lock :name "lem-acp image connection"))
        (conversation nil))
    (unwind-protect
         (handler-case
             (progn
               (let ((token (read-limited-line stream *token-line-limit*)))
                 (setf conversation (and (stringp token) (image-conversation-of token))))
               (when conversation
                 (image-add-connection conversation client)
                 (loop :for line := (read-limited-line stream *message-line-limit*)
                       :while (and line (session-open-p (image-conversation-session conversation)))
                       :do (if (eq line :too-long)
                               (progn
                                 (image-send-reply write-lock stream
                                                   (image-parse-error-reply "Line too long"))
                                 (return))
                               (let ((line line)) ; a slow call must not stop the others
                                 (bt2:make-thread
                                  (lambda ()
                                    (handler-case
                                        ;; PARSE-MESSAGE both guards against
                                        ;; pathologically nested JSON and sets
                                        ;; the parsing options this file
                                        ;; already assumes (objects as hash
                                        ;; tables).
                                        (let ((message (lem-acp/client:parse-message line)))
                                          (if message
                                              (let ((reply (handle-image-message conversation message)))
                                                (when reply (image-send-reply write-lock stream reply)))
                                              (image-send-reply
                                               write-lock stream
                                               (image-parse-error-reply "Not a JSON-RPC message"))))
                                      (serious-condition () nil)))
                                  :name "lem-acp image request")))))
               (values))
           (serious-condition () nil))
      (when conversation (image-remove-connection conversation client))
      (ignore-errors (close stream :abort t))
      (ignore-errors (sb-bsd-sockets:socket-close client)))))

;;; Asking, running with a time limit, and letting the user stop it.

(defun image-approved-p (session)
  (buffer-value (session-buffer session) 'image-approved-p))

(defun image-approve-always (session)
  (setf (buffer-value (session-buffer session) 'image-approved-p) t))

(defun image-clear-approval (session)
  "\"Always\" stops applying: the conversation ended, the agent was muted
after not saying it had stopped, or *IMAGE-TOOLS* was off the next time a
tool of this conversation was called. A fresh evaluate call asks again."
  (setf (buffer-value (session-buffer session) 'image-approved-p) nil))

(defun draw-run (point worker finish donep)
  ;; THREAD-ALIVE-P, not DONEP alone: an answer can be delivered (DONEP true)
  ;; while the thread itself lives on, when even DESTROY-THREAD could not end
  ;; it (a cleanup form that catches its own way out of the THROW). Saying
  ;; "Ran." then would be a lie.
  (put point (cond ((not donep) "Running...")
                   ((bt2:thread-alive-p worker) "It would not stop. It may still be running.")
                   (t "Ran."))
       'dim-attribute)
  (unless donep
    (put point "  ")
    ;; IMAGE-STOP-WORKER, not IMAGE-INTERRUPT-WORKER alone: a THROW can be
    ;; swallowed by the worker's own cleanup code (see IMAGE-STOP-WORKER's
    ;; docstring), and the button must still get an honest answer.
    (put-button point "[Stop]" 'question-attribute
                (lambda () (image-stop-worker worker finish "Stopped by the user.")))))

(defun run-with-limit (session conversation thunk timeout)
  "Run THUNK in its own thread, with a time limit, and let the user stop it from
the chat. Return the text to answer the tool call with, and whether it failed."
  (let ((lock (bt2:make-lock :name "lem-acp image run"))
        (cv (bt2:make-condition-variable :name "lem-acp image run"))
        (done nil) (text "") (failed nil) (worker nil) (area nil))
    (flet ((finish (result-text result-failed)
             (bt2:with-lock-held (lock)
               (unless done
                 (setf done t text result-text failed result-failed)
                 (bt2:condition-notify cv)))))
      (setf worker
            (bt2:make-thread
             (lambda ()
               ;; FINISH must run whichever way this ends: a normal value, an
               ;; ordinary error, or a THROW to *IMAGE-STOP-TAG* (a stop or a
               ;; timeout, while *IMAGE-RUNNING*). An interrupt that arrives
               ;; once *IMAGE-STOP-TAG*'s own CATCH has already returned finds
               ;; *IMAGE-RUNNING* NIL and does nothing — not even a throw to a
               ;; backstop tag, which would face the very same gap one level
               ;; out. Both debugger hooks are bound for the whole thread, so
               ;; nothing reaches SBCL's own debugger from a thread with no
               ;; terminal to show it on.
               ;;
               ;; CATCH outside the LET, not inside it: with the LET outside,
               ;; *IMAGE-RUNNING* would still be T for a moment after CATCH's
               ;; own dynamic extent had ended (CATCH's body returning
               ;; normally ends CATCH; the LET around it only unwinds after),
               ;; and an interrupt landing in exactly that moment would throw
               ;; to a tag that no longer exists — rare, but it ends Lem. With
               ;; CATCH outermost, the LET (and so *IMAGE-RUNNING*) always
               ;; unwinds to NIL strictly before CATCH's own extent can end.
               (let ((*debugger-hook*
                       (lambda (condition hook)
                         (declare (ignore hook))
                         (when *image-running*
                           (throw *image-stop-tag* (values (princ-to-string condition) t)))))
                     (sb-ext:*invoke-debugger-hook*
                       (lambda (condition hook)
                         (declare (ignore hook))
                         (when *image-running*
                           (throw *image-stop-tag* (values (princ-to-string condition) t))))))
                 (multiple-value-bind (result-text result-failed)
                     (catch *image-stop-tag*
                       (let ((*image-running* t))
                         ;; THUNK may itself return a second value (RUN_TESTS
                         ;; does, when the run itself answered but its tests
                         ;; did not pass): MULTIPLE-VALUE-BIND keeps it,
                         ;; where (VALUES (FUNCALL THUNK) NIL) would not.
                         (handler-case
                             (multiple-value-bind (text failed) (funcall thunk)
                               (values text failed))
                           (serious-condition (condition) (values (princ-to-string condition) t)))))
                   (finish result-text result-failed))))
             :name "lem-acp image evaluation"))
      (bt2:with-lock-held ((image-conversation-lock conversation))
        (push (cons worker #'finish) (image-conversation-workers conversation)))
      (call-in-editor session
                      (lambda () (setf area (add-area session (lambda (point) (draw-run point worker #'finish done))))))
      (bt2:make-thread
       (lambda ()
         (sleep timeout)
         (unless done
           (image-stop-worker worker #'finish
                               (format nil "Stopped: it ran for more than ~D second~:P." timeout))))
       :name "lem-acp image timeout")
      (bt2:with-lock-held (lock)
        (loop :until done :do (bt2:condition-wait cv lock :timeout 1)))
      (bt2:with-lock-held ((image-conversation-lock conversation))
        (setf (image-conversation-workers conversation)
              (remove worker (image-conversation-workers conversation) :key #'car)))
      (call-in-editor session (lambda () (when area (redraw-area area))))
      (values text failed))))

(defun image-begin-pending (conversation)
  "True, and counted, if CONVERSATION has fewer than *MAX-PENDING* questions
waiting or evaluations running already; NIL, uncounted, otherwise."
  (bt2:with-lock-held ((image-conversation-lock conversation))
    (when (< (image-conversation-pending conversation) *max-pending*)
      (incf (image-conversation-pending conversation))
      t)))

(defun image-end-pending (conversation)
  (bt2:with-lock-held ((image-conversation-lock conversation))
    (decf (image-conversation-pending conversation))))

(defun image-ask-and-run (session conversation title lines thunk &key allow-always (timeout *evaluation-timeout*))
  "Ask SESSION's user about TITLE and LINES (strings, or (text . attribute));
run THUNK, with a time limit, only if they allow it. Only ALLOW-ALWAYS lets the
answer be remembered for the rest of this conversation."
  (flet ((run-now ()
           ;; SESSION-OPEN-P again: time passed since the top-level check in
           ;; IMAGE-CALL-TOOL, whether waiting for a question or for "always"
           ;; to apply, and the conversation, or the agent, can have stopped
           ;; meanwhile.
           (cond
             ((not (session-open-p session)) (values "This conversation has ended." t))
             ((or (session-muted-p session) (session-cancelled-p session))
              (values "The user stopped this conversation." t))
             (t (run-with-limit session conversation thunk timeout)))))
    (if (not (image-begin-pending conversation))
        (values (format nil "Too many evaluations (~D) are already waiting or running in this conversation; answer or wait for one first." *max-pending*)
                t)
        (unwind-protect
             (cond
               ((and allow-always (image-approved-p session))
                (run-now))
               (t
                (let ((lock (bt2:make-lock :name "lem-acp image question"))
                      (cv (bt2:make-condition-variable :name "lem-acp image question"))
                      (done nil) (chosen nil))
                  (call-in-editor
                   session
                   (lambda ()
                     (ask session title
                          (squeeze-lines (mapcar (lambda (line) (if (consp line) line (cons line nil))) lines))
                          (append (list (make-option :label "Run once" :value :once))
                                  (when allow-always
                                    (list (make-option :label "Always run any code in this conversation"
                                                       :value :always)))
                                  (list (make-option :label "No" :value nil)))
                          (lambda (value)
                            (when (and allow-always (eq value :always)) (image-approve-always session))
                            (bt2:with-lock-held (lock)
                              (setf done t chosen value)
                              (bt2:condition-notify cv))))))
                  (bt2:with-lock-held (lock)
                    (loop :until (or done (not (session-open-p session)))
                          :do (bt2:condition-wait cv lock :timeout 1)))
                  (cond
                    ((not (session-open-p session)) (values "This conversation has ended." t))
                    ((and done chosen) (run-now))
                    (t (values "The user did not allow it." t))))))
          (image-end-pending conversation)))))

;;; Reading code safely: a size and nesting limit checked on the text itself
;;; (so nothing can make the reader itself run out of stack before anyone
;;; said yes), no #S (which can run a structure's initforms) and no #. (which
;;; *READ-EVAL* NIL already refuses), and a scratch package of its own per
;;; conversation, so an UNQUALIFIED name an agent never meant to define is
;;; read there, not into lem-user, lem-acp or cl-user. Once the user has
;;; already said yes, code that explicitly names another package (as plain
;;; Lisp always can: lem-user::foo, say) still interns there, same as typing
;;; it at any other Lisp's REPL would; that is not this file's to prevent.

(defun code-too-deep-p (text)
  (let ((depth 0) (in-string nil) (escaped nil))
    (loop :for character :across text
          :do (cond (escaped (setf escaped nil))
                    (in-string (case character
                                 (#\\ (setf escaped t))
                                 (#\" (setf in-string nil))))
                    (t (case character
                         (#\" (setf in-string t))
                         (#\( (when (< *code-depth-limit* (incf depth)) (return t)))
                         (#\) (decf depth))))))))

(defun check-code (text)
  (cond ((< *code-limit* (length text))
         (error "Too long: more than ~D characters" *code-limit*))
        ((code-too-deep-p text)
         (error "Too deeply nested: more than ~D parentheses" *code-depth-limit*)))
  text)

(defun sandboxed-readtable ()
  (let ((table (copy-readtable nil)))
    (set-dispatch-macro-character
     #\# #\S
     (lambda (stream subchar argument)
       (declare (ignore stream subchar argument))
       (error "#S is not read here: it can run a structure's own initforms"))
     table)
    table))

(defparameter *sandboxed-readtable* (sandboxed-readtable))

(defun image-package (conversation)
  "Where EVALUATE and MACROEXPAND read and run code for CONVERSATION: not
lem-user, cl-user or lem-acp, so a name an agent never meant to define does not
outlive this one conversation, or collide with another one's."
  ;; Locked: two calls at once (two tool calls racing) could otherwise each
  ;; make their own package, with one never reachable again to be deleted.
  (bt2:with-lock-held ((image-conversation-lock conversation))
    (or (image-conversation-package conversation)
        (setf (image-conversation-package conversation)
              ;; LEM-USER :USEs :CL and :LEM but exports nothing of its own, and
              ;; :USE is not transitive: a package that only :USEs LEM-USER would
              ;; inherit none of that, and read "+" or "write-line" as new
              ;; symbols of its own instead of CL:+ or CL:WRITE-LINE.
              (make-package (format nil "LEM-ACP-IMAGE-~A-~A" (sb-posix:getpid) (new-token 4))
                            :use (list :cl :lem :lem-user))))))

(defun read-forms (conversation text &key (limit nil))
  "The forms in TEXT, checked and read safely, in CONVERSATION's own package.
With LIMIT, at most that many forms (for MACROEXPAND, exactly one)."
  (check-code text)
  (let ((*package* (image-package conversation))
        (*read-eval* nil)
        (*readtable* *sandboxed-readtable*))
    (with-input-from-string (in text)
      (loop :with forms := '()
            ;; Checked before reading the next form: with a LIMIT, nothing
            ;; past it is even read, let alone run.
            :until (and limit (= limit (length forms)))
            :do (let ((form (read in nil in)))
                  (when (eq form in) (return (nreverse forms)))
                  (push form forms))
            :finally (return (nreverse forms))))))

;;; Running code with everything it could reach from the chat cut off, and
;;; what it prints or returns capped.

(defclass limited-output-stream (sb-gray:fundamental-character-output-stream)
  ((sink :initarg :sink :reader limited-output-sink)
   (limit :initarg :limit :reader limited-output-limit)
   (count :initform 0 :accessor limited-output-count)
   (tail-buffer :initarg :tail-buffer :initform nil :reader limited-output-tail-buffer)
   (tail-index :initform 0 :accessor limited-output-tail-index)
   (tail-written :initform 0 :accessor limited-output-tail-written)
   (stop-tag :initarg :stop-tag :initform nil :reader limited-output-stop-tag))
  (:documentation
   "A character output stream that keeps only the first LIMIT characters
written to it (plus, with TAIL-BUFFER, a fixed-size ring of the last few
thousand, for a long RUN_TESTS whose own pass-or-fail line is at the very
end): what is dropped past LIMIT is not stored, so memory stays bounded, but
dropping it does not stop the code doing the printing — only the time limit
or [Stop] can end a loop that never stops printing. STOP-TAG is for the one
other use, printing a value that has already been fully computed (see
PRINT-VALUE-LIMITED): there, nothing is still running, so going on too long
can just THROW and stop the PRINT call itself, rather than merely drop what
comes after."))

(defmethod sb-gray:stream-write-char ((stream limited-output-stream) character)
  (cond
    ((<= (incf (limited-output-count stream)) (limited-output-limit stream))
     (write-char character (limited-output-sink stream)))
    ((limited-output-stop-tag stream) (throw (limited-output-stop-tag stream) nil))
    (t (let ((tail (limited-output-tail-buffer stream)))
         (when tail
           (setf (char tail (limited-output-tail-index stream)) character)
           (setf (limited-output-tail-index stream)
                 (mod (1+ (limited-output-tail-index stream)) (length tail)))
           (incf (limited-output-tail-written stream))))))
  character)

(defmethod sb-gray:stream-line-column ((stream limited-output-stream))
  (declare (ignore stream))
  nil)

(defun make-limited-output (&key tail-size stop-tag)
  (make-instance 'limited-output-stream
                 :sink (make-string-output-stream) :limit *output-limit*
                 :tail-buffer (and tail-size (plusp tail-size) (make-string tail-size))
                 :stop-tag stop-tag))

(defun limited-output-text (stream)
  (get-output-stream-string (limited-output-sink stream)))

(defun limited-output-tail-text (stream)
  "The last characters written to STREAM past its own LIMIT, oldest first: all
of it, if the tail buffer has not even filled once yet; NIL with no tail
buffer at all."
  (let ((tail (limited-output-tail-buffer stream)))
    (and tail
         (let ((written (limited-output-tail-written stream)))
           (if (< written (length tail))
               (subseq tail 0 written)
               (let ((index (limited-output-tail-index stream)))
                 (concatenate 'string (subseq tail index) (subseq tail 0 index))))))))

(defun captured-output (stream head)
  "The text STREAM captured: HEAD (its own LIMITED-OUTPUT-TEXT) alone when
nothing was cut, or HEAD and STREAM's own kept tail together when more than
its LIMIT was written. Says nothing about what is missing in between —
whether, and how much, the whole reply built from this still needs cutting
to fit is LIMIT-OUTPUT's own, single job, applied once, not here."
  (if (<= (limited-output-count stream) (limited-output-limit stream))
      head
      (concatenate 'string head (or (limited-output-tail-text stream) ""))))

(defmacro with-safe-io ((output &key tail-size) &body body)
  `(let* ((,output (make-limited-output :tail-size ,tail-size))
          (*standard-output* ,output)
          (*error-output* ,output)
          (*trace-output* ,output)
          (*standard-input* (make-string-input-stream ""))
          (*query-io* (make-two-way-stream (make-string-input-stream "") ,output))
          (*debug-io* (make-two-way-stream (make-string-input-stream "") ,output))
          (*terminal-io* (make-two-way-stream (make-string-input-stream "") ,output)))
     ,@body))

(defun limit-output (text)
  "TEXT, cut to *OUTPUT-LIMIT* characters if it is any longer — kept from the
END, not the start: a result (a Value:, or whether a RUN_TESTS run passed) is
almost always there, not at the front. The one place the whole reply is cut,
so a tool's own, earlier care to keep its OUTPUT's own end (see CAPTURED-
OUTPUT) is not undone by being cut again, from the front, here."
  (if (<= (length text) *output-limit*)
      text
      (format nil "... (~D characters cut; this is the end) ...~%~A"
              (- (length text) *output-limit*)
              (subseq text (- (length text) *output-limit*)))))

(defun call-with-limited-print (function)
  "Call FUNCTION with one argument, a stream: writing to it past *OUTPUT-
LIMIT* characters THROWs and stops FUNCTION right there, rather than merely
dropping what comes after the way LIMITED-OUTPUT-STREAM's ordinary use does.
For PRINT-VALUE-LIMITED and IMAGE-MACROEXPAND-THUNK's own printing, both of
an already fully-computed value: nothing is still running there for dropping,
rather than stopping, to protect — only the PRINT call's own unbounded cost
needs a limit. Returns the text written, noted as cut short if it was."
  (let ((output (make-limited-output :stop-tag *value-print-stop-tag*)))
    (catch *value-print-stop-tag* (funcall function output))
    (let ((text (limited-output-text output)))
      (if (<= (limited-output-count output) (limited-output-limit output))
          text
          (format nil "~A... (too large to print in full)" text)))))

(defun print-value-limited (value)
  "VALUE, printed for reading (the way ~S/PRIN1 would), stopped early rather
than merely cut afterward if it goes on for more than *OUTPUT-LIMIT*
characters: PRINT-LENGTH/PRINT-LEVEL bound a value's shape (how many
elements, how deep), not a huge vector's raw text — SBCL's own #* printer for
a bit vector, for one, does not stop at PRINT-LENGTH. See CALL-WITH-LIMITED-
PRINT."
  (call-with-limited-print (lambda (stream) (write value :stream stream :escape t))))

(defun format-evaluation (printed values)
  ;; For reading, not for reading back: *PRINT-READABLY* would print an
  ;; ordinary string as #A(...) merely for being adjustable, which is true of
  ;; most of Lem's. *PRINT-LENGTH*/*PRINT-LEVEL* keep one huge value from
  ;; filling the reply; *PRINT-CIRCLE* keeps a circular one from never ending.
  (let ((*print-readably* nil) (*print-circle* t) (*print-length* 200) (*print-level* 10))
    (with-output-to-string (out)
      (when (plusp (length printed))
        (format out "Printed:~%~A~%" printed))
      (if values
          (format out "Value: ~{~A~^ ~}" (mapcar #'print-value-limited values))
          (format out "No value")))))

(defun image-evaluate-thunk (conversation code)
  (lambda ()
    (let ((forms (read-forms conversation code)))
      (with-safe-io (output)
        (let ((*package* (image-package conversation))
              (values '()))
          (dolist (form forms)
            (setf values (multiple-value-list (eval form))))
          (format-evaluation (captured-output output (limited-output-text output)) values))))))

(defun image-macroexpand-thunk (conversation code)
  (lambda ()
    (let ((form (first (read-forms conversation code :limit 1))))
      (with-safe-io (output)
        (let* ((*package* (image-package conversation))
               (expansion (let ((*print-readably* nil) (*print-circle* t)
                                (*print-length* 200) (*print-level* 10))
                            (call-with-limited-print
                             (lambda (stream)
                               (write (macroexpand-1 form) :stream stream :pretty t :case :downcase)))))
               (printed (captured-output output (limited-output-text output))))
          (if (plusp (length printed))
              (format nil "Printed:~%~A~%~A" printed expansion)
              expansion))))))

(defun rove-style-failure-p (text)
  "True when TEXT contains rove's own \"N test(s) failed\" or \"N of M test(s)
failed\", for N at least 1: ASDF's TEST-OP does not itself notice this (it
only signals when the system fails to so much as load), so a failing rove
suite otherwise answers as if it had passed."
  (let ((start 0))
    (loop
      (let ((position (search "failed" text :start2 start)))
        (unless position (return nil))
        (let* ((before (string-right-trim '(#\Space #\Tab) (subseq text 0 position)))
               (words (reverse (uiop:split-string before :separator " "))))
          (when (and (>= (length words) 2)
                     (member (first words) '("test" "tests") :test #'string=)
                     (let ((count (ignore-errors (parse-integer (second words)))))
                       (and count (plusp count))))
            (return t)))
        (setf start (1+ position))))))

(defun rove-ran-nothing-p (text)
  "True when TEXT contains rove's own \"0 tests completed\", as a whole count
— not merely ending in a zero digit, the way \"400 tests completed\" would,
which a plain SEARCH for the substring \"0 tests completed\" cannot tell
apart. ROVE:RUN (unlike ROVE:RUN-SUITE, see the test system `tests/run.lisp`
itself warns about this) can answer this when a test name does not match
what was actually defined — counted as a pass by ASDF:TEST-SYSTEM, and by
ROVE-STYLE-FAILURE-P, which only looks for a failure line, even though
nothing ran at all."
  (let ((start 0))
    (loop
      (let ((position (or (search "tests completed" text :start2 start)
                           (search "test completed" text :start2 start))))
        (unless position (return nil))
        (let* ((before (string-right-trim '(#\Space #\Tab) (subseq text 0 position)))
               (words (reverse (uiop:split-string before :separator " "))))
          (when (and words (string= (first words) "0"))
            (return t)))
        (setf start (1+ position))))))

(defun image-run-tests-thunk (system-name)
  (lambda ()
    (with-safe-io (output :tail-size *output-tail-limit*)
      (handler-case (asdf:test-system system-name)
        (serious-condition (condition)
          (error "~A~%~A" (limited-output-text output) condition)))
      (let* (;; HEAD alone, kept whole, when nothing was cut; HEAD and the
             ;; kept tail together when it was, since rove's own last line —
             ;; what is shown, and what both checks below look for — is
             ;; usually the run's very last one.
             (tested (captured-output output (limited-output-text output)))
             (ran-nothing (rove-ran-nothing-p tested)))
        (values (format nil "Printed:~%~A~%~A"
                        tested
                        (if ran-nothing
                            "No test ran; read the output above."
                            "The run ended; read the output above to tell whether it passed."))
                (or ran-nothing (rove-style-failure-p tested)))))))

;;; The tools themselves

(defun image-symbol-named (name)
  ;; The FIRST colon, not the last: "lem-acp::image-describe" has two, and
  ;; cutting at the last one would leave the trailing ":" in the package's own
  ;; name, so FIND-PACKAGE would not find "lem-acp" there at all.
  (let* ((colon (position #\: name))
         (package-name (if colon (subseq name 0 colon) "LEM-USER"))
         (package (or (find-package (string-upcase package-name))
                      (error "There is no package ~A" package-name))))
    (or (find-symbol (string-upcase (string-left-trim ":" (subseq name (or colon 0)))) package)
        (error "There is no symbol ~A in ~A" name (package-name package)))))

(defun image-describe (name)
  (let* ((symbol (image-symbol-named name))
         (kinds (append (when (fboundp symbol) (list (if (macro-function symbol) "macro" "function")))
                        (when (boundp symbol) (list "variable"))
                        (when (find-class symbol nil) (list "class"))))
         (arguments (and (fboundp symbol) (not (macro-function symbol))
                        (ignore-errors (sb-introspect:function-lambda-list symbol))))
         (doc (or (documentation symbol 'function) (documentation symbol 'variable)
                  (documentation symbol 'type)))
         (files (remove-duplicates
                 (loop :for kind :in '(:function :generic-function :macro :variable :method :class)
                      :append (loop :for source :in (ignore-errors
                                                      (sb-introspect:find-definition-sources-by-name
                                                       symbol kind))
                                    :for file := (ignore-errors
                                                  (sb-introspect:definition-source-pathname source))
                                    :for name := (and file (ignore-errors (uiop:native-namestring file)))
                                    :when name :collect name))
                 :test #'string=)))
    (unless (or kinds doc files)
      (error "Nothing is bound to ~A" symbol))
    (format nil "~A~@[  (~{~A~^, ~})~]~@[~%Arguments: ~S~]~@[~%~A~]~@[~%Defined in:~{~%    ~A~}~]"
            symbol kinds arguments doc files)))

(defparameter *find-symbols-limit* 80)

(defun image-find-symbols (query)
  (let ((lines (sort (loop :for symbol :in (remove-duplicates (apropos-list query))
                           :for package := (symbol-package symbol)
                           :when package
                           :collect (format nil "~(~A:~A~)~@[  ~A~]" (package-name package) symbol
                                            (let ((doc (or (documentation symbol 'function)
                                                           (documentation symbol 'variable))))
                                              (and doc (subseq doc 0 (min 80 (or (position #\Newline doc)
                                                                                 (length doc))))))))
                    #'string<)))
    (if lines
        (format nil "~{~A~%~}~@[... and ~D more~]"
                (subseq lines 0 (min *find-symbols-limit* (length lines)))
                (and (< *find-symbols-limit* (length lines)) (- (length lines) *find-symbols-limit*)))
        "Nothing found")))

(defun ascii-alphanumeric-p (character)
  ;; ALPHANUMERICP alone accepts every alphabet's letters, not only ASCII: a
  ;; Cyrillic "е" or an invisible combining mark would pass it and still look
  ;; like plain "e" or like nothing at all once shown in the question.
  (and (< (char-code character) 128) (alphanumericp character)))

(defun valid-system-name-p (name)
  (and (stringp name) (plusp (length name)) (<= (length name) 200)
       (every (lambda (character) (or (ascii-alphanumeric-p character) (find character "-_./+"))) name)))

(defun image-call-tool (conversation name arguments)
  "The text to answer a tools/call of NAME with, and whether it is a failure.
Checked once, for every tool: the feature is on, and the conversation is not
closed, stopped or muted."
  (let ((session (image-conversation-session conversation)))
    (cond
      ((not *image-tools*)
       ;; *IMAGE-TOOLS* is a plain global, not a per-session one, so there is
       ;; no single moment it turns off to hook; clearing the approval HERE,
       ;; the next time any tool of THIS conversation is called while it is
       ;; off, is what makes "Always" not survive it being turned off and on
       ;; again, the way *IMAGE-TOOLS*'s own docstring already promises.
       (image-clear-approval session)
       (values "The image tools are off. Ask the user to turn them on with (setf lem-acp:*image-tools* t)." t))
      ((not (session-open-p session))
       (values "This conversation has ended." t))
      ((or (session-muted-p session) (session-cancelled-p session))
       (values "The user stopped this conversation." t))
      (t
       (flet ((needed (key)
                (or (and arguments (gethash key arguments))
                    (error "~A is required" key))))
         (cond
           ((equal name "evaluate")
            (let ((code (needed "code")))
              (check-code code)
              (image-ask-and-run session conversation "Evaluate this in the running Lem?"
                                 (lines code) (image-evaluate-thunk conversation code)
                                 :allow-always t :timeout *evaluation-timeout*)))
           ((equal name "describe_symbol") (values (image-describe (needed "name")) nil))
           ((equal name "macroexpand")
            (let ((code (needed "code")))
              (check-code code)
              (image-ask-and-run session conversation
                                 "Expand this macro call? Expanding can run code, the same as evaluating."
                                 (lines code) (image-macroexpand-thunk conversation code)
                                 :timeout *evaluation-timeout*)))
           ((equal name "find_symbols") (values (image-find-symbols (needed "query")) nil))
           ((equal name "run_tests")
            (let ((system (needed "system")))
              (unless (valid-system-name-p system)
                (error "Not a system name: ~A" (one-line system)))
              (image-ask-and-run session conversation
                                 (format nil "Run the tests of ~A? This compiles and loads its files first."
                                         (one-line system))
                                 (list (one-line system)) (image-run-tests-thunk system)
                                 :timeout *test-timeout*)))
           (t (values (format nil "There is no tool ~A" name) t))))))))
