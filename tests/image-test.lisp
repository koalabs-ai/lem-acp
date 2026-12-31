(uiop:define-package :lem-acp/tests/image-test
  (:use :cl :rove :lem-acp :lem-acp/client)
  (:import-from :lem-acp/tests/client-test
                :*fake-agent*))
(in-package :lem-acp/tests/image-test)

;;; Helpers, the same shapes as in chat-test.lisp but kept separate: this file
;;; also drives a real Unix socket, not only the fake agent's JSON-RPC.

(defun run-events (done-p &optional (seconds 10))
  (loop :with end := (+ (get-internal-real-time)
                        (* seconds internal-time-units-per-second))
        :until (funcall done-p)
        :do (assert (< (get-internal-real-time) end) () "Nothing happened in ~D seconds" seconds)
            (lem:receive-event 0.02)))

(defun asked-p (session)
  (lambda () (lem-acp::session-questions session)))

(defun answer-with (session label)
  (let ((question (first (lem-acp::session-questions session))))
    (lem-acp::answer session question
                     (find label (lem-acp::question-options question)
                           :key #'lem-acp::option-label :test #'string=))))

(defun text (session)
  (lem:buffer-text (lem-acp::session-buffer session)))

(defun shows-p (session string)
  (search string (text session)))

(defun say (session text)
  (lem-acp::send-prompt session text)
  (run-events (lambda () (eq :ready (lem-acp::session-state session)))))

(defun call-with-session (function)
  (lem-fake-interface:with-fake-interface ()
    (lem/common/timer:with-timer-manager (make-instance 'lem-core::lem-timer-manager)
      (uiop:with-temporary-file (:pathname marker)
        (let* ((directory (uiop:ensure-directory-pathname
                           (format nil "~A-project" (uiop:native-namestring marker))))
               (session nil))
          (ensure-directories-exist directory)
          (unwind-protect
               (progn
                 (setf session (lem-acp::open-session "fake" *fake-agent*
                                                      (uiop:native-namestring directory)
                                                      #'lem-acp::start-new))
                 (run-events (lambda () (eq :ready (lem-acp::session-state session))))
                 (funcall function session))
            (when session
              (lem-acp::close-session session)
              (lem:delete-buffer (lem-acp::session-buffer session)))
            (uiop:delete-directory-tree directory :validate t)))))))

(defmacro with-session ((session) &body body)
  `(call-with-session (lambda (,session) ,@body)))

(defun call-with-image-tools (timeout test-timeout function)
  "*IMAGE-TOOLS*, *EVALUATION-TIMEOUT* and *TEST-TIMEOUT* are read from other
threads (the socket's, and the one that evaluates), which only ever see a
special variable's global value, not a LET bound in the thread that is
testing. So this sets them for real, and puts them back after."
  (let ((old-tools lem-acp:*image-tools*)
        (old-timeout lem-acp:*evaluation-timeout*)
        (old-test-timeout lem-acp:*test-timeout*))
    (setf lem-acp:*image-tools* t)
    (when timeout (setf lem-acp:*evaluation-timeout* timeout))
    (when test-timeout (setf lem-acp:*test-timeout* test-timeout))
    (unwind-protect (funcall function)
      (setf lem-acp:*image-tools* old-tools)
      (setf lem-acp:*evaluation-timeout* old-timeout)
      (setf lem-acp:*test-timeout* old-test-timeout))))

(defmacro with-image-tools ((&key timeout test-timeout) &body body)
  `(call-with-image-tools ,timeout ,test-timeout (lambda () ,@body)))

;;; A raw client for lem-acp-image's own socket, standing in for the bridge: it
;;; checks the server's side of the protocol directly, which is where the feature
;;; actually lives. The bridge program itself is checked in THE-BRIDGE-PROGRAM.

(defun image-find (session)
  "The token and the IMAGE-CONVERSATION of SESSION, as two values."
  (bt2:with-lock-held (lem-acp::*image-registry-lock*)
    (maphash (lambda (token conversation)
               (when (eq (lem-acp::image-conversation-session conversation) session)
                 (return-from image-find (values token conversation))))
             lem-acp::*image-sessions*))
  (values nil nil))

(defun image-token-of (session)
  (or (image-find session) (error "SESSION has no token: is lem-acp:*image-tools* on?")))

(defun image-connect (token)
  (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (sb-bsd-sockets:socket-connect socket lem-acp::*image-socket-path*)
    (let ((stream (sb-bsd-sockets:socket-make-stream
                   socket :input t :output t :buffering :full :external-format :utf-8)))
      (write-line (or token "") stream)
      (finish-output stream)
      stream)))

(defun image-send (stream id method &optional params)
  ;; IGNORE-ERRORS: a few tests write to a connection the server has already
  ;; refused or closed, on purpose, to see that nothing answers.
  (ignore-errors
   (write-line (to-json (object "jsonrpc" "2.0" "id" id "method" method "params" (or params (object))))
              stream)
   (finish-output stream)))

(defun image-reply (stream)
  "A function that returns the next line from STREAM once it arrives, or :EOF."
  (let ((cell (list nil)) (lock (bt2:make-lock :name "image-test reply")))
    (bt2:make-thread (lambda ()
                       (let ((line (ignore-errors (read-line stream nil nil))))
                         (bt2:with-lock-held (lock) (setf (car cell) (or line :eof))))))
    (lambda () (bt2:with-lock-held (lock) (car cell)))))

(defun call-tool (stream id name arguments)
  "Send a tools/call and return a function that gives the parsed reply once it comes."
  (let ((next (image-reply stream)))
    (image-send stream id "tools/call" (object "name" name "arguments" arguments))
    next))

(defun tool-text (reply)
  (ref (first (ref (yason:parse reply) "result" "content")) "text"))

(defun tool-failed-p (reply)
  (ref (yason:parse reply) "result" "isError"))

(defun click-button (buffer label)
  (let* ((offset (search label (lem:buffer-text buffer))))
    (unless offset (error "No button [~A] is shown" label))
    (lem:with-point ((point (lem:buffer-start-point buffer)))
      (lem:character-offset point (1+ offset))
      (let ((button (or (lem/button:button-at point) (error "No button at that point"))))
        (lem/button:button-action button)))))

;;; Tests

(deftest the-real-default-is-off
  (testing "checked without this file's own LET or SETF having touched it"
    (ok (null lem-acp:*image-tools*))))

(deftest off-by-default
  (with-session (session)
    (testing "nothing is offered"
      (ok (null (lem-acp::image-mcp-servers session))))
    (testing "and calling a tool directly still gives a clear refusal, for every tool"
      (let ((conversation (lem-acp::make-image-conversation :session session)))
        (dolist (name '("evaluate" "describe_symbol" "macroexpand" "find_symbols" "run_tests"))
          (multiple-value-bind (text failed)
              (lem-acp::image-call-tool conversation name (object "code" "1" "name" "cl:car"
                                                                   "query" "a" "system" "x"))
            (ok failed)
            (ok (search "off" text))))
        (ok (null (lem-acp::session-questions session)))))))

(deftest offering-the-tools
  (with-image-tools ()
    (with-session (session)
      (multiple-value-bind (token conversation) (image-find session)
        (testing "a conversation is registered, with its own private file"
          (ok token)
          (ok (probe-file (lem-acp::image-conversation-file-path conversation)))
          (with-open-file (in (lem-acp::image-conversation-file-path conversation))
            (let ((socket-line (read-line in)) (file-token (read-line in)))
              (ok (equal socket-line lem-acp::*image-socket-path*))
              (ok (equal file-token token))
              (ok (= #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat
                                                               (lem-acp::image-conversation-file-path
                                                                conversation))))))))
          (ok (probe-file (lem-acp::image-bridge-path))))))))

(deftest offered-to-the-agent
  (with-image-tools ()
    (with-session (session)
      (multiple-value-bind (token conversation) (image-find session)
        (testing "the agent sees the tool server, but never the token itself"
          (say session "mcp")
          (ok (shows-p session "lem-acp-image"))
          (ok (shows-p session (lem-acp::image-conversation-file-path conversation)))
          (ok (not (shows-p session token))))))))

(deftest looking-things-up
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (testing "describe_symbol answers at once, without a question"
          (let ((reply (call-tool stream 1 "describe_symbol" (object "name" "cl:mapcar"))))
            (run-events (lambda () (funcall reply)))
            (ok (search "function" (tool-text (funcall reply))))
            (ok (not (tool-failed-p (funcall reply))))
            (ok (null (lem-acp::session-questions session)))))
        (testing "an unknown symbol fails cleanly"
          (let ((reply (call-tool stream 2 "describe_symbol" (object "name" "no-such:symbol-xyz"))))
            (run-events (lambda () (funcall reply)))
            (ok (tool-failed-p (funcall reply)))))
        (testing "find_symbols, without a question"
          (let ((reply (call-tool stream 3 "find_symbols" (object "query" "image-tools"))))
            (run-events (lambda () (funcall reply)))
            (ok (search "image-tools" (tool-text (funcall reply))))))
        (ok (null (lem-acp::session-questions session)))))))

;;; macroexpand must ask too, and read only after the yes.

(deftest macroexpand-asks-every-time
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token))
             (marker (format nil "/tmp/lem-acp-image-test-~A" (lem-acp::new-token 4)))
             ;; The macro's test clause IS the side
             ;; effect, evaluated by UIOP:OS-COND while deciding what to expand to.
             (pwning-code (format nil "(uiop:os-cond ((with-open-file (o ~S :direction :output) (write-line \"ran\" o)) :pwned))"
                                  marker)))
        (ignore-errors (delete-file marker))
        (unwind-protect
             (progn
               (testing "a macro whose expander has a side effect does nothing before the yes"
                 (let ((reply (call-tool stream 1 "macroexpand" (object "code" pwning-code))))
                   (run-events (asked-p session))
                   (ok (shows-p session "Expand this macro"))
                   (ok (not (probe-file marker)))
                   (answer-with session "No")
                   (run-events (lambda () (funcall reply)))
                   (ok (tool-failed-p (funcall reply)))
                   (ok (not (probe-file marker)))))
               (testing "approving runs the macro's own code, and reads the text only then"
                 (let ((reply (call-tool stream 2 "macroexpand" (object "code" pwning-code))))
                   (run-events (asked-p session))
                   (answer-with session "Run once")
                   (run-events (lambda () (funcall reply)))
                   (ok (not (tool-failed-p (funcall reply))))
                   (ok (probe-file marker))))
               (testing "an ordinary expansion still works"
                 (let ((reply (call-tool stream 3 "macroexpand" (object "code" "(incf x)"))))
                   (run-events (asked-p session))
                   (answer-with session "Run once")
                   (run-events (lambda () (funcall reply)))
                   (let ((text (tool-text (funcall reply))))
                     (ok (or (search "setq" text) (search "setf" text))))))
               (testing "macroexpand is never offered \"always\", even after evaluate's"
                 (let ((reply (call-tool stream 4 "evaluate" (object "code" "1"))))
                   (run-events (asked-p session))
                   (answer-with session "Always run any code in this conversation")
                   (run-events (lambda () (funcall reply))))
                 (let ((reply (call-tool stream 5 "macroexpand" (object "code" "(incf y)"))))
                   (run-events (asked-p session))
                   (ok (null (find "Always run any code in this conversation"
                                   (lem-acp::question-options (first (lem-acp::session-questions session)))
                                   :key #'lem-acp::option-label :test #'string=)))
                   (answer-with session "No")
                   (run-events (lambda () (funcall reply))))))
          (ignore-errors (delete-file marker)))))))

(deftest sharp-dot-is-refused-everywhere
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (testing "evaluate"
          (let ((reply (call-tool stream 1 "evaluate" (object "code" "#.(quote 1)"))))
            (run-events (asked-p session))
            (answer-with session "Run once")
            (run-events (lambda () (funcall reply)))
            (ok (tool-failed-p (funcall reply)))))
        (testing "macroexpand"
          (let ((reply (call-tool stream 2 "macroexpand" (object "code" "#.(quote (foo))"))))
            (run-events (asked-p session))
            (answer-with session "Run once")
            (run-events (lambda () (funcall reply)))
            (ok (tool-failed-p (funcall reply)))))
        (testing "a struct reader does not run its initforms"
          (let ((reply (call-tool stream 3 "evaluate" (object "code" "#S(random-structure-name-xyz)"))))
            (run-events (asked-p session))
            (answer-with session "Run once")
            (run-events (lambda () (funcall reply)))
            (ok (tool-failed-p (funcall reply)))))
        (testing "an unknown name read by evaluate does not linger in lem-user"
          (let ((reply (call-tool stream 4 "evaluate" (object "code" "(some-name-nobody-defined-xyz 1)"))))
            (run-events (asked-p session))
            (answer-with session "Run once")
            (run-events (lambda () (funcall reply)))
            (ok (tool-failed-p (funcall reply)))
            (ok (not (find-symbol "SOME-NAME-NOBODY-DEFINED-XYZ" :lem-user)))
            (ok (not (find-symbol "SOME-NAME-NOBODY-DEFINED-XYZ" :cl-user)))
            (ok (not (find-symbol "SOME-NAME-NOBODY-DEFINED-XYZ" :lem-acp)))))))))

;;; "Always" must not outlive the conversation; the token and any open
;;; connection are dropped as soon as it ends, not lazily.

(deftest always-does-not-outlive-the-conversation
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (let ((reply (call-tool stream 1 "evaluate" (object "code" "(+ 1 1)"))))
          (run-events (asked-p session))
          (answer-with session "Always run any code in this conversation")
          (run-events (lambda () (funcall reply))))
        (lem-acp::end-session session "Closed for the test.")
        (testing "the token is dropped"
          (ok (null (nth-value 1 (image-find session)))))
        (testing "the open connection is closed, not left for \"always\" to keep answering"
          (let ((closed (image-reply stream)))
            (run-events (lambda () (funcall closed)) 5)
            (ok (eq :eof (funcall closed)))))
        ;; CLOSE, not left for a finalizer: a finalizer for this socket can
        ;; run at any later point, including after a new socket below has
        ;; reused the same file descriptor number, closing that one instead.
        (ignore-errors (close stream :abort t))
        (testing "a fresh connection with the old token gets nothing back"
          (let* ((stream2 (image-connect token))
                 (reply2 (call-tool stream2 1 "describe_symbol" (object "name" "cl:car"))))
            (run-events (lambda () (funcall reply2)) 15)
            (ok (eq :eof (funcall reply2)))))))))

(deftest unknown-tokens-get-no-answer
  (with-image-tools ()
    (with-session (session)
      (declare (ignore session))
      (testing "an empty token"
        (let* ((stream (image-connect ""))
               (reply (call-tool stream 1 "describe_symbol" (object "name" "cl:car"))))
          (run-events (lambda () (funcall reply)) 5)
          (ok (eq :eof (funcall reply)))))
      (testing "a token nobody minted"
        (let* ((stream (image-connect "not-a-real-token"))
               (reply (call-tool stream 1 "describe_symbol" (object "name" "cl:car"))))
          (run-events (lambda () (funcall reply)) 5)
          (ok (eq :eof (funcall reply))))))))

;;; Stopping the agent stops its evaluations too; a muted or cancelled
;;; conversation refuses new tool calls outright.

(deftest cancel-turn-stops-a-running-evaluation
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (lem-acp::send-prompt session "slow")
        (run-events (lambda () (eq :working (lem-acp::session-state session))))
        (let ((reply (call-tool stream 1 "evaluate" (object "code" "(sleep 30)"))))
          (run-events (asked-p session))
          (answer-with session "Run once")
          (run-events (lambda () (shows-p session "Running...")))
          (lem-acp::cancel-turn session)
          (run-events (lambda () (funcall reply)) 6)
          (ok (tool-failed-p (funcall reply)))
          (ok (search "stop" (tool-text (funcall reply)))))
        (run-events (lambda () (not (eq :working (lem-acp::session-state session)))) 6)))))

(deftest muted-or-cancelled-refuses-new-calls
  (with-image-tools ()
    (with-session (session)
      (multiple-value-bind (token conversation) (image-find session)
        (testing "cancelled"
          (setf (lem-acp::session-cancelled-p session) t)
          (multiple-value-bind (text failed) (lem-acp::image-call-tool conversation "describe_symbol"
                                                                        (object "name" "cl:car"))
            (ok failed)
            (ok (search "stopped" text)))
          (setf (lem-acp::session-cancelled-p session) nil))
        (testing "muted"
          (setf (lem-acp::session-muted-p session) t)
          (multiple-value-bind (text failed) (lem-acp::image-call-tool conversation "describe_symbol"
                                                                        (object "name" "cl:car"))
            (ok failed)
            (ok (search "stopped" text)))
          (ok (null (lem-acp::session-questions session))))))))

;;; run_tests' system name cannot forge the question, and the question says
;;; what the tool really does.

(deftest run-tests-system-name-is-validated
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (testing "a newline cannot add invented lines to the question"
          (let ((reply (call-tool stream 1 "run_tests" (object "system" (format nil "x~%INVENTED LINE")))))
            (run-events (lambda () (funcall reply)))
            (ok (tool-failed-p (funcall reply)))
            (ok (null (lem-acp::session-questions session)))))
        (testing "a hidden-direction character does not reach the screen"
          (let ((reply (call-tool stream 2 "run_tests"
                                  (object "system" (format nil "x~Ay" (code-char #x202E))))))
            (run-events (lambda () (funcall reply)))
            (ok (tool-failed-p (funcall reply)))))
        (testing "an ordinary name still asks, and says what it does"
          (call-tool stream 3 "run_tests" (object "system" "lem-acp-no-such-system-xyz"))
          (run-events (asked-p session))
          (ok (shows-p session "compiles and loads"))
          (answer-with session "No"))))))

;;; evaluate's code cannot be pushed out of sight.

(deftest evaluate-question-cannot-hide-the-code
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token))
             (code (format nil "(+ 1 2)~%~A~A(+ 100 1)"
                           (make-string 40 :initial-element #\Newline)
                           (make-string 200 :initial-element #\Space))))
        (let ((reply (call-tool stream 1 "evaluate" (object "code" code))))
          (run-events (asked-p session))
          (ok (shows-p session "empty lines)"))
          (ok (shows-p session "spaces)"))
          (ok (not (search (make-string 200 :initial-element #\Space) (text session))))
          (answer-with session "Run once")
          (run-events (lambda () (funcall reply)))
          (ok (search "Value: 101" (tool-text (funcall reply)))))))))

;;; Input that could break the editor.

(deftest macroexpand-with-pathological-nesting-gets-an-answer
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token))
             (code (format nil "~A" (make-string 300000 :initial-element #\())))
        (let ((reply (call-tool stream 1 "macroexpand" (object "code" code))))
          (run-events (lambda () (funcall reply)) 10)
          (ok (tool-failed-p (funcall reply)))
          (ok (null (lem-acp::session-questions session))))
        (testing "the editor is still alive: an ordinary call still answers"
          (let ((reply (call-tool stream 2 "describe_symbol" (object "name" "cl:car"))))
            (run-events (lambda () (funcall reply)))
            (ok (not (tool-failed-p (funcall reply))))))))))

(deftest macroexpand-with-a-circular-quoted-list-does-not-hang
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (let ((reply (call-tool stream 1 "macroexpand"
                                (object "code" "(when t (quote #1=(a . #1#)))"))))
          (run-events (asked-p session))
          (answer-with session "Run once")
          (run-events (lambda () (funcall reply)) 8)
          (ok (not (tool-failed-p (funcall reply)))))))))

(deftest endless-recursion-gets-an-answer
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (let ((reply (call-tool stream 1 "evaluate"
                                (object "code" "(labels ((f (n) (1+ (f n)))) (f 1))"))))
          (run-events (asked-p session))
          (answer-with session "Run once")
          (run-events (lambda () (funcall reply)) 8)
          (ok (tool-failed-p (funcall reply))))
        (testing "the editor is still alive"
          (let ((reply (call-tool stream 2 "describe_symbol" (object "name" "cl:car"))))
            (run-events (lambda () (funcall reply)))
            (ok (not (tool-failed-p (funcall reply))))))))))

(deftest deeply-nested-json-is-ignored-not-fatal
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token))
             (junk (format nil "~A~A" (make-string 2000 :initial-element #\[)
                           (make-string 2000 :initial-element #\]))))
        (write-line (format nil "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\"params\":{\"name\":\"describe_symbol\",\"arguments\":~A}}"
                            junk)
                   stream)
        (finish-output stream)
        (testing "the connection and the editor are still alive"
          (let ((reply (call-tool stream 2 "describe_symbol" (object "name" "cl:car"))))
            (run-events (lambda () (funcall reply)) 5)
            (ok (not (tool-failed-p (funcall reply))))))))))

(deftest a-loop-that-swallows-conditions-is-still-stopped
  (with-image-tools (:timeout 1)
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (let ((reply (call-tool stream 1 "evaluate"
                                (object "code" "(loop (ignore-errors (sleep 0.05)))"))))
          (run-events (asked-p session))
          (answer-with session "Run once")
          (run-events (lambda () (funcall reply)) 8)
          (ok (tool-failed-p (funcall reply)))
          (ok (search "more than" (tool-text (funcall reply)))))))))

(deftest output-is-capped
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (let ((reply (call-tool stream 1 "evaluate" (object "code" "(make-list 3000000)"))))
          (run-events (asked-p session))
          (answer-with session "Run once")
          (run-events (lambda () (funcall reply)) 8)
          (ok (< (length (tool-text (funcall reply))) 100000)))))))

(deftest read-line-does-not-take-the-users-keys
  (with-image-tools (:timeout 5)
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (let ((reply (call-tool stream 1 "evaluate" (object "code" "(read-line)"))))
          (run-events (asked-p session))
          (answer-with session "Run once")
          (run-events (lambda () (funcall reply)) 8)
          (ok (tool-failed-p (funcall reply))))))))

;;; run_tests' answer is honest, and has its own, longer limit.

(defun define-fake-test-system (name directory)
  "A tiny ASDF system whose test-op prints a failure and returns normally,
without signalling: this is what a rove-based system looks like to ASDF when
its own tests fail (ASDF does not look at what the test framework returned)."
  (let ((asd (merge-pathnames (format nil "~(~A~).asd" name) directory)))
    (ensure-directories-exist directory)
    (with-open-file (out asd :direction :output :if-exists :supersede)
      (format out "(asdf:defsystem ~S :components ())~%" name)
      (format out "(defmethod asdf:perform ((op asdf:test-op) (c (eql (asdf:find-system ~S))))~%  (format t \"1 test failed. - BAD~~%\"))~%"
              name name))
    (asdf:load-asd asd)
    name))

(deftest run-tests-reports-honestly
  (with-image-tools ()
    (with-session (session)
      (let* ((directory (format nil "/tmp/lem-acp-image-test-fake-~A/" (lem-acp::new-token 4)))
             (name (define-fake-test-system "lem-acp-image-test-fake" directory))
             (token (image-token-of session))
             (stream (image-connect token)))
        (unwind-protect
             (let ((reply (call-tool stream 1 "run_tests" (object "system" name))))
               (run-events (asked-p session))
               (answer-with session "Run once")
               (run-events (lambda () (funcall reply)) 15)
               (let ((text (tool-text (funcall reply))))
                 (ok (search "BAD" text))
                 (ok (search "read the output above" text))
                 (ok (not (search "Tests passed." text)))))
          (ignore-errors (asdf:clear-system name))
          (ignore-errors (uiop:delete-directory-tree (uiop:ensure-directory-pathname directory)
                                                     :validate t)))))))

(deftest run-tests-has-its-own-longer-limit
  (with-image-tools (:timeout 0.2 :test-timeout 10)
    (with-session (session)
      (let* ((directory (format nil "/tmp/lem-acp-image-test-slow-~A/" (lem-acp::new-token 4)))
             (asd (merge-pathnames "lem-acp-image-test-slow.asd" directory))
             (token (image-token-of session))
             (stream (image-connect token)))
        (ensure-directories-exist directory)
        (with-open-file (out asd :direction :output :if-exists :supersede)
          (format out "(asdf:defsystem \"lem-acp-image-test-slow\" :components ())~%")
          (format out "(defmethod asdf:perform ((op asdf:test-op) (c (eql (asdf:find-system \"lem-acp-image-test-slow\"))))~%  (sleep 1) (format t \"ok~~%\"))~%"))
        (asdf:load-asd asd)
        (unwind-protect
             (let ((reply (call-tool stream 1 "run_tests" (object "system" "lem-acp-image-test-slow"))))
               (run-events (asked-p session))
               (answer-with session "Run once")
               (run-events (lambda () (funcall reply)) 15)
               (testing "not cut by the short *evaluation-timeout*: it used *test-timeout*"
                 (ok (not (tool-failed-p (funcall reply))))
                 (ok (search "read the output above" (tool-text (funcall reply))))))
          (ignore-errors (asdf:clear-system "lem-acp-image-test-slow"))
          (ignore-errors (uiop:delete-directory-tree (uiop:ensure-directory-pathname directory)
                                                     :validate t)))))))

;;; The bridge needs nothing from the environment but PATH.

(deftest the-bridge-program
  (with-image-tools ()
    (with-session (session)
      (multiple-value-bind (token conversation) (image-find session)
        (declare (ignore token))
        (let* ((stripped (list (format nil "PATH=~A" (uiop:getenv "PATH"))
                               (format nil "HOME=~A" (or (uiop:getenv "HOME") "/tmp")))))
          (let ((bridge (uiop:launch-program
                        (list "sbcl" "--script" (lem-acp::image-bridge-path)
                              (lem-acp::image-conversation-file-path conversation))
                        :input :stream :output :stream :error-output :stream
                        :environment stripped
                        :external-format '(:utf-8 :replacement #\?))))
            (unwind-protect
                 (let ((reply (image-reply (uiop:process-info-output bridge))))
                   (write-line (to-json (object "jsonrpc" "2.0" "id" 1 "method" "tools/list"))
                              (uiop:process-info-input bridge))
                   (finish-output (uiop:process-info-input bridge))
                   (run-events (lambda () (funcall reply)))
                   (ok (search "evaluate" (funcall reply)))
                   (ok (search "describe_symbol" (funcall reply))))
              (ignore-errors (close (uiop:process-info-input bridge)))
              (ignore-errors (uiop:terminate-process bridge)))))))))

;;; No XDG_RUNTIME_DIR, no crash.

(deftest no-xdg-runtime-dir-disables-the-tools-with-a-note
  (let ((old (uiop:getenv "XDG_RUNTIME_DIR")))
    (sb-posix:unsetenv "XDG_RUNTIME_DIR")
    (unwind-protect
         (with-image-tools ()
           (with-session (session)
             (testing "no server offered, a note explains why, the conversation still works"
               (ok (null (lem-acp::image-mcp-servers session)))
               (ok (shows-p session "could not start"))
               (say session "hello")
               (ok (shows-p session "Hello there")))))
      (when old (sb-posix:setenv "XDG_RUNTIME_DIR" old 1)))))

;;; Turning the feature off mid-connection stops answering at once.

(deftest turning-it-off-stops-an-open-connection
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        ;; A global SETF, not a LET: the connection is answered from another
        ;; thread, which only ever sees a special variable's global value.
        (setf lem-acp:*image-tools* nil)
        (unwind-protect
             (let ((reply (call-tool stream 1 "describe_symbol" (object "name" "cl:car"))))
               (run-events (lambda () (funcall reply)))
               (ok (tool-failed-p (funcall reply)))
               (ok (search "off" (tool-text (funcall reply)))))
          (setf lem-acp:*image-tools* t))))))

;;; Stale sockets and auth files from a Lem that did not exit cleanly are
;;; removed, not kept forever.

(deftest stale-files-are-cleaned-up
  (with-image-tools ()
    (with-session (session)
      (declare (ignore session))
      ;; The real socket and auth files of THIS living Lem must survive, not
      ;; just a dead process's that happens to share a name's shape.
      (let* ((directory (lem-acp::image-socket-directory))
             (dead-sock (format nil "~Aimage-999999999.sock" (uiop:native-namestring directory)))
             (dead-auth (format nil "~Aimage-999999999-aaaa.auth" (uiop:native-namestring directory)))
             (alive-auth (format nil "~Aimage-~D-bbbb.auth" (uiop:native-namestring directory)
                                 (sb-posix:getpid))))
        (dolist (path (list dead-sock dead-auth alive-auth))
          (with-open-file (out path :direction :output :if-exists :supersede) (write-string "x" out)))
        (unwind-protect
             (progn
               (lem-acp::clean-stale-files directory)
               (ok (not (probe-file dead-sock)))
               (ok (not (probe-file dead-auth)))
               (ok (probe-file alive-auth))
               (ok (probe-file lem-acp::*image-socket-path*)))
          (dolist (path (list dead-sock dead-auth alive-auth))
            (ignore-errors (delete-file path))))))))

;;; Evaluating, the time limit and [Stop].

(deftest evaluating
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (testing "it asks first, showing the whole form"
          (let ((reply (call-tool stream 1 "evaluate" (object "code" "(+ 1 2)"))))
            (run-events (asked-p session))
            (ok (shows-p session "Evaluate this"))
            (ok (shows-p session "(+ 1 2)"))
            (answer-with session "Run once")
            (run-events (lambda () (funcall reply)))
            (ok (search "Value: 3" (tool-text (funcall reply))))
            (ok (not (tool-failed-p (funcall reply))))))
        (testing "printed output comes back too"
          (let ((reply (call-tool stream 2 "evaluate" (object "code" "(format t \"hi~%\")"))))
            (run-events (asked-p session))
            (answer-with session "Run once")
            (run-events (lambda () (funcall reply)))
            (ok (search "Printed:" (tool-text (funcall reply))))
            (ok (search "hi" (tool-text (funcall reply))))))
        (testing "an error comes back as text, not as a crash"
          (let ((reply (call-tool stream 3 "evaluate" (object "code" "(error \"boom\")"))))
            (run-events (asked-p session))
            (answer-with session "Run once")
            (run-events (lambda () (funcall reply)))
            (ok (tool-failed-p (funcall reply)))
            (ok (search "boom" (tool-text (funcall reply))))))
        (testing "saying no gives a clear refusal"
          (let ((reply (call-tool stream 4 "evaluate" (object "code" "(+ 1 1)"))))
            (run-events (asked-p session))
            (answer-with session "No")
            (run-events (lambda () (funcall reply)))
            (ok (tool-failed-p (funcall reply)))
            (ok (search "not allow" (tool-text (funcall reply))))))
        (testing "always in this conversation: the next call does not ask"
          (let ((reply (call-tool stream 5 "evaluate" (object "code" "(+ 2 2)"))))
            (run-events (asked-p session))
            (answer-with session "Always run any code in this conversation")
            (run-events (lambda () (funcall reply)))
            (ok (search "Value: 4" (tool-text (funcall reply)))))
          (let ((reply (call-tool stream 6 "evaluate" (object "code" "(+ 3 3)"))))
            (run-events (lambda () (funcall reply)))
            (ok (search "Value: 6" (tool-text (funcall reply))))
            (ok (null (lem-acp::session-questions session)))))))))

(deftest a-second-conversation-asks-again
  (with-image-tools ()
    (with-session (session1)
      (let* ((token1 (image-token-of session1))
             (stream1 (image-connect token1)))
        (let ((reply (call-tool stream1 1 "evaluate" (object "code" "1"))))
          (run-events (asked-p session1))
          (answer-with session1 "Always run any code in this conversation")
          (run-events (lambda () (funcall reply))))))
    (with-session (session2)
      (let* ((token2 (image-token-of session2))
             (stream2 (image-connect token2)))
        (let ((reply (call-tool stream2 1 "evaluate" (object "code" "2"))))
          (run-events (asked-p session2))
          (ok (lem-acp::session-questions session2))
          (answer-with session2 "Run once")
          (run-events (lambda () (funcall reply))))))))

(deftest a-time-limit-and-a-way-to-stop
  (with-image-tools (:timeout 0.3)
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (testing "an evaluation that runs too long is stopped by itself"
          (let ((reply (call-tool stream 1 "evaluate" (object "code" "(loop)"))))
            (run-events (asked-p session))
            (answer-with session "Run once")
            (run-events (lambda () (funcall reply)) 5)
            (ok (tool-failed-p (funcall reply)))
            (ok (search "more than" (tool-text (funcall reply))))))))
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (testing "the user can stop it before the limit"
          (let ((reply (call-tool stream 1 "evaluate" (object "code" "(sleep 30)"))))
            (run-events (asked-p session))
            (answer-with session "Run once")
            (run-events (lambda () (shows-p session "[Stop]")))
            (click-button (lem-acp::session-buffer session) "[Stop]")
            (run-events (lambda () (funcall reply)) 5)
            (ok (tool-failed-p (funcall reply)))
            (ok (search "Stopped by the user" (tool-text (funcall reply))))))))))

;;; "Always" must not survive an abandoned turn.

(deftest always-does-not-survive-an-abandoned-turn
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (let ((reply (call-tool stream 1 "evaluate" (object "code" "1"))))
          (run-events (asked-p session))
          (answer-with session "Always run any code in this conversation")
          (run-events (lambda () (funcall reply))))
        (ok (lem-acp::image-approved-p session))
        ;; The same shape CANCEL-TURN sees from the user: C-c C-c once
        ;; (cancelled), then again before the agent answers (muted).
        (setf (lem-acp::session-state session) :working
              (lem-acp::session-cancelled-p session) t)
        (lem-acp::cancel-turn session)
        (ok (lem-acp::session-muted-p session))
        (testing "\"always\" is gone"
          (ok (not (lem-acp::image-approved-p session))))
        (setf (lem-acp::session-muted-p session) nil
              (lem-acp::session-state session) :ready)
        (testing "a fresh evaluate call asks again"
          (let ((reply (call-tool stream 2 "evaluate" (object "code" "2"))))
            (run-events (asked-p session))
            (answer-with session "Run once")
            (run-events (lambda () (funcall reply)))))))))

;;; The private file and the running code end when the conversation does.

(deftest closing-the-buffer-also-cleans-up
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (multiple-value-bind (ignored conversation) (image-find session)
          (declare (ignore ignored))
          (let ((file-path (lem-acp::image-conversation-file-path conversation)))
            (call-tool stream 1 "evaluate" (object "code" "(sleep 30)"))
            (run-events (asked-p session))
            (answer-with session "Run once")
            (run-events (lambda () (shows-p session "Running...")))
            ;; CLOSE-SESSION, not END-SESSION: this is what killing the chat
            ;; buffer (C-x k) calls, and nothing may be left running.
            (lem-acp::close-session session)
            (testing "the token, the file and the open connection are all gone at once"
              (ok (null (nth-value 1 (image-find session))))
              (ok (not (probe-file file-path)))
              (let ((closed (image-reply stream)))
                (run-events (lambda () (funcall closed)) 5)
                (ok (eq :eof (funcall closed)))))))))))

(deftest the-bridge-can-start-more-than-once
  (with-image-tools ()
    (with-session (session)
      (multiple-value-bind (ignored conversation) (image-find session)
        (declare (ignore ignored))
        (let ((file-path (lem-acp::image-conversation-file-path conversation)))
          (dotimes (i 2)
            (let ((bridge (uiop:launch-program
                          (list "sbcl" "--script" (lem-acp::image-bridge-path) file-path)
                          :input :stream :output :stream :error-output :stream
                          :external-format '(:utf-8 :replacement #\?))))
              (unwind-protect
                   (let ((reply (image-reply (uiop:process-info-output bridge))))
                     (write-line (to-json (object "jsonrpc" "2.0" "id" 1 "method" "tools/list"))
                                (uiop:process-info-input bridge))
                     (finish-output (uiop:process-info-input bridge))
                     (run-events (lambda () (funcall reply)))
                     (testing (format nil "start ~D" (1+ i))
                       (ok (search "evaluate" (funcall reply)))))
                (ignore-errors (close (uiop:process-info-input bridge)))
                (ignore-errors (uiop:terminate-process bridge))))))))))

;;; An interrupt that lands after the CATCH has already returned must not
;;; crash the process.

(deftest an-interrupt-after-the-catch-has-no-effect
  (testing "a thread with neither catch tag active does not crash the process"
    (let ((thread (bt2:make-thread (lambda () (sleep 1)) :name "image-test unrelated")))
      (lem-acp::image-interrupt-worker thread "late")
      (bt2:join-thread thread)
      ;; If the THROW this provokes had been unhandled in a way that takes
      ;; the whole process down, nothing here, or in any test after this one,
      ;; would run at all.
      (ok t))))

;;; One line with no limit can exhaust the heap before any question, or any
;;; limit on the code itself, is even reached.

(deftest one-long-line-gets-no-crash
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token))
             (junk (make-string (* 5 1024 1024) :initial-element #\a)))
        ;; IGNORE-ERRORS: the server may close the connection, once it sees
        ;; more than its line limit, before this write finishes.
        (ignore-errors (write-line junk stream) (finish-output stream))
        (testing "a reply, or the connection closing, but nothing hangs"
          (let ((closed (image-reply stream)))
            (run-events (lambda () (funcall closed)) 10)))
        (testing "a fresh connection still works: the editor is alive"
          (let* ((stream2 (image-connect token))
                 (reply (call-tool stream2 1 "describe_symbol" (object "name" "cl:car"))))
            (run-events (lambda () (funcall reply)) 10)
            (ok (not (tool-failed-p (funcall reply))))))))))

;;; What is printed must be capped too, not only the reply.

(deftest endless-printing-is-stopped
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token))
             (code (format nil "(loop (write-line ~S))" (make-string 100 :initial-element #\a))))
        (let ((reply (call-tool stream 1 "evaluate" (object "code" code))))
          (run-events (asked-p session))
          (answer-with session "Run once")
          ;; Printing past *OUTPUT-LIMIT* does not stop the loop itself (it is
          ;; dropped and counted, to keep memory bounded without ending code
          ;; that is still going to finish on its own): only
          ;; *EVALUATION-TIMEOUT*, below, ends this one.
          (run-events (lambda () (funcall reply)) 15)
          (ok (tool-failed-p (funcall reply)))
          (ok (search "more than" (tool-text (funcall reply))))
          (ok (search "second" (tool-text (funcall reply)))))
        (testing "a fresh connection still works: the editor is alive"
          (let* ((stream2 (image-connect token))
                 (reply2 (call-tool stream2 1 "describe_symbol" (object "name" "cl:car"))))
            (run-events (lambda () (funcall reply2)) 10)
            (ok (not (tool-failed-p (funcall reply2))))))))))

;;; [Stop] must say so when it could not actually end the thread, not claim
;;; "Ran." regardless.

(deftest stop-against-an-unwind-protect-trick
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token))
             (code "(loop (block b (unwind-protect (sleep 0.05) (return-from b))))"))
        (let ((reply (call-tool stream 1 "evaluate" (object "code" code))))
          (run-events (asked-p session))
          (answer-with session "Run once")
          (run-events (lambda () (shows-p session "[Stop]")))
          (click-button (lem-acp::session-buffer session) "[Stop]")
          (run-events (lambda () (funcall reply)) 8)
          (ok (tool-failed-p (funcall reply)))
          (let ((text (tool-text (funcall reply))))
            ;; Either DESTROY-THREAD won the race or it did not; both are
            ;; an honest answer, unlike silently claiming "Ran.".
            (ok (or (search "Stopped by the user" text)
                    (search "would not stop" text)))))))))

;;; A real failing test suite must come back as a failure.

(defun define-real-rove-failing-system (name directory)
  "A tiny ASDF system with a genuine ROVE test that fails, reported the way
ROVE itself reports it (not the invented \"1 test failed. - BAD\" of
RUN-TESTS-REPORTS-HONESTLY): this is what ASDF's own TEST-OP cannot notice."
  (ensure-directories-exist directory)
  (let ((asd (merge-pathnames (format nil "~(~A~).asd" name) directory))
        (package-name (string-upcase (format nil "~A-ROVE-TEST" name))))
    (with-open-file (out asd :direction :output :if-exists :supersede)
      (format out "(asdf:defsystem ~S :components ())~%" name)
      (format out "(defpackage :~A (:use :cl :rove))~%" package-name)
      (format out "(in-package :~A)~%" package-name)
      (format out "(deftest obviously-false (ok nil))~%")
      (format out "(defmethod asdf:perform ((op asdf:test-op) (c (eql (asdf:find-system ~S))))~%  (rove:run-suite :~A))~%"
              name package-name))
    (asdf:load-asd asd)
    name))

(deftest a-real-rove-failure-is-reported-as-failed
  (with-image-tools ()
    (with-session (session)
      (let* ((directory (format nil "/tmp/lem-acp-image-test-real-rove-~A/" (lem-acp::new-token 4)))
             (name (define-real-rove-failing-system "lem-acp-image-test-real-rove" directory))
             (token (image-token-of session))
             (stream (image-connect token)))
        (unwind-protect
             (let ((reply (call-tool stream 1 "run_tests" (object "system" name)))
                   (outer-stats rove/core/stats:*stats*))
               (run-events (asked-p session))
               (answer-with session "Run once")
               ;; ROVE keeps one *STATS* for the whole image, shared by every
               ;; thread; while THIS test's own suite is running, its CONTEXTS
               ;; are not empty, so NAME's nested RUN-SUITE is not "top level"
               ;; and prints no summary line of its own - the one thing
               ;; ROVE-STYLE-FAILURE-P looks for. A fresh reporter, for just
               ;; this nested run, is what an agent calling run_tests from
               ;; outside any test of ours would see.
               (rove:use-reporter :spec)
               (unwind-protect
                    (run-events (lambda () (funcall reply)) 15)
                 (setf rove/core/stats:*stats* outer-stats))
               (ok (tool-failed-p (funcall reply))))
          (ignore-errors (asdf:clear-system name))
          (ignore-errors (uiop:delete-directory-tree (uiop:ensure-directory-pathname directory)
                                                     :validate t)))))))

;;; Smaller cases: symbol names, too many calls at once, odd input.

(deftest describe-symbol-with-an-explicit-package
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (let ((reply (call-tool stream 1 "describe_symbol" (object "name" "lem-acp::image-describe"))))
          (run-events (lambda () (funcall reply)))
          (ok (not (tool-failed-p (funcall reply))))
          (ok (search "function" (tool-text (funcall reply)))))))))

(deftest too-many-pending-calls-are-refused
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        ;; IMAGE-SEND, not CALL-TOOL: nobody here waits for these nine
        ;; answers, and CALL-TOOL would start a reader thread for each,
        ;; racing the one below over who gets which line of this one shared
        ;; stream.
        (dotimes (i lem-acp::*max-pending*)
          (image-send stream (+ 200 i) "tools/call"
                      (object "name" "evaluate" "arguments" (object "code" (format nil "~D" i)))))
        (run-events (lambda () (= lem-acp::*max-pending* (length (lem-acp::session-questions session)))) 10)
        (testing "one more is refused at once, without waiting for any of those answers"
          (let ((reply (call-tool stream 300 "evaluate" (object "code" "999"))))
            (run-events (lambda () (funcall reply)) 5)
            (ok (tool-failed-p (funcall reply)))
            (ok (search "Too many" (tool-text (funcall reply))))))
        (dotimes (i lem-acp::*max-pending*)
          (answer-with session "No")
          (run-events (lambda () t) 1))))))

(deftest a-lone-surrogate-still-gets-an-answer
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (let ((reply (call-tool stream 1 "evaluate" (object "code" "(string (code-char #xD800))"))))
          (run-events (asked-p session))
          (answer-with session "Run once")
          (run-events (lambda () (funcall reply)) 8)
          (ok (funcall reply)))))))

(deftest run-tests-refuses-a-non-ascii-system-name
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (let ((reply (call-tool stream 1 "run_tests"
                                (object "system" (format nil "lem~A" (code-char #x0435))))))
          (run-events (lambda () (funcall reply)) 5)
          (ok (tool-failed-p (funcall reply)))
          (ok (null (lem-acp::session-questions session))))))))

;;; An interrupt that arrives as a run finishes

(deftest an-interrupt-right-after-a-fast-run-does-not-crash
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token))
             (conversation (nth-value 1 (image-find session))))
        (let ((reply (call-tool stream 1 "evaluate" (object "code" "(+ 1 1)"))))
          (run-events (asked-p session))
          (answer-with session "Always run any code in this conversation")
          (run-events (lambda () (funcall reply))))
        ;; The LET of *IMAGE-RUNNING* must sit INSIDE the CATCH of
        ;; *IMAGE-STOP-TAG*. Outside it, *IMAGE-RUNNING* is still T for a
        ;; moment after the CATCH's own extent has ended, and an interrupt
        ;; landing in exactly that moment throws to a tag that no longer
        ;; exists. It can take tens of thousands of such races on a real Lem to
        ;; see even one crash; this hammers the same code path under stress. It
        ;; is not a statistical proof, but with the wrong order, nothing after
        ;; this in the suite would run.
        (dotimes (i 1000)
          (let ((reply (call-tool stream (+ 10 i) "evaluate" (object "code" "(+ 1 1)"))))
            (dotimes (j 100)
              (dolist (entry (lem-acp::image-conversation-workers conversation))
                (lem-acp::image-interrupt-worker (car entry) "race")))
            (run-events (lambda () (funcall reply)) 5)))
        (ok t)))))

(defun define-real-rove-noisy-passing-system (name directory &optional (checks 400))
  "A tiny ASDF system with CHECKS passing ROVE tests, each printing a line,
so the whole run prints well past *OUTPUT-LIMIT* characters while still
passing. A passing suite must not be stopped partway and reported as failed
only because it printed a lot."
  (ensure-directories-exist directory)
  (let ((asd (merge-pathnames (format nil "~(~A~).asd" name) directory))
        (package-name (string-upcase (format nil "~A-ROVE-TEST" name))))
    (with-open-file (out asd :direction :output :if-exists :supersede)
      (format out "(asdf:defsystem ~S :components ())~%" name)
      (format out "(defpackage :~A (:use :cl :rove))~%" package-name)
      (format out "(in-package :~A)~%" package-name)
      (dotimes (i checks)
        (format out "(deftest check-~D (format t \"~~A~~%\" (make-string 60 :initial-element #\\a)) (ok t))~%" i))
      (format out "(defmethod asdf:perform ((op asdf:test-op) (c (eql (asdf:find-system ~S))))~%  (rove:run-suite :~A))~%"
              name package-name))
    (asdf:load-asd asd)
    name))

(deftest a-passing-noisy-run-tests-is-not-stopped
  (with-image-tools ()
    (with-session (session)
      (let* ((directory (format nil "/tmp/lem-acp-image-test-real-rove-noisy-~A/" (lem-acp::new-token 4)))
             (name (define-real-rove-noisy-passing-system "lem-acp-image-test-real-rove-noisy" directory))
             (token (image-token-of session))
             (stream (image-connect token)))
        (unwind-protect
             (let ((reply (call-tool stream 1 "run_tests" (object "system" name)))
                   (outer-stats rove/core/stats:*stats*))
               (run-events (asked-p session))
               (answer-with session "Run once")
               ;; A fresh reporter for the nested run: see A-REAL-ROVE-
               ;; FAILURE-IS-REPORTED-AS-FAILED above for why.
               (rove:use-reporter :spec)
               (unwind-protect
                    (run-events (lambda () (funcall reply)) 15)
                 (setf rove/core/stats:*stats* outer-stats))
               (let ((text (tool-text (funcall reply))))
                 ;; Not stopped and reported as failed only for printing a lot.
                 (ok (not (tool-failed-p (funcall reply))))
                 (ok (not (search "Stopped" text)))
                 ;; LIMIT-OUTPUT keeps the END of a long reply, so the kept tail
                 ;; and the closing sentence after it survive: rove's own last
                 ;; line, which both this and TOOL-FAILED-P above depend on
                 ;; seeing, reaches the agent.
                 (ok (search "passed" text))))
          (ignore-errors (asdf:clear-system name))
          (ignore-errors (uiop:delete-directory-tree (uiop:ensure-directory-pathname directory)
                                                     :validate t)))))))

(defun define-real-rove-mismatched-system (name directory)
  "A tiny ASDF system with a genuine failing ROVE test, but whose test-op
calls ROVE:RUN on the system itself — components (), the same shape as this
project's own systems — rather than ROVE:RUN-SUITE on the test package.
ROVE:RUN finds no package tied to a system with no components, and reports a
run that tested nothing as if it had passed: the mismatch `tests/run.lisp`'s
own comment already warns about."
  (ensure-directories-exist directory)
  (let ((asd (merge-pathnames (format nil "~(~A~).asd" name) directory))
        (package-name (string-upcase (format nil "~A-ROVE-TEST" name))))
    (with-open-file (out asd :direction :output :if-exists :supersede)
      (format out "(asdf:defsystem ~S :components ())~%" name)
      (format out "(defpackage :~A (:use :cl :rove))~%" package-name)
      (format out "(in-package :~A)~%" package-name)
      (format out "(deftest obviously-false (ok nil))~%")
      (format out "(defmethod asdf:perform ((op asdf:test-op) (c (eql (asdf:find-system ~S))))~%  (rove:run (asdf:find-system ~S)))~%"
              name name))
    (asdf:load-asd asd)
    name))

(deftest run-tests-with-no-matching-tests-is-reported-as-failed
  (with-image-tools ()
    (with-session (session)
      (let* ((directory (format nil "/tmp/lem-acp-image-test-real-rove-mismatched-~A/" (lem-acp::new-token 4)))
             (name (define-real-rove-mismatched-system "lem-acp-image-test-real-rove-mismatched" directory))
             (token (image-token-of session))
             (stream (image-connect token)))
        (unwind-protect
             (let ((reply (call-tool stream 1 "run_tests" (object "system" name))))
               (run-events (asked-p session))
               (answer-with session "Run once")
               (run-events (lambda () (funcall reply)) 15)
               (ok (tool-failed-p (funcall reply)))
               (ok (search "No test ran" (tool-text (funcall reply)))))
          (ignore-errors (asdf:clear-system name))
          (ignore-errors (uiop:delete-directory-tree (uiop:ensure-directory-pathname directory)
                                                     :validate t)))))))

(deftest a-huge-returned-value-does-not-exhaust-memory
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token))
             (code "(make-array 300000000 :element-type 'bit)"))
        (let ((reply (call-tool stream 1 "evaluate" (object "code" code))))
          (run-events (asked-p session))
          (answer-with session "Run once")
          ;; Finishes quickly, bounded well under the 300,000,000-bit value's
          ;; own size, not needing all 37 MB it took to compute; its own
          ;; note survives LIMIT-OUTPUT's cut of the whole reply, since both
          ;; it and PRINT-VALUE-LIMITED's own note keep the end, not the
          ;; start.
          (run-events (lambda () (funcall reply)) 10)
          (ok (not (tool-failed-p (funcall reply))))
          (ok (< (length (tool-text (funcall reply))) 100000))
          (ok (search "too large to print in full" (tool-text (funcall reply)))))))))

(deftest a-huge-macroexpansion-does-not-exhaust-memory
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token))
             (define
               "(defmacro huge-expansion () (list 'quote (make-array 3000000 :element-type 'bit)))"))
        (let ((reply (call-tool stream 1 "evaluate" (object "code" define))))
          (run-events (asked-p session))
          (answer-with session "Run once")
          (run-events (lambda () (funcall reply)) 10)
          (ok (not (tool-failed-p (funcall reply)))))
        (let ((reply (call-tool stream 2 "macroexpand" (object "code" "(huge-expansion)"))))
          (run-events (asked-p session))
          (answer-with session "Run once")
          (run-events (lambda () (funcall reply)) 10)
          (ok (not (tool-failed-p (funcall reply))))
          (ok (< (length (tool-text (funcall reply))) 100000))
          (ok (search "too large to print in full" (tool-text (funcall reply)))))))))

(deftest evaluate-printing-just-past-the-limit-still-finishes
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token))
             ;; The STRING literal, not the CODE that makes it, must be what
             ;; is long: *CODE-LIMIT* (20,000 characters of CODE) would
             ;; otherwise refuse this before it is even read.
             (code "(write-line (make-string 21000 :initial-element #\\a)) (+ 3 4)"))
        (let ((reply (call-tool stream 1 "evaluate" (object "code" code))))
          (run-events (asked-p session))
          (answer-with session "Run once")
          ;; Finishes, and is not reported as a failure for merely printing
          ;; past *OUTPUT-LIMIT*. The printed text alone fills most of
          ;; *OUTPUT-LIMIT*: LIMIT-OUTPUT keeps the END of the whole reply, so
          ;; "Value: 7" is not lost.
          (run-events (lambda () (funcall reply)) 10)
          (ok (not (tool-failed-p (funcall reply))))
          (ok (search "Value: 7" (tool-text (funcall reply)))))))))

;;; Turning the tools off and on, names in LEM-USER

(deftest always-does-not-survive-image-tools-off-and-on
  (with-image-tools ()
    (with-session (session)
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        (let ((reply (call-tool stream 1 "evaluate" (object "code" "(+ 1 1)"))))
          (run-events (asked-p session))
          (answer-with session "Always run any code in this conversation")
          (run-events (lambda () (funcall reply))))
        (testing "a call while the tools are off clears the approval, not only refuses it"
          (setf lem-acp:*image-tools* nil)
          (let ((reply (call-tool stream 2 "evaluate" (object "code" "(+ 2 2)"))))
            (run-events (lambda () (funcall reply)) 5)
            (ok (tool-failed-p (funcall reply)))
            (ok (search "off" (tool-text (funcall reply)))))
          (setf lem-acp:*image-tools* t))
        (testing "turned back on, a fresh evaluate call asks again, instead of still running always"
          (let ((reply (call-tool stream 3 "evaluate" (object "code" "(+ 3 3)"))))
            (run-events (asked-p session))
            (ok (lem-acp::session-questions session))
            (answer-with session "Run once")
            (run-events (lambda () (funcall reply)))
            (ok (search "Value: 6" (tool-text (funcall reply))))))))))

(deftest evaluate-describes-reaching-lem-user-correctly
  (with-image-tools ()
    (with-session (session)
      (testing "the tool description says two colons, not one, for a name that is not exported"
        (let ((description (ref (find "evaluate" (lem-acp::image-tool-defs) :key (lambda (tool) (ref tool "name"))
                                       :test #'string=)
                                 "description")))
          (ok (search "lem-user::" description))
          (ok (not (search "the lem-user: prefix" description)))))
      (let* ((token (image-token-of session))
             (stream (image-connect token)))
        ;; A name defined in LEM-USER but never exported, the way a plain
        ;; DEFUN in a real init.lisp would be: unreachable through the
        ;; conversation's own scratch package (which USEs LEM-USER, but USE
        ;; only brings in what is exported) except by its own two-colon name.
        (let ((reply (call-tool stream 1 "evaluate"
                                (object "code" "(defun lem-user::not-exported-test-fn () 42)"))))
          (run-events (asked-p session))
          (answer-with session "Run once")
          (run-events (lambda () (funcall reply)))
          (ok (not (tool-failed-p (funcall reply)))))
        (let ((reply (call-tool stream 2 "evaluate" (object "code" "(lem-user::not-exported-test-fn)"))))
          (run-events (asked-p session))
          (answer-with session "Run once")
          (run-events (lambda () (funcall reply)))
          (ok (not (tool-failed-p (funcall reply))))
          (ok (search "Value: 42" (tool-text (funcall reply)))))))))

;;; The bridge process must not be left behind.

(deftest the-bridge-ends-when-its-input-closes
  (with-image-tools ()
    (with-session (session)
      (multiple-value-bind (ignored conversation) (image-find session)
        (declare (ignore ignored))
        (let ((bridge (uiop:launch-program
                      (list "sbcl" "--script" (lem-acp::image-bridge-path)
                            (lem-acp::image-conversation-file-path conversation))
                      :input :stream :output :stream :error-output :stream)))
          (unwind-protect
               (progn
                 ;; A moment to connect and send the token, so this closes its
                 ;; input while the bridge is doing its real job, not before
                 ;; it has even started.
                 (sleep 0.3)
                 (close (uiop:process-info-input bridge))
                 (let ((deadline (+ (get-internal-real-time) (* 2 internal-time-units-per-second))))
                   (loop :until (not (uiop:process-alive-p bridge))
                         :do (assert (< (get-internal-real-time) deadline) ()
                                     "the bridge is still running two seconds after its input closed")
                             (sleep 0.02)))
                 (ok t))
            (ignore-errors (uiop:terminate-process bridge :urgent t))))))))
