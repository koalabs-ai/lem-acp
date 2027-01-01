(defpackage :lem-acp/tests/client-test
  (:use :cl :rove :lem-acp/client))
(in-package :lem-acp/tests/client-test)

(defparameter *fake-agent*
  (list "sbcl" "--script"
        (namestring (asdf:system-relative-pathname :lem-acp "tests/fake-agent.lisp"))))

(defun wait-until (function &optional (seconds 10))
  (loop :repeat (* 100 seconds)
        :do (let ((value (funcall function)))
              (when value (return value)))
            (sleep 0.01)))

(defun run-turn (text &key (on-request (constantly nil)) during)
  "Start an agent, send TEXT and return what happened as a plist."
  (let ((agent nil) (outcome nil) (chunks '()) (exit nil))
    (setf agent
          (start-agent *fake-agent*
                       :on-notification
                       (lambda (method params)
                         (declare (ignore method))
                         (let ((text (ref params "update" "content" "text")))
                           (when text (push text chunks))))
                       :on-request
                       (lambda (id method params)
                         (funcall on-request agent id method params))
                       :on-exit (lambda (code) (setf exit (list code)))))
    (flet ((fail (code message data)
             (declare (ignore data))
             (setf outcome (list :error code message))))
      (initialize
       agent
       (lambda (result)
         (declare (ignore result))
         (new-session
          agent "/tmp"
          (lambda (session)
            (prompt agent (ref session "sessionId")
                    (list (object "type" "text" "text" text))
                    (lambda (result) (setf outcome (ref result "stopReason")))
                    #'fail))
          #'fail))
       #'fail))
    (when during
      (wait-until (lambda () chunks))
      (funcall during agent))
    (wait-until (lambda () outcome))
    (stop-agent agent)
    (wait-until (lambda () exit))
    (list :outcome outcome
          :text (apply #'concatenate 'string (reverse chunks))
          :exit (first exit)
          :log (agent-log agent))))

(deftest json
  (ok (equal (to-json (object "a" :omit)) "{}"))
  (ok (equal (to-json (object "a" #())) "{\"a\":[]}"))
  (ok (not (find #\Newline (to-json (object "a" (format nil "x~%y"))))))
  (ok (null (ref (object "a" 1) "a" "b" "c"))))

(deftest a-turn
  (let ((turn (run-turn "hello")))
    (ok (equal (getf turn :outcome) "end_turn"))
    (ok (equal (getf turn :text) "Hello there"))
    (ok (eql (getf turn :exit) 0))))

(deftest text-outside-ascii
  (ok (equal (getf (run-turn "unicode") :text) "niño 日本 🎉"))
  (ok (equal (getf (run-turn "ñandú 🎉") :text) "echo: ñandú 🎉")))

(deftest order-is-kept
  (ok (equal (getf (run-turn "many") :text)
             (format nil "~{~D ~}" (loop :for i :below 300 :collect i)))))

(deftest cancelling
  (ok (equal (getf (run-turn "slow" :during (lambda (agent) (cancel agent "s1"))) :outcome)
             "cancelled")))

(deftest requests-from-the-agent
  (testing "ids that are strings are sent back as they came"
    (let ((turn (run-turn "permission"
                          :on-request
                          (lambda (agent id method params)
                            (declare (ignore params))
                            (assert (equal method "session/request_permission"))
                            (respond agent id
                                     (object "outcome" (object "outcome" "selected"
                                                               "optionId" "yes")))))))
      (ok (equal (getf turn :text) "you chose yes")))))

(deftest errors
  (testing "an error answer"
    (ok (equal (getf (run-turn "fail") :outcome) '(:error -32603 "It broke"))))
  (testing "lines that are not messages are skipped and logged"
    (let ((turn (run-turn "garbage")))
      (ok (equal (getf turn :text) "still here"))
      (ok (member "Warning: this is not JSON" (getf turn :log) :test #'equal))))
  (testing "an agent that dies fails the pending request and keeps its last words"
    (let ((turn (run-turn "die")))
      (ok (equal (getf turn :outcome)
                 (list :error +connection-closed+ "The agent exited")))
      (ok (eql (getf turn :exit) 3))
      (ok (member "fatal: out of coffee" (getf turn :log) :test #'equal))))
  (testing "a program that does not exist"
    (ok (signals (start-agent '("/no/such/agent"))))))

(deftest an-agent-that-does-not-read
  (let* ((exit nil)
         (agent (start-agent '("sleep" "60") :on-exit (lambda (code) (setf exit (list code)))))
         (start (get-internal-real-time)))
    (notify agent "x" (object "text" (make-string 3000000 :initial-element #\x)))
    (testing "sending returns at once"
      (ok (< (- (get-internal-real-time) start) (* 10 internal-time-units-per-second))))
    (testing "and it can still be stopped"
      (stop-agent agent)
      (ok (wait-until (lambda () exit))))))

(deftest leaving-the-editor
  (let ((exits 0) (start (get-internal-real-time)))
    ;; The first one ends by itself, and the second does not.
    (stop-agents-now (loop :for command :in (list *fake-agent* '("sleep" "60"))
                           :collect (start-agent command
                                                 :on-exit (lambda (code)
                                                            (declare (ignore code))
                                                            (incf exits)))))
    (ok (< (- (get-internal-real-time) start) (* 3 internal-time-units-per-second)))
    (ok (wait-until (lambda () (= 2 exits))))))

(deftest lines-that-could-break-the-reader
  (ok (null (lem-acp/client::parse-message (make-string 200000 :initial-element #\[))))
  (ok (lem-acp/client::parse-message (format nil "{\"a\":\"~A\"}" (make-string 1000 :initial-element #\[))))
  (testing "half a character"
    (ok (equal (ref (lem-acp/client::parse-message "{\"a\":\"x\\ud83c\"}") "a")
               (format nil "x~A" (code-char #xFFFD))))
    (ok (equal (ref (lem-acp/client::parse-message "{\"a\":\"\\ud83c\\udf89\"}") "a")
               (string (code-char #x1F389))))
    (ok (equal (ref (lem-acp/client::parse-message "{\"a\":\"\\\\ud83c\"}") "a") "\\ud83c"))))

(deftest id-from-raw-line-only-matches-an-unambiguous-genuine-response
  ;; A request, ours or the agent's own, always has a "method" and must
  ;; never be read as if it named a pending request of ours; neither should
  ;; a plain log line that happens to contain literal text matching "id":,
  ;; nor one whose own result has a second "id": of its own, inside it.
  (ok (equal 7 (lem-acp/client::id-from-raw-line "{\"jsonrpc\":\"2.0\",\"id\":7,\"result\":{}}")))
  (ok (equal 7 (lem-acp/client::id-from-raw-line "{\"jsonrpc\":\"2.0\",\"id\":7,\"error\":{\"code\":-1,\"message\":\"x\"}}")))
  (ok (null (lem-acp/client::id-from-raw-line
            "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"fs/read_text_file\",\"params\":{}}")))
  (ok (null (lem-acp/client::id-from-raw-line "Warning: request \"id\": 7 is still pending")))
  (ok (null (lem-acp/client::id-from-raw-line "[1,2,3]")))
  (testing "a second \"id\": inside the result makes the line too ambiguous to use"
    (ok (null (lem-acp/client::id-from-raw-line
              "{\"result\":{\"toolCall\":{\"id\":3},\"ok\":true},\"id\":4}")))))

(deftest a-number-too-big-to-parse-fails-its-own-request-only
  ;; No agent is known to send this; the parser still has to refuse the
  ;; whole line (a float cannot hold it), and the request waiting for that
  ;; line's own id must not simply hang forever. The line is still worth
  ;; reading, so it goes to the log too, not only to the failed request.
  (let ((turn (run-turn "huge-number")))
    (ok (equal (getf turn :outcome) (list :error +internal-error+ "Could not read the agent's answer")))
    (ok (eql (getf turn :exit) 0))
    (ok (find-if (lambda (line) (search "inputTokens" line)) (getf turn :log)))))

(deftest an-agent-that-leaves-a-program-running
  (let ((exit nil))
    (start-agent '("sh" "-c" "sleep 5 & exit 3")
                 :on-exit (lambda (code) (setf exit (list code))))
    (ok (wait-until (lambda () exit)))
    (ok (equal '(3) exit))))

(deftest an-agent-that-refuses-to-end
  (let ((agent (start-agent '("sh" "-c" "trap '' TERM; while :; do sleep 0.1; done"))))
    (ok (member agent (running-agents)))
    (stop-agents-now (list agent))
    (ok (wait-until (lambda () (not (member agent (running-agents))))))))

(deftest an-agent-that-leaves-a-noisy-program-running
  (let ((exit nil))
    (start-agent '("sh" "-c" "(for i in 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16; do echo hi; sleep 0.5; done) & exit 3")
                 :on-exit (lambda (code) (setf exit (list code))))
    (ok (wait-until (lambda () exit) 6))))

(deftest tool-servers
  (let ((lem-acp/client:*mcp-servers* '(("tools" "/bin/tools" "--quiet"))))
    (let ((server (aref (lem-acp/client::mcp-servers) 0)))
      (ok (equal "tools" (ref server "name")))
      (ok (equal "/bin/tools" (ref server "command")))
      (ok (equalp #("--quiet") (ref server "args")))
      (ok (equalp #() (ref server "env")))))
  (ok (equalp #() (lem-acp/client::mcp-servers))))
