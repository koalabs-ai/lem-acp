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
