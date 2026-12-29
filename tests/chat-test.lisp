(uiop:define-package :lem-acp/tests/chat-test
  (:use :cl :rove :lem-acp :lem-acp/client)
  (:import-from :lem-acp/tests/client-test
                :*fake-agent*))
(in-package :lem-acp/tests/chat-test)

;;; Helpers. The tests play the part of the editor: they run the events that the
;;; agent's thread puts in the queue.

(defun run-events (done-p &optional (seconds 10))
  (loop :with end := (+ (get-internal-real-time)
                        (* seconds internal-time-units-per-second))
        :until (funcall done-p)
        :do (assert (< (get-internal-real-time) end) () "Nothing happened in ~D seconds" seconds)
            (lem:receive-event 0.02)))

(defun state-p (session state)
  (lambda () (eq state (lem-acp::session-state session))))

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
  (run-events (lambda () (not (funcall (state-p session :working))))))

(defun call-with-session (function &optional (start #'lem-acp::start-new))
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
                                                      start))
                 (when (eq start #'lem-acp::start-new)
                   (run-events (state-p session :ready)))
                 (funcall function session (uiop:native-namestring (truename directory))))
            (when session
              (lem-acp::close-session session)
              (lem:delete-buffer (lem-acp::session-buffer session)))
            (uiop:delete-directory-tree directory :validate t)))))))

(defmacro with-session ((session &optional (directory (gensym))) &body body)
  `(call-with-session (lambda (,session ,directory)
                        (declare (ignorable ,directory))
                        ,@body)))

(defun write-file (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (write-string text out)))

;;; Tests

(deftest does-not-change-lem
  (testing "no function that the package defines belongs to Lem"
    (ok (null (loop :for symbol :being :the :external-symbols :of :lem
                    :when (and (fboundp symbol)
                               (let ((file (ignore-errors
                                            (namestring
                                             (sb-introspect:definition-source-pathname
                                              (sb-introspect:find-definition-source
                                               (fdefinition symbol)))))))
                                 (and file (search "/lem-acp/src/" file))))
                      :collect symbol)))))

(deftest line-diffs
  (flet ((kinds (old new) (mapcar #'car (lem-acp::diff old new))))
    (ok (equal (kinds '("a" "b" "c") '("a" "x" "c")) '(:same :removed :added :same)))
    (ok (equal (kinds '() '("a")) '(:added)))
    (ok (equal (kinds '("a") '()) '(:removed)))
    (ok (equal (kinds '("a") '("a")) '(:same)))
    (ok (equal (kinds '("a" "a") '("a")) '(:same :removed)))
    (ok (equal (kinds '("a") '("a" "a")) '(:same :added))))
  (testing "applying a diff gives the new text"
    (let ((state (sb-ext:seed-random-state 1)))
      (flet ((some-lines ()
               (loop :repeat (random 12 state)
                     :collect (string (char "abc" (random 3 state))))))
        (ok (loop :repeat 500
                  :always (let* ((old (some-lines)) (new (some-lines))
                                 (diff (lem-acp::diff old new)))
                            (and (equal old (mapcar #'cdr (remove :added diff :key #'car)))
                                 (equal new (mapcar #'cdr (remove :removed diff :key #'car)))))))))))

(deftest paths
  (ok (null (lem-acp::real-path "relative.txt")))
  (ok (null (lem-acp::real-path "/tmp/../etc/passwd")))
  (ok (null (lem-acp::real-path "")))
  (ok (equal (lem-acp::real-path "/") "/"))
  (ok (lem-acp::inside-p "/a/b/c" "/a/b"))
  (ok (not (lem-acp::inside-p "/a/bc" "/a/b")))
  (ok (lem-acp::protected-p "/a/.git/config"))
  (ok (not (lem-acp::protected-p "/a/.gitignore"))))

(deftest slices
  (let ((text (format nil "1~%2~%3")))
    (ok (equal (lem-acp::slice-lines text nil nil) text))
    (ok (equal (lem-acp::slice-lines text 2 1) (format nil "2~%")))
    (ok (equal (lem-acp::slice-lines text 2 nil) (format nil "2~%3")))
    (ok (equal (lem-acp::slice-lines text 9 5) ""))
    (ok (equal (lem-acp::slice-lines text 1 0) ""))))

(deftest conversation
  (with-session (session)
    (testing "what the user is typing stays while the agent speaks"
      (lem-acp::set-input session "half a mess")
      (say session "hello")
      (ok (shows-p session "> hello"))
      (ok (shows-p session "Hello there"))
      (ok (equal (lem-acp::input-string session) "half a mess")))
    (testing "text outside ASCII"
      (say session "unicode")
      (ok (shows-p session "niño 日本 🎉")))
    (testing "a tool call is redrawn where it was"
      (say session "tool")
      (let ((edit (shows-p session "[done] Edit a.txt"))
            (change (shows-p session "+ TWO"))
            (after (shows-p session "after the tool")))
        (ok (and edit change after (< edit change after)))
        (ok (not (shows-p session "[pending]")))))
    (testing "a plan is updated in its place"
      (say session "plan")
      (ok (shows-p session "[x] look"))
      (ok (shows-p session "[~] fix"))
      (ok (not (shows-p session "[~] look")))
      (ok (< (shows-p session "[x] look") (shows-p session "working on it"))))
    (testing "an error answer leaves the conversation open"
      (say session "fail")
      (ok (shows-p session "It broke"))
      (say session "hello")
      (ok (funcall (state-p session :ready))))
    (testing "extra context is sent, and shown as a reference"
      (lem-acp::send-prompt session "look"
                            (list (object "type" "resource"
                                          "resource" (object "uri" "file:///x.py#L1-L2"
                                                             "text" "secret of the file"))))
      (run-events (state-p session :ready))
      (ok (shows-p session "[file:///x.py#L1-L2]"))
      (ok (not (shows-p session "secret of the file"))))
    (testing "messages from the future are ignored"
      (say session "unknown")
      (ok (shows-p session "not found")))
    (testing "what was said cannot be edited"
      (ok (signals (lem:insert-string
                    (lem:buffer-start-point (lem-acp::session-buffer session)) "x")
                   'lem:read-only-error)))))

(deftest permissions
  (with-session (session)
    (lem-acp::send-prompt session "permission")
    (run-events (asked-p session))
    (ok (shows-p session "$ ls -la /tmp"))
    (answer-with session "Allow once")
    (run-events (state-p session :ready))
    (ok (shows-p session "you chose yes"))
    (testing "stopping the turn cancels the question"
      (lem-acp::send-prompt session "permission")
      (run-events (asked-p session))
      (lem-acp::cancel-turn session)
      (run-events (state-p session :ready))
      (ok (shows-p session "-> Cancelled"))
      (ok (shows-p session "Stopped.")))))

(deftest files
  (with-session (session project)
    (let ((file (format nil "~Aa.txt" project)))
      (write-file file (format nil "on disk~%"))
      (testing "inside the project there is no question"
        (say session (format nil "read ~A" file))
        (ok (shows-p session "on disk")))
      (testing "the agent sees changes that are not saved"
        (let ((buffer (lem:find-file-buffer file)))
          (lem:insert-string (lem:buffer-start-point buffer) "unsaved ")
          (say session (format nil "read ~A" file))
          (ok (shows-p session "unsaved on disk"))
          (testing "and writing changes the open buffer too"
            (say session (format nil "write ~A" file))
            (ok (equal (lem:buffer-text buffer) (format nil "new text~%")))
            (ok (equal (uiop:read-file-string file) (format nil "new text~%")))
            (ok (not (lem:buffer-modified-p buffer))))
          (lem:delete-buffer buffer)))
      (testing "a new file in a new directory"
        (say session (format nil "write ~Anew/b.txt" project))
        (ok (uiop:file-exists-p (format nil "~Anew/b.txt" project))))
      (testing "a protected file asks, and rejecting leaves it alone"
        (lem-acp::send-prompt session (format nil "write ~A.git/hooks/x" project))
        (run-events (asked-p session))
        (answer-with session "Reject")
        (run-events (state-p session :ready))
        (ok (not (uiop:file-exists-p (format nil "~A.git/hooks/x" project)))))
      (testing "a link that leaves the project asks"
        (uiop:run-program (list "ln" "-s" "/etc" (format nil "~Alink" project)))
        (lem-acp::send-prompt session (format nil "read ~Alink/hostname" project))
        (run-events (asked-p session))
        (answer-with session "Reject")
        (run-events (state-p session :ready))
        (ok (shows-p session "refused"))
        (uiop:delete-file-if-exists (format nil "~Alink" project))))))

(deftest allowing-a-whole-directory
  (with-session (session project)
    (let* ((outside (format nil "~A-outside/" (string-right-trim "/" project)))
           (secret (format nil "~A.git/config" outside)))
      (unwind-protect
           (progn
             (write-file (format nil "~Aone.txt" outside) "first")
             (write-file (format nil "~Atwo.txt" outside) "second")
             (lem-acp::send-prompt session (format nil "read ~Aone.txt" outside))
             (run-events (asked-p session))
             (answer-with session (format nil "Allow all of ~A in this session"
                                          (string-right-trim "/" outside)))
             (run-events (state-p session :ready))
             (ok (shows-p session "first"))
             (testing "the next file there does not ask"
               (say session (format nil "read ~Atwo.txt" outside))
               (ok (shows-p session "second")))
             (testing "a protected file there still asks"
               (lem-acp::send-prompt session (format nil "write ~A" secret))
               (run-events (asked-p session))
               (answer-with session "Reject")
               (run-events (state-p session :ready))
               (ok (not (uiop:file-exists-p secret)))))
        (uiop:delete-directory-tree (uiop:ensure-directory-pathname outside)
                                    :validate t)))))

(deftest an-agent-that-dies
  (with-session (session)
    (say session "die")
    (run-events (state-p session :closed))
    (ok (shows-p session "exited with code 3"))
    (ok (shows-p session "out of coffee"))))

(deftest settings
  (with-session (session)
    (ok (search " ready, Ask, Small " (lem-acp::status-text session)))
    (lem-acp::change-option session "model" "m2")
    (run-events (lambda () (search "Large" (lem-acp::status-text session))))
    (testing "an agent with modes only among its settings"
      (setf (lem-acp::session-modes session) '()
            (lem-acp::session-options session)
            (list (object "id" "m" "name" "Mode" "category" "mode" "currentValue" "p"
                          "options" (list (object "value" "p" "name" "Plan")))))
      (ok (search " ready, Plan " (lem-acp::status-text session))))
    (say session "usage")
    (ok (search "25% full" (lem-acp::status-text session))))
  (testing "settings for new conversations"
    (let ((lem-acp:*options* '(("fake" ("model" . "m2")))))
      (with-session (session)
        (run-events (lambda () (search "Large" (lem-acp::status-text session))))
        (ok t)))))

(deftest names-in-the-modeline
  (ok (equal (lem-acp::short-name "Provider / Model 5 (fast, new)") "Model 5"))
  (ok (equal (lem-acp::short-name nil) ""))
  (ok (= 24 (length (lem-acp::short-name (make-string 80 :initial-element #\x))))))

(deftest choosing
  (let ((choices '("Build" "Plan" "Model 1" "Model 10")))
    (flet ((match (input) (lem-acp::match-choice input choices)))
      (ok (equal (match "build") "Build"))
      (ok (equal (match "pla") "Plan"))
      (ok (equal (match "Model 1") "Model 1"))
      (ok (null (match "model")))
      (ok (null (match "")))
      (ok (null (match "other"))))))

(deftest dates
  (ok (null (lem-acp::local-date nil)))
  (ok (null (lem-acp::local-date "yesterday")))
  (ok (equal (lem-acp::local-date "2026-02-01T10:05:00") "2026-02-01 10:05"))
  (ok (= 16 (length (lem-acp::local-date "2026-02-01T10:05:00.123Z")))))

(deftest messages-that-wait
  (with-session (session)
    (lem-acp::send-prompt session "slow")
    (lem-acp::send-prompt session "first")
    (lem-acp::send-prompt session "second")
    (ok (search "2 waiting" (lem-acp::status-text session)))
    (testing "stopping gives them back, before what is being typed"
      (lem-acp::set-input session "third")
      (lem-acp::cancel-turn session)
      (run-events (state-p session :ready))
      (ok (equal (lem-acp::input-string session) (format nil "first~%second~%third")))
      (ok (not (shows-p session "echo: first"))))
    (testing "they are sent in order when the agent is free"
      (lem-acp::set-input session "")
      (lem-acp::send-prompt session "permission")
      (lem-acp::send-prompt session "one")
      (lem-acp::send-prompt session "two")
      (run-events (asked-p session))
      (answer-with session "Allow once")
      (run-events (lambda () (shows-p session "echo: two")))
      (ok (< (shows-p session "you chose yes") (shows-p session "echo: one")
             (shows-p session "echo: two"))))))

(deftest an-agent-that-does-not-stop
  (with-session (session)
    (lem-acp::send-prompt session "stubborn")
    (run-events (lambda () (shows-p session "not listening")))
    (lem-acp::cancel-turn session)
    (ok (search "stopping" (lem-acp::status-text session)))
    (lem-acp::cancel-turn session)
    (ok (funcall (state-p session :ready)))
    (testing "its late answer does not end the next turn"
      (say session "hello")
      (ok (shows-p session "Hello there")))))

(deftest details-that-come-later
  (with-session (session)
    (lem-acp::send-prompt session "later")
    (run-events (lambda () (shows-p session "$ rm -r build")))
    (answer-with session "Allow once")
    (run-events (state-p session :ready))
    (ok (shows-p session "-> Allow once"))))

(deftest odd-agents
  (with-session (session project)
    (say session "child")
    (ok (shows-p session "from the parent"))
    (ok (not (shows-p session "from the child")))
    (say session "weird")
    (ok (shows-p session "survived"))
    (say session (format nil "missing ~Anew.txt" project))
    (ok (shows-p session "no such file"))))

(deftest old-conversations
  (flet ((label (session n)
           (lem-acp::option-label
            (nth n (lem-acp::question-options
                    (first (lem-acp::session-questions session)))))))
    (testing "the user chooses, and reads it again"
      (call-with-session
       (lambda (session project)
         (declare (ignore project))
         (run-events (asked-p session))
         (ok (search "  Newest" (label session 0)))
         (ok (search "  Fix the cart" (label session 1)))
         (ok (null (nthcdr 2 (lem-acp::question-options
                              (first (lem-acp::session-questions session))))))
         (answer-with session (label session 1))
         (run-events (state-p session :ready))
         (ok (shows-p session "> is it broken?"))
         (ok (shows-p session "It was."))
         (ok (equal (lem-acp::session-id session) "old"))
         (ok (search "Large" (lem-acp::status-text session))))
       #'lem-acp::start-old))
    (testing "one that cannot be opened leaves a new one"
      (call-with-session
       (lambda (session project)
         (declare (ignore project))
         (run-events (asked-p session))
         (answer-with session (label session 0))
         (run-events (state-p session :ready))
         (ok (shows-p session "Too old"))
         (say session "hello")
         (ok (shows-p session "Hello there")))
       #'lem-acp::start-old))))
