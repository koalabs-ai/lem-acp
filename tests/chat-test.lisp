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
                                                      (uiop:native-namestring directory)))
                 (run-events (state-p session :ready))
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
