(uiop:define-package :lem-acp/tests/sessions-test
  (:use :cl :rove :lem-acp :lem-acp/client)
  (:import-from :lem-acp/tests/client-test
                :*fake-agent*))
(in-package :lem-acp/tests/sessions-test)

;;; Helpers, as in chat-test.lisp: the tests play the part of the editor.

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

(defun say (session text)
  (lem-acp::send-prompt session text)
  (run-events (lambda () (not (funcall (state-p session :working))))))

(defun answer-first (session)
  "Answer SESSION's oldest question with its first option, and wait for the turn to end."
  (let ((question (first (lem-acp::session-questions session))))
    (lem-acp::answer session question (first (lem-acp::question-options question))))
  (run-events (state-p session :ready)))

(defun ask-permission (session id command)
  "Make SESSION ask to run COMMAND, as fake-agent.lisp's \"permission\" trigger does,
but with a command of our choosing (for a question of several lines)."
  (lem-acp::on-request session id "session/request_permission"
                       (object "toolCall" (object "toolCallId" (format nil "t~A" id) "title" "run"
                                                  "rawInput" (object "command" command))
                               "options" (list (object "optionId" "yes" "name" "Allow")))))

(defmacro with-temporary-directory ((directory) &body body)
  `(uiop:with-temporary-file (:pathname marker)
     (let ((,directory (uiop:native-namestring
                        (uiop:ensure-directory-pathname
                         (format nil "~A-project" (uiop:native-namestring marker))))))
       (ensure-directories-exist ,directory)
       (unwind-protect (progn ,@body)
         (uiop:delete-directory-tree (uiop:ensure-directory-pathname ,directory) :validate t)))))

(defun open-fake (directory)
  "Open a conversation with the fake agent in DIRECTORY, and wait until it is ready."
  (let ((session (lem-acp::open-session "fake" *fake-agent* directory #'lem-acp::start-new)))
    (run-events (state-p session :ready))
    session))

(defun close-all (&rest sessions)
  (dolist (session sessions)
    (lem-acp::close-session session)
    (lem:delete-buffer (lem-acp::session-buffer session))))

(defmacro with-fake-sessions ((&rest names) (directory) &body body)
  "Bind each of NAMES to a ready conversation in a fresh temporary project, and
close all of them afterwards."
  `(with-temporary-directory (,directory)
     (let ,(loop :for name :in names :collect `(,name (open-fake ,directory)))
       (unwind-protect (progn ,@body)
         (close-all ,@names)))))

(defmacro with-test-environment (&body body)
  `(lem-fake-interface:with-fake-interface ()
     (lem/common/timer:with-timer-manager (make-instance 'lem-core::lem-timer-manager)
       ,@body)))

(defun go-to-session (buffer session)
  "Move BUFFER's point to the row that shows SESSION."
  (lem:with-point ((point (lem:buffer-start-point buffer)))
    (loop :while (not (eq session (lem:text-property-at point :acp-session)))
          :do (assert (lem:line-offset point 1) () "~A is not on the screen" session))
    (lem:move-point (lem:buffer-point buffer) point)))

(defun kill-the-list ()
  (let ((buffer (lem:get-buffer lem-acp::*list-buffer-name*)))
    (when buffer (lem:delete-buffer buffer))))

(defun messages-text ()
  (let ((buffer (lem:get-buffer "*Messages*")))
    (if buffer (lem:buffer-text buffer) "")))

;;; Pure helpers

(deftest formatting-helpers
  (ok (equal (lem-acp::pad "ab" 5) "ab   "))
  (ok (equal (lem-acp::pad "abcdef" 3) "abc")))

;;; What a row says about one conversation

(deftest row-states
  (with-test-environment
    (with-fake-sessions (session) (directory)
      (ok (equal (lem-acp::row-state session) "ready"))
      (ok (not (lem-acp::session-busy-p session)))
      (ok (<= 0 (parse-integer (lem-acp::session-age session) :junk-allowed t)))
      (ok (equal (lem-acp::last-line-of session) (format nil "fake in ~A" directory)))
      (ok (equal (lem-acp::row-last-line session) (lem-acp::last-line-of session)))
      (say session "hello")
      (ok (equal (lem-acp::last-line-of session) "Hello there"))
      (testing "a question, then stopping, then the end"
        (lem-acp::send-prompt session "permission")
        (run-events (asked-p session))
        (ok (equal (lem-acp::row-state session) "needs an answer"))
        (ok (lem-acp::session-busy-p session))
        (testing "the last line shown is the question, not the buttons"
          (ok (equal (lem-acp::row-last-line session)
                     (lem-acp::question-text (first (lem-acp::session-questions session)))))
          (ok (not (search "[1]" (lem-acp::row-last-line session)))))
        (lem-acp::cancel-turn session)
        (ok (equal (lem-acp::row-state session) "stopping"))
        (run-events (state-p session :ready))
        (ok (not (lem-acp::session-busy-p session)))
        (lem-acp::end-session session "Over.")
        (ok (equal (lem-acp::row-state session) "ended"))))))

(deftest project-label
  (let ((buffer (lem:make-buffer "*label-test*" :temporary t)))
    (unwind-protect
         (ok (equal (lem-acp::session-project-label
                     (make-instance 'lem-acp::session :name "x" :directory "/tmp/shop/"
                                    :buffer buffer))
                    "shop"))
      (lem:delete-buffer buffer))))

;;; Every conversation, together

(deftest listing-every-conversation
  (with-test-environment
    (with-fake-sessions (one two) (directory)
      (ok (equal (lem-acp::every-session) (list one two)))
      (testing "the order is by SESSION-SERIAL, not by BUFFER-LIST's own order"
        (ok (< (lem-acp::session-serial one) (lem-acp::session-serial two))))
      (ok (null (lem-acp::waiting-sessions)))
      (ok (equal (lem-acp::waiting-status nil) ""))
      (lem-acp::send-prompt one "permission")
      (run-events (asked-p one))
      (ok (equal (lem-acp::waiting-sessions) (list one)))
      (ok (search "1 agent waits" (lem-acp::waiting-status nil)))
      (answer-first one))))

;;; The screen: M-x acp-list and its keys

(deftest the-screen
  (with-test-environment
    (with-fake-sessions (one two) (directory)
      (let ((buffer (lem-acp::list-buffer)))
        (unwind-protect
             (progn
               (lem-acp::redraw-list buffer)
               (ok (lem:buffer-read-only-p buffer))
               (ok (search (lem-acp::session-name one) (lem:buffer-text buffer)))
               (ok (search "ready" (lem:buffer-text buffer)))
               (ok (search (format nil "#~D" (lem-acp::session-serial one)) (lem:buffer-text buffer)))
               (setf (lem:current-buffer) buffer)
               (go-to-session buffer one)
               (ok (eq (lem-acp::session-at-point) one))
               (testing "Return goes to the conversation on this line"
                 (lem-acp::acp-list-go)
                 (ok (eq (lem:current-buffer) (lem-acp::session-buffer one)))
                 (setf (lem:current-buffer) buffer))
               (go-to-session buffer two)
               (testing "c stops the conversation on this line"
                 (lem-acp::send-prompt two "slow")
                 (run-events (lambda () (eq :working (lem-acp::session-state two))))
                 (lem-acp::acp-list-cancel)
                 (run-events (state-p two :ready)))
               (testing "k ends a conversation that is not busy, without asking first"
                 (lem-acp::acp-list-end)
                 (ok (eq :closed (lem-acp::session-state two)))
                 (ok (search "ended" (lem:buffer-text buffer)))))
          (lem:delete-buffer buffer))))))

(deftest the-whole-question-is-shown-before-answering
  (with-test-environment
    (with-fake-sessions (one two) (directory)
      (let ((buffer (lem-acp::list-buffer)))
        (unwind-protect
             (progn
               (ask-permission one 1 (format nil "echo one~%echo two~%echo three"))
               (run-events (asked-p one))
               (lem-acp::redraw-list buffer)
               (testing "the row shows the question, cut to one line, not the whole command"
                 (go-to-session buffer one)
                 (ok (not (search "echo three" (lem:buffer-text buffer))))
                 (ok (search "Allow this" (lem:buffer-text buffer))))
               (testing "going to the question shows all of it, in the right conversation"
                 (let ((question (first (lem-acp::session-questions one))))
                   (lem-acp::show-question one question)
                   (ok (eq (lem:current-buffer) (lem-acp::session-buffer one)))
                   (let ((text (lem:buffer-text (lem:current-buffer))))
                     (ok (search "echo one" text))
                     (ok (search "echo two" text))
                     (ok (search "echo three" text)))))
               (answer-first one))
          (lem:delete-buffer buffer))))))

(deftest cursor-stays-on-its-session
  (with-test-environment
    (with-fake-sessions (one two three) (directory)
      (let ((buffer (lem-acp::list-buffer))
            (elsewhere (lem:make-buffer "*elsewhere*" :temporary t)))
        (unwind-protect
             (progn
               (lem-acp::redraw-list buffer)
               (go-to-session buffer two)
               (testing "a redraw while another buffer is current keeps it on TWO"
                 (setf (lem:current-buffer) elsewhere)
                 (lem-acp::redraw-list buffer)
                 (ok (eq (lem-acp::point-session (lem:buffer-point buffer)) two)))
               (testing "even after the session above it ends and leaves the screen"
                 (lem-acp::end-session one "Over.")
                 (setf (lem:current-buffer) elsewhere)
                 (lem-acp::redraw-list buffer)
                 (ok (eq (lem-acp::point-session (lem:buffer-point buffer)) two))))
          (lem:delete-buffer elsewhere)
          (lem:delete-buffer buffer))))))

(deftest the-list-updates-itself
  (with-test-environment
    (with-fake-sessions (one) (directory)
      (unwind-protect
           (progn
             (lem-acp::acp-list)
             (let ((buffer (lem:current-buffer)))
               (ok (equal (lem:buffer-name buffer) lem-acp::*list-buffer-name*))
               (ok lem-acp::*list-timer*)
               (testing "it updates itself, by the timer alone, while it is shown"
                 (ok (search "ready" (lem:buffer-text buffer)))
                 (lem-acp::send-prompt one "permission")
                 (run-events (lambda () (search "needs an answer" (lem:buffer-text buffer))))
                 (answer-first one))))
        (lem-acp::stop-list-timer nil)
        (kill-the-list)))))

;; REDRAW-LIST-IF-SHOWN is what the timer actually calls; this checks it stops the
;; timer by itself once the list has no window, without needing a real one open
;; (splitting windows is not exercised anywhere else in this suite, and the fake
;; interface is not reliable enough for that to build a test on).
(deftest timer-stops-without-a-window
  (with-test-environment
    (with-fake-sessions (one) (directory)
      (let ((buffer (lem-acp::list-buffer)))
        (unwind-protect
             (progn
               (lem-acp::redraw-list buffer)
               (ok (null (lem:get-buffer-windows buffer)))
               (setf lem-acp::*list-timer*
                     (lem/common/timer:start-timer
                      (lem/common/timer:make-timer (lambda ()) :name "dummy") 100000))
               (lem-acp::redraw-list-if-shown)
               (ok (null lem-acp::*list-timer*)))
          (lem-acp::stop-list-timer nil)
          (lem:delete-buffer buffer))))))

(deftest killing-the-list-stops-its-timer
  (with-test-environment
    (with-fake-sessions (one) (directory)
      (unwind-protect
           (progn
             (lem-acp::acp-list)
             (ok lem-acp::*list-timer*)
             (kill-the-list)
             (ok (null lem-acp::*list-timer*))
             (testing "opened again, it keeps updating"
               (lem-acp::acp-list)
               (let ((buffer (lem:current-buffer)))
                 (lem-acp::send-prompt one "permission")
                 (run-events (lambda () (search "needs an answer" (lem:buffer-text buffer))))
                 (answer-first one))))
        (lem-acp::stop-list-timer nil)
        (kill-the-list)))))

(deftest refresh-leaves-another-buffer-alone
  (with-test-environment
    (with-fake-sessions (one) (directory)
      (let ((other (lem:make-buffer "*unrelated*" :temporary t)))
        (unwind-protect
             (progn
               (lem-acp::acp-list)
               (let ((list-buffer (lem:current-buffer)))
                 (lem:insert-string (lem:buffer-point other) "precious text")
                 (setf (lem:current-buffer) other)
                 (lem-acp::acp-list-refresh)
                 (ok (equal "precious text" (lem:buffer-text other)))
                 (ok (not (lem:buffer-read-only-p other)))
                 (ok (search (lem-acp::session-name one) (lem:buffer-text list-buffer)))))
          (lem-acp::stop-list-timer nil)
          (kill-the-list)
          (lem:delete-buffer other))))))

(deftest refresh-with-no-list-open-fails-without-touching-anything
  (with-test-environment
    (let ((other (lem:make-buffer "*unrelated-2*" :temporary t)))
      (unwind-protect
           (progn
             (lem:insert-string (lem:buffer-point other) "precious text")
             (setf (lem:current-buffer) other)
             (ok (signals (lem-acp::acp-list-refresh)))
             (ok (equal "precious text" (lem:buffer-text other))))
        (lem:delete-buffer other)))))

(deftest starting-in-the-right-project
  (with-test-environment
    (with-temporary-directory (one-directory)
      (with-temporary-directory (two-directory)
        (let* ((lem-acp:*agents* (list (list* "fake" *fake-agent*)))
               (marker-one (lem:make-buffer "*marker one*" :temporary t :directory one-directory))
               (marker-two (lem:make-buffer "*marker two*" :temporary t :directory two-directory)))
          (unwind-protect
               (progn
                 (setf (lem:current-buffer) marker-one)
                 (lem-acp::acp-list)
                 (setf (lem:current-buffer) marker-two)
                 (lem-acp::acp-list)
                 (lem-acp::acp-list-new)
                 (let ((session (first (lem-acp::open-sessions))))
                   (ok (equal (lem-acp::session-directory session) two-directory))
                   (lem-acp::close-session session)
                   (lem:delete-buffer (lem-acp::session-buffer session))))
            (lem-acp::stop-list-timer nil)
            (kill-the-list)
            (lem:delete-buffer marker-one)
            (lem:delete-buffer marker-two)))))))

;;; Finding the way back

(deftest next-waiting
  (with-test-environment
    (with-fake-sessions (one two three) (directory)
      (ok (signals (lem-acp::acp-next-waiting)))
      (lem-acp::send-prompt one "permission")
      (lem-acp::send-prompt three "permission")
      (run-events (lambda () (and (funcall (asked-p one)) (funcall (asked-p three)))))
      (lem-acp::acp-next-waiting)
      (ok (eq (lem:current-buffer) (lem-acp::session-buffer one)))
      (testing "pressing it again goes to the other one that waits, not back to itself"
        (lem-acp::acp-next-waiting)
        (ok (eq (lem:current-buffer) (lem-acp::session-buffer three))))
      (testing "and wraps around"
        (lem-acp::acp-next-waiting)
        (ok (eq (lem:current-buffer) (lem-acp::session-buffer one))))
      (answer-first one)
      (answer-first three))))

;;; M-x acp: switching to what is open, and starting another on purpose

(deftest switching-and-opening
  (with-test-environment
    (with-temporary-directory (directory)
      (let* ((lem-acp:*agents* (list (list* "fake" *fake-agent*)))
             (existing (open-fake directory))
             (marker (lem:make-buffer "*sessions-test marker*" :temporary t :directory directory)))
        (unwind-protect
             (progn
               (setf (lem:current-buffer) marker)
               (testing "M-x acp switches to the one that is already open"
                 (lem-acp::acp nil)
                 (ok (eq (lem:current-buffer) (lem-acp::session-buffer existing)))
                 (ok (= 1 (length (lem-acp::open-sessions)))))
               (setf (lem:current-buffer) marker)
               (testing "a prefix argument starts a new one anyway"
                 (lem-acp::acp 4)
                 (ok (= 2 (length (lem-acp::open-sessions)))))
               (setf (lem:current-buffer) marker)
               (testing "M-x acp-new does too"
                 (lem-acp::acp-new)
                 (ok (= 3 (length (lem-acp::open-sessions))))))
          (dolist (session (lem-acp::open-sessions))
            (lem-acp::close-session session)
            (lem:delete-buffer (lem-acp::session-buffer session)))
          (lem:delete-buffer marker))))))

;;; An agent that dies out of sight

(deftest agent-that-dies-out-of-sight
  (with-test-environment
    (with-fake-sessions (session) (directory)
      (let ((before (length (messages-text))))
        (lem-acp::send-prompt session "die")
        (run-events (state-p session :closed))
        (let ((after (subseq (messages-text) before)))
          (ok (search "fake exited" after))
          (ok (not (search "fake finished" after))))))))
