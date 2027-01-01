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

(defun open-fake (directory &optional (name "fake"))
  "Open a conversation with the fake agent in DIRECTORY, named NAME, and
wait until it is ready."
  (let ((session (lem-acp::open-session name *fake-agent* directory #'lem-acp::start-new)))
    (run-events (state-p session :ready))
    session))

(defun close-all (&rest sessions)
  (dolist (session sessions)
    (lem-acp::close-session session)
    (lem:delete-buffer (lem-acp::session-buffer session))))

(defmacro with-fake-sessions ((&rest names) (directory) &body body)
  "Bind each of NAMES to a ready conversation in a fresh temporary project,
and close all of them afterwards. With more than one, each gets its own
name (its own symbol, downcased), so a test that tells two conversations
apart by NAME has something to tell apart; a single one keeps the plain
\"fake\" other tests already expect to see."
  `(with-temporary-directory (,directory)
     (let ,(loop :for name :in names
                :collect `(,name (open-fake ,directory
                                            ,(if (rest names) (string-downcase (symbol-name name))
                                                 "fake"))))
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

;;; A short status of another conversation, in every window that is not
;;; itself a chat: which one GLOBAL-STATUS picks, and what it says.

(defmacro with-marker-window ((window) &body body)
  "Switch to a plain buffer with no session of its own, and bind WINDOW to
its window: GLOBAL-STATUS must still compute something for a window like
this one, which most windows in a real editing session are."
  `(let ((marker (lem:make-buffer "*sessions-test marker*" :temporary t)))
     (unwind-protect
          (progn
            (lem:switch-to-window (lem:pop-to-buffer marker))
            (let ((,window (lem:current-window)))
              ,@body))
       (lem:delete-buffer marker))))

(deftest global-status-is-empty-with-nothing-open
  (with-test-environment
    (with-marker-window (window)
      (ok (equal "" (lem-acp::global-status window))))))

(deftest global-status-is-empty-in-a-chat-buffer-of-its-own
  (with-test-environment
    (with-fake-sessions (one) (directory)
      (lem:switch-to-window (lem:pop-to-buffer (lem-acp::session-buffer one)))
      (ok (equal "" (lem-acp::global-status (lem:current-window)))))))

(deftest global-status-an-asking-conversation-wins-over-a-working-one
  (with-test-environment
    (with-fake-sessions (one two) (directory)
      (lem-acp::send-prompt one "slow")
      (run-events (lambda () (eq :working (lem-acp::session-state one))))
      (lem-acp::send-prompt two "permission")
      (run-events (asked-p two))
      (with-marker-window (window)
        (let ((text (lem-acp::global-status window)))
          (ok (search "two asks 1" text))
          (ok (not (search "one working" text)))))
      (lem-acp::cancel-turn one)
      (run-events (state-p one :ready))
      (answer-first two))))

(deftest global-status-names-the-working-session-as-one-phrase
  (with-test-environment
    (with-fake-sessions (one) (directory)
      (lem-acp::send-prompt one "slow")
      (run-events (lambda () (eq :working (lem-acp::session-state one))))
      (with-marker-window (window)
        (let ((text (lem-acp::global-status window)))
          ;; One phrase, no " · " between the name and its own state: "fake
          ;; working 0:03", never "fake · working 0:03".
          (ok (search (format nil "~A working " (lem-acp::session-name one)) text))))
      (lem-acp::cancel-turn one)
      (run-events (state-p one :ready)))))

(deftest global-status-the-longest-working-wins-not-the-most-recently-started
  (with-test-environment
    (with-fake-sessions (one two) (directory)
      (lem-acp::send-prompt one "slow")
      (run-events (lambda () (eq :working (lem-acp::session-state one))))
      (lem-acp::send-prompt two "slow")
      (run-events (lambda () (eq :working (lem-acp::session-state two))))
      (with-marker-window (window)
        (ok (search "one working" (lem-acp::global-status window))))
      (lem-acp::cancel-turn one)
      (lem-acp::cancel-turn two)
      (run-events (state-p one :ready))
      (run-events (state-p two :ready)))))

(deftest global-status-falls-back-to-the-most-recently-visited-not-the-oldest
  (with-test-environment
    (with-fake-sessions (one two) (directory)
      ;; ONE is the older of the two (opened first); visiting TWO (the
      ;; newer) is what UNBURY-BUFFER itself records — the same thing
      ;; actually switching to its window does, without this test also
      ;; depending on exactly how many windows that switch happens to split.
      (lem:unbury-buffer (lem-acp::session-buffer two))
      (with-marker-window (window)
        (let ((text (lem-acp::global-status window)))
          (ok (search "two" text))
          (ok (not (search "one " text))))))))

(deftest global-status-does-not-survive-its-own-conversation-ending
  (with-test-environment
    (with-fake-sessions (one) (directory)
      (with-marker-window (window)
        (ok (search (lem-acp::session-name one) (lem-acp::global-status window))))
      (lem-acp::end-session one "Over.")
      (with-marker-window (window)
        (ok (equal "" (lem-acp::global-status window)))))))

(deftest global-status-reflects-a-new-question-right-away-not-a-stale-choice
  (with-test-environment
    (with-fake-sessions (one two) (directory)
      (with-marker-window (window)
        (ok (not (search "asks" (lem-acp::global-status window)))))
      (lem-acp::send-prompt two "permission")
      (run-events (asked-p two))
      ;; No delay at all between the two calls: if the choice of which
      ;; conversation to show were still cached for a moment, this would
      ;; still show the old answer.
      (with-marker-window (window)
        (ok (search "two asks 1" (lem-acp::global-status window))))
      (answer-first two))))

(deftest global-status-names-the-seconds-correctly-not-some-huge-garbage-number
  (with-test-environment
    (with-fake-sessions (one) (directory)
      (lem-acp::send-prompt one "slow")
      (run-events (lambda () (eq :working (lem-acp::session-state one))))
      (decf (lem-acp::session-turn-time one) 5)
      (with-marker-window (window)
        (let ((text (lem-acp::global-status window)))
          (ok (search "0:05" text))
          (ok (not (search "9999" text)))))
      (lem-acp::cancel-turn one)
      (run-events (state-p one :ready)))))

(deftest the-timer-stays-for-the-global-status-with-no-chat-on-screen
  ;; The seconds in another window's modeline only move while the shared timer
  ;; redraws; with nothing on screen that counts them, it must stop.
  (with-test-environment
    (with-fake-sessions (one) (directory)
      (lem-acp::send-prompt one "slow")
      (run-events (lambda () (eq :working (lem-acp::session-state one))))
      (with-marker-window (window)
        (ok (search "working" (lem-acp::global-status window)))
        (ok lem-acp::*working-timer*)
        (lem-acp::tick-working-animation)
        (ok lem-acp::*working-timer* "the global status still counts the seconds")
        (ok (eql lem-acp::*working-interval-still* lem-acp::*working-timer-interval*)
            "once a second: only the seconds move")
        (testing "with the global status off, nothing on screen would change"
          (let ((lem-acp:*global-status* nil))
            (lem-acp::tick-working-animation)
            (ok (not lem-acp::*working-timer*)))))
      (lem-acp::cancel-turn one)
      (run-events (state-p one :ready)))))

(deftest global-status-trailer-is-always-a-plain-count-never-a-claim-about-who-asks
  (with-test-environment
    (with-fake-sessions (one two three) (directory)
      (with-marker-window (window)
        ;; ONE is shown (ready, the most recently visited); the other two,
        ;; neither asking anything yet, are just a count.
        (ok (search "+2" (lem-acp::global-status window))))
      (lem-acp::send-prompt two "permission")
      (run-events (asked-p two))
      (lem-acp::send-prompt three "permission")
      (run-events (asked-p three))
      (with-marker-window (window)
        ;; TWO is shown now (the oldest of the two that ask); its own "asks
        ;; 1" is its own state, never the trailer — the trailer still only
        ;; counts THREE, never says that it, too, asks something.
        (ok (search "two asks 1 · +2" (lem-acp::global-status window))))
      (answer-first two)
      (answer-first three))))

(deftest global-status-text-drops-the-tokens-then-the-context-then-the-trailer-before-the-name
  (with-test-environment
    (with-fake-sessions (one two three) (directory)
      (say one "status-rich")
      (let* ((name-and-state (lem-acp::session-name one))
             (context (lem-acp::context-fragment one))
             (tokens (lem-acp::turn-tokens-fragment one))
             (trailer (lem-acp::global-status-trailer one))
             (full (format nil "~A · ~A · ~A · ~A" name-and-state context tokens trailer))
             (after-tokens (format nil "~A · ~A · ~A" name-and-state context trailer))
             (after-context (format nil "~A · ~A" name-and-state trailer))
             (bare name-and-state)
             (steps (list full after-tokens after-context bare)))
        (loop :for (bigger smaller) :on steps
              :while smaller
              :do (ok (equal bigger (lem-acp::global-status-text one (lem:string-width bigger))))
                  (ok (equal smaller (lem-acp::global-status-text one (1- (lem:string-width bigger))))))
        (ok (equal "" (lem-acp::global-status-text one (1- (lem:string-width bare)))))))))

(deftest waiting-status-falls-back-when-the-global-element-has-no-room-for-its-own-name
  (with-test-environment
    (with-temporary-directory (directory)
      ;; A name so long that even GLOBAL-STATUS's own name and state alone,
      ;; with nothing else at all, do not fit: it must drop to "", not
      ;; half-cut the name — and the plain wait-count mark must then still
      ;; show in this window, or the question would go unmarked here too.
      (let ((one (open-fake directory (make-string 200 :initial-element #\x))))
        (unwind-protect
             (progn
               (lem-acp::send-prompt one "permission")
               (run-events (asked-p one))
               (with-marker-window (window)
                 (ok (equal "" (lem-acp::global-status window)))
                 (ok (search "1 agent waits" (lem-acp::waiting-status window)))))
          (close-all one))))))

(deftest global-status-off-switch
  (with-test-environment
    (with-fake-sessions (one) (directory)
      (let ((lem-acp:*global-status* nil))
        (with-marker-window (window)
          (ok (equal "" (lem-acp::global-status window))))))))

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
