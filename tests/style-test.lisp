;;;; Tests for src/style.lisp: *CHAT-LOOK*, the context meter, the working
;;;; indicator's characters, and what BARS and CARDS do to a question, a tool
;;;; call and the plan.

(uiop:define-package :lem-acp/tests/style-test
  (:use :cl :rove :lem-acp :lem-acp/client :lem-acp/tests/chat-test))
(in-package :lem-acp/tests/style-test)

(defmacro with-look ((look) &body body)
  `(let ((lem-acp:*chat-look* ,look))
     ,@body))

(defmacro with-ascii-frame (() &body body)
  `(let ((lem-acp:*ascii-frame* t))
     ,@body))

(defun working-timer-threads ()
  "Every live thread of the one shared working-animation timer — there
should never be more than one. Clearing *WORKING-TIMER* without calling
STOP-TIMER would leave one more real thread behind every turn, which that
variable alone cannot show."
  (remove-if-not (lambda (thread)
                   (and (bt2:thread-alive-p thread)
                        (search "acp-working" (or (bt2:thread-name thread) ""))))
                 (bt2:all-threads)))

(defun wait-for-no-working-timer-threads (&optional (seconds 2))
  "NIL once every thread WORKING-TIMER-THREADS found is gone, waiting up
to SECONDS of real time: STOP-TIMER asks a real thread to end, which
takes it a moment, not nothing."
  (let ((end (+ (get-internal-real-time) (round (* seconds internal-time-units-per-second)))))
    (loop :while (and (working-timer-threads) (< (get-internal-real-time) end))
          :do (lem:receive-event 0.02))
    (working-timer-threads)))

(defmacro with-real-window ((window session) &body body)
  "SESSION's own buffer, switched into the current window, bound to WINDOW,
for a test that needs a real one (its own dimensions; a resize). Switches
back before returning, always: WITH-SESSION's own cleanup deletes the
buffer, and a window still showing it when that happens makes the headless
tests unstable."
  (let ((original (gensym)))
    `(let ((,original (lem:window-buffer (lem:current-window))))
       (lem:switch-to-buffer (lem-acp::session-buffer ,session))
       (let ((,window (lem:current-window)))
         (unwind-protect
             (progn ,@body)
           (ignore-errors (lem:switch-to-buffer ,original)))))))

(deftest the-default-is-plain
  (ok (eq :plain lem-acp:*chat-look*)))

(deftest the-spinner-is-made-of-ascii
  ;; The Braille frames of 0.3 showed as an empty box in the recordings.
  (ok (plusp (length lem-acp::*spinner-frames*)))
  (ok (every (lambda (frame) (every (lambda (c) (< (char-code c) 128)) frame))
            lem-acp::*spinner-frames*)))

;;; The working animation: *WORKING-ANIMATION* (style.lisp), one shared
;;; timer for every conversation, not one per buffer.

(deftest each-style-s-frames-cycle-and-keep-their-width
  (dolist (ascii '(nil t))
    (let ((lem-acp:*ascii-frame* ascii))
      (dolist (style '(:bar :wave :blink :line))
        (let ((frames (lem-acp::animation-frames style)))
          (testing (format nil "~A, ascii-frame ~A: more than one frame, to actually cycle" style ascii)
            (ok (> (length frames) 1)))
          (testing (format nil "~A, ascii-frame ~A: every frame the same width" style ascii)
            (ok (= 1 (length (remove-duplicates (map 'list #'lem:string-width frames)))))))))))

(deftest nil-shows-no-animation-only-the-word-and-the-seconds
  (let ((lem-acp:*working-animation* nil))
    (with-session (session)
      (lem-acp::send-prompt session "slow")
      (run-events (lambda () (eq :working (lem-acp::session-state session))))
      (let ((text (lem-acp::working-text session)))
        (testing "only letters, digits, the colon of the time and a single space"
          (ok (every (lambda (c) (or (alpha-char-p c) (digit-char-p c) (member c '(#\Space #\:)))) text))
          (ok (= 1 (count #\Space text)))))
      (lem-acp::cancel-turn session)
      (run-events (state-p session :ready)))))

(deftest a-custom-working-animation-works
  (let ((lem-acp:*working-animation* (list "abc" "def")))
    (with-session (session)
      (lem-acp::send-prompt session "slow")
      (run-events (lambda () (eq :working (lem-acp::session-state session))))
      (ok (member (lem-acp::working-text session) (list "working abc 0:00" "working def 0:00") :test #'equal))
      (lem-acp::cancel-turn session)
      (run-events (state-p session :ready)))))

(deftest the-working-timer-is-gone-once-nothing-works
  ;; One timer for every conversation, not one per buffer (style.lisp):
  ;; what must be gone, once nothing is working, is that one shared timer
  ;; AND its own real thread: clearing the variable without calling
  ;; STOP-TIMER would leave one more real thread behind every turn, and
  ;; checking the variable alone would not notice. The chat is in a real
  ;; window throughout: with nothing shown the timer stops on that account
  ;; alone, which would otherwise race with these checks.
  (testing "the turn ends on its own"
    (with-session (session)
      (with-real-window (window session)
        window
        (say session "hello")
        (lem-acp::tick-working-animation)
        (ok (not lem-acp::*working-timer*))
        (ok (not (wait-for-no-working-timer-threads))))))
  (testing "the turn is cancelled"
    (with-session (session)
      (with-real-window (window session)
        window
        (lem-acp::send-prompt session "slow")
        (run-events (lambda () (search "working" (lem-acp::status-text session))))
        (ok lem-acp::*working-timer*)
        (lem-acp::cancel-turn session)
        (run-events (state-p session :ready))
        (lem-acp::tick-working-animation)
        (ok (not lem-acp::*working-timer*))
        (ok (not (wait-for-no-working-timer-threads))))))
  (testing "the agent dies"
    (with-session (session)
      (with-real-window (window session)
        window
        (say session "die")
        (run-events (state-p session :closed))
        (lem-acp::tick-working-animation)
        (ok (not lem-acp::*working-timer*))
        (ok (not (wait-for-no-working-timer-threads))))))
  (testing "the buffer is killed (ON-KILL-BUFFER's own call, CLOSE-SESSION)"
    (with-session (session)
      (with-real-window (window session)
        window
        (lem-acp::send-prompt session "slow")
        (run-events (lambda () (search "working" (lem-acp::status-text session))))
        (lem-acp::close-session session)
        (lem-acp::tick-working-animation)
        (ok (not lem-acp::*working-timer*))
        (ok (not (wait-for-no-working-timer-threads)))))))

(deftest the-timer-does-not-run-with-nothing-shown-and-starts-again-when-shown
  ;; With the chat in no window at all the shared timer must not keep
  ;; ticking on its account, since every tick redraws the screen and costs
  ;; processor time for nothing anyone can see; WORKING-TEXT, which Lem calls to draw the
  ;; status line of a window that DOES show it, starts it again.
  ;; The global status is off: another window would count the seconds, which
  ;; is a reason of its own to keep the timer (sessions-test.lisp).
  (let ((lem-acp:*global-status* nil))
    (with-session (session)
      (lem-acp::send-prompt session "slow")
      (run-events (lambda () (eq :working (lem-acp::session-state session))))
      (lem-acp::tick-working-animation)
      (ok (not lem-acp::*working-timer*) "nothing shows it: gone after one step")
      (with-real-window (window session)
        window
        (ok (stringp (lem-acp::status-text session)))
        (ok lem-acp::*working-timer* "shown now: WORKING-TEXT started it again"))
      (lem-acp::cancel-turn session)
      (run-events (state-p session :ready)))))

(deftest tick-working-animation-actually-moves-the-displayed-text
  ;; Reading the frame lists alone would not notice a TICK-WORKING-
  ;; ANIMATION that moves nothing at all: a real window, a real step, and
  ;; the status line's own text before and after it.
  (with-session (session)
    (with-real-window (window session)
      window
      (lem-acp::send-prompt session "slow")
      (run-events (lambda () (search "working" (lem-acp::status-text session))))
      (let ((before (lem-acp::status-text session)))
        (lem-acp::tick-working-animation)
        (ok (not (equal before (lem-acp::status-text session)))
           "the status line reads differently after a real step")))
    (lem-acp::cancel-turn session)
    (run-events (state-p session :ready))))

(deftest an-unknown-working-animation-value-falls-back-to-bar-not-an-error
  ;; A typo (a look's own name), T, a plain string, a vector, a list of
  ;; something other than strings, a dotted list (EVERY alone signals on
  ;; one), and an object with no readable syntax (bare ~S alone signals on
  ;; one, under the default *PRINT-READABLY*) must never signal —
  ;; ANIMATION-FRAMES falls back to :BAR's own frames every time.
  (dolist (bad (list :bars t "abc" #("a" "b") (list 1 2 3) (cons "a" "b") #'car))
    (let ((lem-acp::*working-animation-warned-p* nil))
      (testing (format nil "~S never signals, and falls back to :bar" bad)
        (ok (equal (coerce (lem-acp::animation-frames :bar) 'list)
                  (coerce (lem-acp::animation-frames bad) 'list)))))))

(deftest changing-working-animation-mid-cycle-to-a-shorter-list-is-safe
  ;; :WAVE has 14 frames, :BAR only 8: changing from one to the other in
  ;; mid-turn leaves a frame index past the end of the shorter list, so
  ;; WORKING-TEXT takes it modulo the frames of the moment.
  (with-session (session)
    (let ((lem-acp:*working-animation* :wave))
      (lem-acp::send-prompt session "slow")
      (run-events (lambda () (eq :working (lem-acp::session-state session))))
      (setf (lem-acp::session-animation-frame session) 12))
    (let ((lem-acp:*working-animation* :bar))
      (ok (stringp (lem-acp::working-text session))))
    (lem-acp::cancel-turn session)
    (run-events (state-p session :ready))))

(deftest custom-working-animation-frames-of-different-widths-are-padded-to-one
  (let ((frames (lem-acp::animation-frames (list "a" "bbbb" "cc"))))
    (ok (= 1 (length (remove-duplicates (map 'list #'lem:string-width frames)))))))

(deftest the-shared-timer-s-interval-matches-what-would-actually-move
  ;; NIL, and a list whose frames are all the same (a single-frame one,
  ;; here), tick at *WORKING-INTERVAL-STILL*: nothing drawn would change
  ;; any faster than that. :BLINK ticks at its own, slower, two-frame
  ;; cadence. :BAR ticks at the normal, fast interval.
  (with-session (session)
    (with-real-window (window session)
      window
      (lem-acp::send-prompt session "slow")
      (run-events (lambda () (search "working" (lem-acp::status-text session))))
      (testing "NIL: only the seconds move"
        (let ((lem-acp:*working-animation* nil))
          (lem-acp::working-text session)
          (ok (eql lem-acp::*working-interval-still* lem-acp::*working-timer-interval*))))
      (testing "a single-frame list: nothing in it ever changes either"
        (let ((lem-acp:*working-animation* (list "x")))
          (lem-acp::working-text session)
          (ok (eql lem-acp::*working-interval-still* lem-acp::*working-timer-interval*))))
      (testing ":BLINK ticks at its own cadence, not the normal one"
        (let ((lem-acp:*working-animation* :blink))
          (lem-acp::working-text session)
          (ok (eql 500 lem-acp::*working-timer-interval*))))
      (testing ":BAR: back to the normal, fast interval"
        (let ((lem-acp:*working-animation* :bar))
          (lem-acp::working-text session)
          (ok (eql lem-acp::*working-interval* lem-acp::*working-timer-interval*)))))
    (lem-acp::cancel-turn session)
    (run-events (state-p session :ready))))

(deftest the-context-meter
  ;; The number first, not the bar: a status line too narrow for the whole
  ;; thing still keeps the number when cut.
  (ok (equal "[##........]" (lem-acp::usage-bar-text 25)))
  (ok (equal "[..........]" (lem-acp::usage-bar-text 0)))
  (testing "never shown over 100%, whatever the agent sends"
    (ok (equal "[##########]" (lem-acp::usage-bar-text 140)))))

(deftest the-status-line-says-how-full-the-context-is
  ;; The usage the agent sends reaches the status line as a percentage.
  (with-session (session)
    (say session "usage")
    (ok (search "50/200 25% [##........]" (lem-acp::status-text session)))))

(deftest the-percentage-stays-near-the-front-even-with-a-long-plan-step
  ;; The meter comes before the plan, so a long step cannot push
  ;; the percentage out of a merely narrow window — checked by its own
  ;; position, not only that it is there at all.
  (with-session (session)
    (say session "usage")
    (setf (lem-acp::session-plan-entries session)
          (list (object "content" "a very long step name that goes on and on and on and on"
                        "status" "in_progress")))
    (let ((text (lem-acp::status-text session)))
      (ok (< (search "[##" text) (search "Plan" text))))))

(deftest the-text-invariant-holds-in-every-look
  ;; What chat-test.lisp's NO-TEXT-IS-LOST-REORDERED-OR-REPEATED checks for
  ;; PLAIN: markdown on and off must give the same buffer text, at any chunk
  ;; size, whatever the look, compared against the text actually sent (not
  ;; against itself: a text-vs-itself comparison would pass even if both
  ;; sides lost the same thing). A look's own header is in both sides alike,
  ;; so it cancels out of the comparison.
  (let ((input (format nil "a *flood* of `text`~%with more than one line~%and a [link](https://x)")))
    (dolist (look '(:plain :bars :cards))
      (with-look (look)
        (let ((off (lem-acp/tests/chat-test::fed-text input 1000 nil)))
          (testing (format nil "look ~A: renders the same with markdown off as the plain input" look)
            (ok (search input off)))
          (dolist (size '(1 3 1000))
            (testing (format nil "look ~A, ~D characters at a time" look size)
              (ok (equal (lem-acp/tests/chat-test::fed-text input size t) off)))))))))

(deftest a-question-is-framed-in-the-new-looks
  (with-ascii-frame ()
    (dolist (look '(:bars :cards))
      (with-look (look)
        (with-session (session)
          (lem-acp::send-prompt session "permission")
          (run-events (asked-p session))
          (let* ((width (lem-acp::chat-width session))
                 (top (format nil "+~A+" (make-string (- width 2) :initial-element #\-))))
            (testing (format nil "~A: the whole command still shows" look)
              (ok (shows-p session "$ ls -la /tmp")))
            (testing (format nil "~A: the frame is its own line, not glued to the title" look)
              (ok (search (format nil "~A~%? Allow" top) (text session))))
            (testing (format nil "~A: the choices are each on their own line" look)
              (ok (search (format nil "[1] Allow once~%") (text session)))))
          (answer-with session "Allow once")
          (run-events (state-p session :ready)))))))

(deftest a-question-is-not-framed-in-plain
  (with-ascii-frame ()
    (with-session (session)
      (lem-acp::send-prompt session "permission")
      (run-events (asked-p session))
      (ok (not (search "+---" (text session))))
      (answer-with session "Allow once")
      (run-events (state-p session :ready)))))

(deftest a-question-s-frame-follows-the-window-width
  ;; No line of the frame may ever wrap.
  (with-ascii-frame ()
    (with-look (:bars)
      (ok (= (- 60 3) (let ((lem-acp::*default-width* 60))
                        (with-session (session)
                          (lem-acp::chat-width session))))))))

(deftest a-question-does-not-repeat-its-tool-s-header
  ;; The tool call that is waiting for this answer already showed "tool
  ;; HH:MM"; the question right after it must not show it again.
  (with-look (:bars)
    (with-session (session)
      (lem-acp::send-prompt session "permission")
      (run-events (asked-p session))
      (let ((count 0) (start 0))
        (loop :for pos := (search "tool  " (text session) :start2 start)
              :while pos :do (incf count) (setf start (1+ pos)))
        (ok (= 1 count)))
      (answer-with session "Allow once")
      (run-events (state-p session :ready)))))

(deftest each-speaker-has-its-own-colour
  (let ((attrs (mapcar #'lem-acp::speaker-attribute '(:user :agent :tool :thought :question))))
    (testing "five different attributes, not the same one five times"
      (ok (= 5 (length (remove-duplicates attrs)))))
    (testing "a question that waits uses the same orange as its title"
      (ok (eq 'lem-acp::question-attribute (lem-acp::speaker-attribute :question))))))

(deftest tool-calls-in-cards-put-the-state-at-the-right
  (with-look (:cards)
    (with-session (session)
      (say session "tool")
      (ok (shows-p session "Edit a.txt"))
      (let ((line-start (shows-p session "Edit a.txt")))
        (ok (< line-start (shows-p session "[done]")))))))

;;; The plan: always in the transcript, in every look, with the step in
;;; progress named in the status line next to the meter, and no window of
;;; its own (style.lisp says why).

(deftest the-plan-is-always-written-in-the-transcript-in-every-look
  (dolist (look '(:plain :bars :cards))
    (with-look (look)
      (with-session (session)
        (say session "plan")
        (testing (format nil "~A: the plan is in the record" look)
          (ok (shows-p session "[x] look")))
        (testing (format nil "~A: the status line names the step in progress, next to the meter" look)
          (ok (search "Plan 1/2: fix" (lem-acp::status-text session))))))))

(deftest the-plan-summary-counts-and-cuts-to-fit
  (let ((entries (list (object "content" "Read the file" "status" "completed")
                       (object "content" "Edit it" "status" "in_progress")
                       (object "content" "Run the tests" "status" "pending"))))
    (ok (equal "Plan 1/3" (lem-acp::plan-title entries)))
    (ok (equal "Plan 1/3: Edit it" (lem-acp::plan-summary entries)))
    (testing "a step in progress is not only a different mark"
      (ok (not (eq (lem-acp::ensure-attribute 'lem-acp::plan-current-attribute)
                  (lem-acp::ensure-attribute 'lem-acp::dim-attribute)))))
    (testing "cut to fit"
      (ok (equal "Plan 0/1: a very long step inde..."
                (lem-acp::plan-summary (list (object "content" "a very long step indeed, truly"
                                                      "status" "in_progress"))))))
    (testing "an empty step names nothing, not a bare colon"
      (ok (equal "Plan 0/1" (lem-acp::plan-summary (list (object "content" "" "status" "in_progress"))))))))

(deftest the-plan-popup-shows-the-steps-around-the-one-in-progress
  ;; Only the steps around the one in progress are drawn (PLAN-WINDOW-
  ;; RANGE), rather than the whole plan with a point moved to that step, so
  ;; no window, and no point to move, is needed to prove it works.
  (let* ((entries (loop :for i :from 0 :below 60
                       :collect (object "content" (format nil "step ~D" i)
                                        "status" (cond ((< i 30) "completed")
                                                        ((= i 30) "in_progress")
                                                        (t "pending")))))
         (buffer (lem:make-buffer "plan-window-test" :temporary t :enable-undo-p nil)))
    (multiple-value-bind (start end) (lem-acp::plan-window-range entries lem-acp::*plan-popup-steps*)
      (testing "a window around the step in progress, not the start of a long plan"
        (ok (<= start 30 (1- end)))
        (ok (<= (- end start) lem-acp::*plan-popup-steps*)))
      (ok (plusp start) "steps before the window are left out")
      (ok (< end 60) "steps after the window are left out too"))
    (lem-acp::draw-plan-popup entries (lem:buffer-point buffer) lem-acp::*plan-popup-steps*)
    (let ((text (lem:buffer-text buffer)))
      (testing "the step in progress is drawn, with what was left out on both sides counted"
        (ok (search "step 30" text))
        (ok (search "more" text)))
      (testing "the start of the plan, long before the step in progress, is not"
        (ok (not (search "step 0" text))))))
  (testing "no step in progress: the window starts at the first one"
    (let ((entries (list (object "content" "a" "status" "pending")
                         (object "content" "b" "status" "pending"))))
      (multiple-value-bind (start end) (lem-acp::plan-window-range entries lem-acp::*plan-popup-steps*)
        (ok (= 0 start))
        (ok (= 2 end))))))

(deftest fewer-steps-are-shown-in-a-shorter-window
  ;; A loose range (*PLAN-POPUP-LEAST-STEPS* to *PLAN-POPUP-STEPS*) is
  ;; always true and so proves nothing: exact counts, computed the same
  ;; way PLAN-POPUP-STEP-COUNT itself does, from both of its bounds.
  (with-session (session)
    (with-real-window (window session)
      (lem:window-set-size window (lem:window-width window) 20)
      (ok (= 9 (lem-acp::plan-popup-step-count window))
         "even a tall window keeps to about a third of the whole display")
      (lem:window-set-size window (lem:window-width window) 12)
      (ok (= 8 (lem-acp::plan-popup-step-count window))
         "fewer steps in a shorter window"))))

(deftest the-popup-does-not-open-in-a-frame-too-short-for-the-step-in-progress
  ;; Below *PLAN-POPUP-LEAST-FRAME-ROWS*, PLAN-POPUP-STEP-COUNT's own
  ;; bounds can no longer reliably keep the step in progress on screen at
  ;; all (at 10 and 8 rows it is hidden some of the time): nothing opens.
  (with-session (session)
    (with-real-window (window session)
      (lem:window-set-size window (lem:window-width window) 11)
      (ok (not (lem-acp::plan-popup-step-count window)))
      (say session "plan")
      (lem-acp::show-plan-popup session)
      (ok (not (lem:frame-message-window (lem:current-frame)))))))

(deftest a-very-long-step-is-cut-in-the-popup
  ;; A step of 300 characters, uncut, would take several lines on its own
  ;; and push the step in progress out of view.
  (let ((entries (list (object "content" (make-string 300 :initial-element #\x) "status" "in_progress")))
        (buffer (lem:make-buffer "plan-cut-test" :temporary t :enable-undo-p nil)))
    (lem-acp::draw-plan-popup entries (lem:buffer-point buffer) lem-acp::*plan-popup-steps*)
    (ok (<= (reduce #'max (lem-acp::lines (lem:buffer-text buffer)) :key #'lem:string-width)
           (+ 20 lem-acp::*plan-popup-step-width*)))))

(deftest the-plan-popup-buffer-has-line-wrap-off
  ;; As Lem's own popup-message buffer does (SRC/EXT/POPUP-MESSAGE.LISP)
  ;; — without it, a line wraps instead of running past the window, and
  ;; the popup sizes itself around that, so every step took two lines and
  ;; pushed the step in progress out.
  ;; :BUFFER alone reads NIL for an ordinary buffer too, whether or not
  ;; anything was ever set on it, so it cannot tell an actual override
  ;; apart from nothing being there at all; :DEFAULT falls back to the
  ;; global value (T) when nothing local is set, so only :DEFAULT can.
  (with-session (session)
    (ok (lem:variable-value 'lem:line-wrap :default (lem:make-buffer "plain-test" :temporary t :enable-undo-p nil))
       "an ordinary buffer wraps, by default")
    (ok (not (lem:variable-value 'lem:line-wrap :default (lem-acp::plan-popup-buffer session)))
       "the popup's own buffer was actually told not to")))

(deftest the-plan-popup-never-covers-a-question-that-waits
  ;; SHOW-PLAN-POPUP refuses to open while a question is open; ASK (chat.lisp)
  ;; also clears any popup message already open, the moment a new one
  ;; arrives. Both are checked against Lem's own FRAME-MESSAGE-WINDOW, not a
  ;; slot of ours, which would prove nothing if the real close never
  ;; happened.
  ;; A real window, with the chat buffer in it: ASK also shows
  ;; a different message ("X asks: ...") when the chat is in no window at
  ;; all, which would otherwise occupy FRAME-MESSAGE-WINDOW for an
  ;; unrelated reason and give this test a false pass.
  (with-session (session)
    (with-real-window (window session)
      window
      (say session "plan")
      (lem-acp::show-plan-popup session)
      (ok (lem:frame-message-window (lem:current-frame)) "the popup actually opened")
      (lem-acp::send-prompt session "permission")
      (run-events (asked-p session))
      (ok (not (lem:frame-message-window (lem:current-frame)))
         "a question that just arrived is never covered")
      (testing "and the popup refuses to open at all while one still waits"
        ;; SEND-NOW cleared the entries for this new turn; set them again,
        ;; as if this turn had sent its own plan too, or this half would pass
        ;; for the wrong reason: an empty plan, not the question check.
        (setf (lem-acp::session-plan-entries session)
              (list (object "content" "a step" "status" "in_progress")))
        (lem-acp::show-plan-popup session)
        (ok (not (lem:frame-message-window (lem:current-frame)))))
      (answer-with session "Allow once")
      (run-events (state-p session :ready)))))

(deftest the-plan-popup-never-covers-another-conversations-question
  ;; Looking only at its own session's questions, SHOW-PLAN-POPUP could
  ;; open a plan over a question of a DIFFERENT conversation, on screen
  ;; beside it. ANY-VISIBLE-QUESTION-P looks at every window — checked
  ;; here with the chat SESSION-A's plan would open
  ;; in not even shown: SHOW-PLAN-POPUP never gets that far, since the
  ;; question in SESSION-B's own window, on screen, already refuses it.
  (with-session (session-a)
    (with-session (session-b)
      (say session-a "plan")
      (with-real-window (window-b session-b)
        window-b
        (lem-acp::send-prompt session-b "permission")
        (run-events (asked-p session-b))
        (ok (lem-acp::any-visible-question-p) "session B's question is visible")
        (lem-acp::show-plan-popup session-a)
        (ok (not (lem:frame-message-window (lem:current-frame)))
           "session A's plan never opens while B's question waits, visible beside it")
        (answer-with session-b "Allow once")
        (run-events (state-p session-b :ready))))))

(deftest the-plan-summary-is-cleared-by-a-turn-without-a-plan-and-by-the-end
  ;; A later turn that sends no plan of its own, or a conversation that
  ;; has ended, must not keep naming an old step that is no longer current,
  ;; as in "closed, Plan 30/60: step number 30".
  (with-session (session)
    (say session "plan")
    (ok (search "Plan 1/2" (lem-acp::status-text session)) "the plan is there after its own turn")
    (say session "hello")
    (ok (not (search "Plan" (lem-acp::status-text session))) "gone: this turn sent none")
    (say session "plan")
    (ok (search "Plan 1/2" (lem-acp::status-text session)))
    (lem-acp::end-session session "ended")
    (ok (not (search "Plan" (lem-acp::status-text session))) "gone: the conversation ended")))

(deftest a-question-drawn-in-no-window-is-corrected-when-one-shows-it
  ;; A question (or any width-dependent frame) drawn while the chat is in no window at all is sized for
  ;; *DEFAULT-WIDTH*; showing the buffer afterward is not a resize of an
  ;; existing window, so STYLE-ON-RESIZE alone never ran for it.
  ;; *WINDOW-SHOW-BUFFER-FUNCTIONS* covers exactly this.
  (with-ascii-frame ()
    (with-look (:bars)
      (with-session (session)
        (lem-acp::send-prompt session "permission")
        (run-events (asked-p session))
        (testing "drawn with no window at all: *DEFAULT-WIDTH*, wider than the window below"
          (ok (> (lem-acp::chat-width session) 50)))
        (with-real-window (window session)
          (lem:window-set-size window 50 (lem:window-height window))
          (dolist (line (remove-if-not (lambda (line) (and (plusp (length line)) (eql (char line 0) #\+)))
                                       (lem-acp::lines (text session))))
            (ok (<= (lem:string-width line) (lem:window-width window)))))
        (answer-with session "Allow once")
        (run-events (state-p session :ready))))))

;;; A resize: never moves a point inside a question's own body, in any
;;; look, including PLAIN; a question's frame reflows whether it still waits
;;; or is already answered.

(deftest resizing-never-moves-a-point-inside-a-question
  (dolist (look '(:plain :bars :cards))
    (with-look (look)
      (with-session (session)
        (lem-acp::send-prompt session "permission")
        (run-events (asked-p session))
        (let* ((buffer (lem-acp::session-buffer session))
               (pos (shows-p session "ls -la"))
               ;; :RIGHT-INSERTING, not :TEMPORARY: a temporary point is not
               ;; moved when text before it is edited, so it cannot tell "the
               ;; frame above was redrawn a different width, and everything
               ;; after it shifted along with it" (correct) apart from "the
               ;; question itself was deleted and reinserted" (the bug this
               ;; checks for) — both would leave it pointing at the wrong
               ;; raw offset. A real point does the first automatically, so
               ;; what is left to check is whether it still reads "ls -la".
               (point (lem:copy-point (lem:buffer-start-point buffer) :right-inserting)))
          (lem:character-offset point pos)
          (with-real-window (window session)
            (lem:window-set-size window (- (lem:window-width window) 5) (lem:window-height window)))
          (testing (format nil "~A: the point inside the question's command did not move" look)
            (ok (lem:looking-at point "ls -la"))))
        (answer-with session "Allow once")
        (run-events (state-p session :ready))))))

(deftest an-answered-question-s-frame-is-still-corrected-by-a-later-resize
  ;; With *ASCII-FRAME*, a frame's top and bottom lines start with "+", not
  ;; "-" (only the rule between the corners is "-"). The test also checks
  ;; that some line was actually found, so an empty match cannot pass
  ;; silently.
  (with-ascii-frame ()
    (with-look (:bars)
      (with-session (session)
        (lem-acp::send-prompt session "permission")
        (run-events (asked-p session))
        (answer-with session "Allow once")
        (run-events (state-p session :ready))
        (with-real-window (window session)
          (lem:window-set-size window 30 (lem:window-height window))
          (let ((frame-lines (remove-if-not (lambda (line) (and (plusp (length line)) (eql (char line 0) #\+)))
                                            (lem-acp::lines (text session)))))
            (ok (plusp (length frame-lines)) "some frame line was actually found")
            (dolist (line frame-lines)
              (ok (<= (lem:string-width line) (lem:window-width window))))))))))

(deftest a-resize-then-an-answer-leaves-exactly-one-bottom-frame
  ;; REDRAW-AREA moves the redrawn AREA's own END point, and that alone
  ;; does not tell the question's own body AREA
  ;; (bigger, covering the frame too) that the bottom frame it thinks it
  ;; ends at has just moved. A later redraw of the body whole (here, the
  ;; answer) would then leave the OLD bottom frame line behind, glued to
  ;; the new one.
  ;; Counted by the CHARACTER, not the line: such a leftover is glued to the end of the same line
  ;; ("+----++----+"), still one line, but with six corners, not four.
  (with-ascii-frame ()
    (with-look (:bars)
      (with-session (session)
        (lem-acp::send-prompt session "permission")
        (run-events (asked-p session))
        (with-real-window (window session)
          (lem:window-set-size window 30 (lem:window-height window)))
        (answer-with session "Allow once")
        (run-events (state-p session :ready))
        (ok (= 4 (count #\+ (text session)))
           "one top frame and one bottom frame, four corners, not a second one glued on")))))

(deftest a-resize-then-a-tool-call-update-leaves-exactly-one-bottom-frame
  ;; The same, through the other way a question is drawn again: a
  ;; TOOL-CALL-UPDATE redraws the question whole too (DRAW-QUESTION is the AREA's own DRAW).
  (with-ascii-frame ()
    (with-look (:bars)
      (with-session (session)
        (lem-acp::send-prompt session "permission")
        (run-events (asked-p session))
        (with-real-window (window session)
          (lem:window-set-size window 30 (lem:window-height window)))
        (lem-acp::update-tool session (object "toolCallId" "t2" "title" "List files"))
        (ok (= 4 (count #\+ (text session))) "one top frame and one bottom frame, four corners")
        (answer-with session "Allow once")
        (run-events (state-p session :ready))))))

(deftest the-window-shows-from-the-top-after-a-turn-when-everything-fits
  ;; A CARDS header's rule fills out to the window's own width, computed
  ;; when it is drawn. One drawn before a later resize is sized for a
  ;; wider window than that resize then leaves, and does not shrink on its
  ;; own: it wraps, which once left the window scrolled past the top of a
  ;; conversation that would otherwise fit on one screen. REDRAW-RESIZABLE
  ;; (style.lisp) fixes the header itself, on the same resize that narrows
  ;; the window.
  (with-look (:cards)
    (with-session (session)
      (let ((buffer (lem-acp::session-buffer session)))
        (with-real-window (window session)
          ;; Tall enough that the whole exchange below fits on one screen,
          ;; whatever its exact line count: the property under test does
          ;; not depend on guessing that count.
          (lem:window-set-size window 100 60)
          (say session "hello")
          (lem:window-set-size window 40 60)
          (say session "hello")
          (testing "no card header, drawn before the narrower width, is wider than it now"
            ;; An ordinary long line (a note, an agent's own prose) may
            ;; always run past the window and just wrap, in any look: not
            ;; what this checks. Only a CARDS header fills out to the
            ;; window's width on its own, so only its own line, known by
            ;; its leading rule character, is at risk of going stale.
            (dolist (line (remove-if-not (lambda (line) (and (plusp (length line))
                                                              (eql (char line 0) (lem-acp::rule-char))))
                                         (lem-acp::lines (text session))))
              (ok (<= (lem:string-width line) (lem:window-width window)))))
          (ok (lem:point= (lem:window-view-point window) (lem:buffer-start-point buffer))))))))

;;; A later DEFINE-KEY on the same keys silently replaces an earlier one, so
;;; ask Lem what the keys run in a chat, not what some file says.

(deftest the-plan-has-a-key-of-its-own-in-the-chat
  (with-session (session)
    (with-real-window (window session)
      window
      (lem:change-buffer-mode (lem-acp::session-buffer session) 'lem-acp:acp-mode)
      (flet ((runs (keys)
               (lem-core::find-keybind (lem-core::parse-keyspec keys))))
        (ok (eq 'lem-acp:acp-toggle-plan (runs "C-c C-y")))
        (ok (eq 'lem-acp:acp-previous-item (runs "C-c C-p")))))))

;;; M-x acp-cd puts a new session in the same buffer, under the text already
;;; there: what that buffer was drawn with has to carry over.

(deftest moving-a-conversation-keeps-its-look-and-its-frames
  (with-ascii-frame ()
    (with-look (:bars)
      (with-session (session project)
        (lem-acp::send-prompt session "permission")
        (run-events (asked-p session))
        (answer-with session "Allow once")
        (run-events (state-p session :ready))
        (let ((new (let ((lem-acp:*chat-look* :plain))
                     (lem-acp::acp-cd-to session (namestring (uiop:temporary-directory))))))
          (unwind-protect
               (progn
                 (run-events (state-p new :ready))
                 (ok (eq :bars (lem-acp::session-look new))
                     "one buffer is not drawn in two looks")
                 (with-real-window (window new)
                   (lem:window-set-size window 30 (lem:window-height window))
                   (let ((frame-lines (remove-if-not
                                       (lambda (line) (and (plusp (length line)) (eql (char line 0) #\+)))
                                       (lem-acp::lines (text new)))))
                     (ok (plusp (length frame-lines)) "the old question's frame is still there")
                     (dolist (line frame-lines)
                       (ok (<= (lem:string-width line) (lem:window-width window))
                           "and follows the window's width")))))
            (lem-acp::close-session new)))))))

;;; A header's time is read once, when its turn begins, not the time of
;;; whatever later resize happens to redraw it; a resumed conversation's
;;; old messages have no turn of their own in this session, so no time.

(deftest a-cards-header-s-time-does-not-change-on-a-later-resize
  ;; SESSION-TURN-TIME is forced to an hour clearly different from the one
  ;; the header was drawn with, right before the resize: within the same
  ;; minute as the original draw, code that reads the clock at redraw time
  ;; would show the same HH:MM anyway, and the test could not tell.
  (with-look (:cards)
    (with-session (session)
      (say session "hello")
      (let ((original (lem-acp::short-time (lem-acp::session-turn-time session))))
        (ok (search original (text session)))
        (setf (lem-acp::session-turn-time session) (- (get-universal-time) (* 3 60 60)))
        (with-real-window (window session)
          (lem:window-set-size window (- (lem:window-width window) 7) (lem:window-height window)))
        (ok (search original (text session)) "the time the header was drawn with, unchanged")
        (ok (not (search (lem-acp::short-time (lem-acp::session-turn-time session)) (text session)))
           "not the forced, clearly different hour")))))

(deftest a-resumed-conversation-s-old-messages-have-no-turn-time
  (with-look (:bars)
    (call-with-session
     (lambda (session project)
       (declare (ignore project))
       (run-events (asked-p session))
       (answer-with session (lem-acp::option-label
                             (second (lem-acp::question-options
                                     (first (lem-acp::session-questions session))))))
       (run-events (state-p session :ready))
       (ok (shows-p session "It was."))
       (ok (not (lem-acp::session-turn-time session))))
     #'lem-acp::start-old)))

;;; *CHAT-LOOK* is read once, into the session's own LOOK, when its buffer
;;; is set up: changing the global afterward must never reach into an
;;; already-open conversation.

(deftest changing-chat-look-does-not-reach-into-an-open-conversation
  (with-look (:plain)
    (with-session (session)
      (ok (eq :plain (lem-acp::session-look session)))
      (let ((lem-acp:*chat-look* :bars))
        (say session "hello"))
      (ok (eq :plain (lem-acp::session-look session)))
      (testing "still PLAIN: no header was drawn for this turn"
        (ok (not (search "fake  " (text session))))))))
