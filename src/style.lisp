;;;; How a conversation looks: *CHAT-LOOK* picks between the look of 0.3
;;;; (:PLAIN, the default, unchanged), :BARS and :CARDS. Read once, when a
;;;; conversation's buffer is set up, into the session's own LOOK slot
;;;; (chat.lisp): changing the global afterward never mixes one buffer
;;;; between two looks, and everything below reads the session's own value,
;;;; never the global, so two conversations can be drawn in two different
;;;; looks side by side.
;;;;
;;;; Nothing here may hide, cut or change the text of a permission question or
;;;; of a tool call that waits for an answer, and nothing here may add to, drop
;;;; from or reorder what the agent itself said: the header lines, rules and
;;;; margin this file draws are the editor's own marks, the same kind as the
;;;; "> " of a prompt or the "[done]" of a finished tool call (chat.lisp).
;;;;
;;;; A resize never moves a window's point: redrawing a rule or a frame line
;;;; uses its own small AREA, never the bigger one a tool call or a question's
;;;; own body already has, and the body itself is never touched by a resize.

(in-package :lem-acp)

(defvar *chat-look* :plain
  "How a conversation is drawn: :PLAIN (the default), :BARS or
:CARDS. Read once, into the session's own LOOK, when a conversation's
buffer is set up (SESSION-LOOK, in chat.lisp); changing this variable only
takes effect for a conversation started after that.")

;;; Rule, bar and frame characters: box-drawing where the display can show
;;; them (every UTF-8 terminal, and the window version, can); *ASCII-FRAME*
;;; switches to plain characters for one that cannot.

(defvar *ascii-frame* nil
  "T draws a rule, the margin bar and a question's frame with plain ASCII
characters. NIL, the default, draws them with box-drawing characters.")

(defun rule-char () (if *ascii-frame* #\- #\─))
(defun bar-char () (if *ascii-frame* #\| #\▌))

(defun corner (which)
  (if *ascii-frame*
      "+"
      (ecase which (:top-left "┌") (:top-right "┐") (:bottom-left "└") (:bottom-right "┘"))))

;;; Colours, one per speaker. Not the theme's :base0X: EMACS-DARK and
;;; EMACS-LIGHT (the themes the recordings use, and the two Lem ships under
;;; "M-x load-theme" by that exact name) define none of the sixteen base
;;; colours at all, so every :baseXX attribute silently falls back to the
;;; theme's plain foreground — confirmed by reading GET-COLOR-THEME-COLOR,
;;; which returns NIL for an undefined key, and ENSURE-COLOR, which then
;;; leaves the attribute unset, and every bar would be the same white. Named
;;; colours, with a :light and a :dark variant, are what the rest of this package already uses for
;;; anything that must read on both (QUESTION-ATTRIBUTE, ERROR-ATTRIBUTE,
;;; ADDED-ATTRIBUTE, REMOVED-ATTRIBUTE, in text.lisp) — the same pattern,
;;; here.

(define-attribute bar-user-attribute
  (:light :foreground "blue") (:dark :foreground "deep sky blue"))
(define-attribute bar-agent-attribute
  (:light :foreground "dark green") (:dark :foreground "pale green"))
(define-attribute bar-tool-attribute
  (:light :foreground "dark magenta") (:dark :foreground "plum"))
(define-attribute bar-thought-attribute
  (:light :foreground "gray45") (:dark :foreground "gray60"))
(define-attribute rule-attribute
  (:light :foreground "gray45") (:dark :foreground "gray60"))

(defun speaker-attribute (speaker)
  "SPEAKER's own colour: :QUESTION (a question that waits) gets the same
orange QUESTION-ATTRIBUTE already draws its title in, not a colour of its
own, so a waiting question stands out in the margin the same way it already
does in its text."
  (ecase speaker
    (:user 'bar-user-attribute)
    (:agent 'bar-agent-attribute)
    (:tool 'bar-tool-attribute)
    (:thought 'bar-thought-attribute)
    (:question 'question-attribute)))

(defun speaker-label (session speaker)
  (ecase speaker
    (:user "you")
    (:agent (session-name session))
    (:tool "tool")
    (:thought "thinking")
    (:question "tool")))

(defun short-time (universal-time)
  "UNIVERSAL-TIME as hours and minutes: a turn's header does not need to
the second. UNIVERSAL-TIME is NIL for a message with no turn of its own to
read the time from (a resumed conversation's old messages): NIL in,
nothing shown, rather than a wrong time."
  (when universal-time
    (multiple-value-bind (second minute hour) (decode-universal-time universal-time)
      (declare (ignore second))
      (format nil "~2,'0D:~2,'0D" hour minute))))

(defun cut-to (text width)
  (if (<= (string-width text) width)
      text
      (format nil "~A..." (subseq text 0 (max 0 (- width 3))))))

;;; "working ...": the animation while the agent works, and the seconds,
;;; where WORKING-TEXT puts them (STATUS-LINE, status.lisp).
;;;
;;; One timer for every conversation that is working, not one per buffer:
;;; firing a timer is what makes Lem redraw at all (a timer's own thread
;;; calls SEND-EVENT, whose closure runs the timer's own function and then
;;; REDRAW-DISPLAY, unconditionally — read from LEM-CORE's own SEND-TIMER-
;;; NOTIFICATION method, SRC/LEM.LISP). A timer kept running whenever
;;; anything, anywhere, was still working cost several percent of a core
;;; even with every working conversation hidden, since Lem redraws after
;;; every tick whether or not anything on screen would change. The timer
;;; now runs only while some window shows a conversation whose own status
;;; text the animation can actually change — not one with a question
;;; waiting or being cancelled, which show a fixed word instead (STATUS-
;;; TEXT, chat.lisp) — and ticks once a second, not ten, whenever nothing
;;; would visibly move any faster than that: *WORKING-ANIMATION* NIL, or
;;; every one of its frames reading the same. Kept to Lem's own public
;;; REDRAW-DISPLAY throughout, not an internal, version-specific redraw of
;;; our own, so this keeps working across Lem versions.

(defvar *working-animation* :bar
  "How the working indicator moves, in the status line, while an agent
works: :BAR (four cells filling from the left and emptying again, the
default), :WAVE (one cell rising and sinking), :BLINK (one dot, on and
off), :LINE (a spinner of plain characters), or NIL for none — only the
word and the seconds. A list of strings is taken as the user's own
frames, shown in turn, cut and padded to one width so nothing after it
jumps. Anything else — an unknown keyword, a non-list, a list that is
not all strings, a dotted list, an object with no readable syntax —
never signals: ANIMATION-FRAMES falls back to :BAR and says so once, in
the echo area. Read fresh every step: changing it takes effect at once,
in every conversation, not only a new one, and never signals even mid-
cycle, with the frames of the moment shorter than before.")

(defparameter *working-interval* 100
  "Milliseconds between steps of the working animation: about ten a second.")

(defparameter *working-interval-still* 1000
  "Milliseconds between steps while nothing would visibly move: *WORKING-
ANIMATION* NIL, or every one of its frames reading the same, as a single-
frame list does — only the seconds change then, which do not need ten
steps a second.")

(defparameter *bar-frames-unicode* #("░   " "░░  " "░░░ " "░░░░" "░░░ " "░░  " "░   " "    ")
  "Four cells, filling from the left and emptying again, with one empty
beat before it fills again.")
(defparameter *bar-frames-ascii* #("[=   ]" "[==  ]" "[=== ]" "[====]" "[=== ]" "[==  ]" "[=   ]" "[    ]"))

(defparameter *wave-frames-unicode* #("▁" "▂" "▃" "▄" "▅" "▆" "▇" "█" "▇" "▆" "▅" "▄" "▃" "▂")
  "One cell, rising from an eighth of its height to full and sinking again.")
(defparameter *wave-frames-ascii* #("." ":" "o" "O" "o" ":"))

(defparameter *blink-frames-unicode* #("●" " ")
  "One dot, on for half the cycle and off for the other half: two frames,
each a full half-cycle on its own, not several identical ones in a row —
WORKING-INTERVAL ticks these at their own, slower cadence, since every
tick already changes what is shown.")
(defparameter *blink-frames-ascii* #("o" " "))

(defparameter *spinner-frames* #("|" "/" "-" "\\")
  "*WORKING-ANIMATION* :LINE: every terminal font has these. The dots of a
Braille spinner do not: 0.3's own recordings showed each one as an empty
box.")

(defparameter *custom-frame-width* 12
  "A user's own working-animation frame is cut to about this many
columns: a string of 200 characters must not push the seconds and
everything after them off whatever is drawing it.")

(defun pad-frames (frames)
  "FRAMES, every one cut to one line and to *CUSTOM-FRAME-WIDTH*, then
padded with spaces to the widest of them, by STRING-WIDTH: all one width,
so nothing after them jumps, whatever the user's own strings looked
like."
  (let* ((lines (mapcar (lambda (frame) (cut-to (one-line frame) *custom-frame-width*)) frames))
         (width (reduce #'max lines :key #'string-width :initial-value 0)))
    (mapcar (lambda (line) (concatenate 'string line (make-string (- width (string-width line))
                                                                  :initial-element #\Space)))
            lines)))

(defvar *working-animation-warned-p* nil
  "True once a problem with *WORKING-ANIMATION* has already been said in
the echo area: said once, not on every step.")

(defun bad-working-animation (why style)
  "Says WHY, and STYLE itself, once, in the echo area — IGNORE-ERRORS
around the whole thing, not only around the frames (ANIMATION-FRAMES):
the whole point is never to signal, and both MESSAGE itself (which needs
a current frame, not guaranteed in every context this can run in) and
printing STYLE (which can be anything at all: a dotted list, a function,
an object with no readable syntax) can fail on their own."
  (unless *working-animation-warned-p*
    (setf *working-animation-warned-p* t)
    (ignore-errors
      (let ((*print-readably* nil) (*print-circle* t) (*print-length* 5))
        (message "lem-acp:*working-animation* ~A (~S): showing :bar instead." why style)))))

(defun animation-frames (style)
  "One cycle of frames for STYLE: equal-width strings, in order, or NIL
for no animation. Never signals: anything that is not NIL, a known
keyword or a proper list of strings falls back to :BAR's own frames,
said once in the echo area — including a dotted list, which EVERY alone
would signal on, and anything LIST-LENGTH itself cannot make sense of. A
built-in style switches to plain ASCII under *ASCII-FRAME*, the same
variable the frame and the margin already use for the same reason; a
list — the user's own frames — is cut and padded to one width (PAD-
FRAMES) before use."
  (cond
    ((null style) nil)
    ((and (consp style) (ignore-errors (and (list-length style) (every #'stringp style))))
     (pad-frames style))
    ((keywordp style)
     (case style
       (:bar (if *ascii-frame* *bar-frames-ascii* *bar-frames-unicode*))
       (:wave (if *ascii-frame* *wave-frames-ascii* *wave-frames-unicode*))
       (:blink (if *ascii-frame* *blink-frames-ascii* *blink-frames-unicode*))
       (:line *spinner-frames*)
       (t (bad-working-animation "does not name a style" style)
          (if *ascii-frame* *bar-frames-ascii* *bar-frames-unicode*))))
    (t (bad-working-animation "is not NIL, a style or a list of strings" style)
       (if *ascii-frame* *bar-frames-ascii* *bar-frames-unicode*))))

(defvar *working-timer* nil
  "The one timer for every conversation's working animation, or NIL while
none needs it.")

(defvar *working-timer-interval* nil
  "The milliseconds *WORKING-TIMER* is currently running at, or NIL: so
ENSURE-WORKING-TIMER can tell a plain restart from *WORKING-ANIMATION*
going from NIL to something else or back, which needs a different one.")

(defun working-interval ()
  "*WORKING-INTERVAL*, while some chat on screen animates;
*WORKING-INTERVAL-STILL* once a tick would draw the same text as the one
before it anyway, so there is nothing to redraw ten times a second for — no
chat shown (only the seconds of the global status move), NIL, or a list
whose frames are all equal, including a single-frame one. :BLINK ticks at
its own, slower, cadence instead: its two frames (*BLINK-FRAMES-UNICODE*)
are each a full half of the cycle, so every tick already changes what is
shown."
  (let ((frames (animation-frames *working-animation*)))
    (cond ((or (null (shown-animating-sessions))
               (null frames)
               (every (lambda (frame) (equal frame (elt frames 0))) frames))
           *working-interval-still*)
          ((eq :blink *working-animation*) 500)
          (t *working-interval*))))

(defun ensure-working-timer ()
  "Start the shared timer if it is not already running at the interval
*WORKING-ANIMATION* calls for now; called from SEND-NOW, when a turn
begins, and from WORKING-TEXT itself, whenever Lem draws the status line
of a conversation the animation can still move, or the global status of a
working one — which is also how it starts again after
TICK-WORKING-ANIMATION stopped it for having nothing left to show."
  (let ((wanted (working-interval)))
    (unless (and *working-timer* (eql wanted *working-timer-interval*))
      (when *working-timer* (stop-timer *working-timer*))
      (setf *working-timer-interval* wanted
            *working-timer* (start-timer (make-timer 'tick-working-animation :name "acp-working")
                                         wanted :repeat t)))))

(defun animating-now-p (session)
  "True if SESSION's own place in the status line is the animation at
all right now: working, with no question waiting and not being
cancelled, both of which show a fixed word instead (STATUS-TEXT, chat.
lisp) — ticking for one of those would move nothing anyone can see."
  (and (eq :working (session-state session))
       (not (session-questions session))
       (not (session-cancelled-p session))))

(defun shown-animating-sessions ()
  "Every session, once each, animating right now (ANIMATING-NOW-P) in
some window on screen. Hidden ones are left out entirely: nothing of
theirs would be redrawn, so nothing here should keep a timer running on
their account."
  (remove-duplicates
   (loop :for window :in (window-list)
         :for session := (buffer-session (window-buffer window))
         :when (and session (animating-now-p session))
         :collect session)))

(defun global-status-counting-p ()
  "True if the global status, in some window, shows the seconds of a
working conversation: its own chat may be in no window at all."
  (let ((session (global-status-session)))
    (and session
         (eq :working (session-state session))
         (not (session-questions session))
         (global-status-shows-p session))))

(defun tick-working-animation ()
  "Advance every shown, animating session's own frame, or stop the shared
timer once nothing on screen would change: no such chat, and no global
status counting seconds. A conversation in no window, or with a question
waiting, moves nothing anyone can see. ENSURE-WORKING-TIMER, not a bare
START-TIMER, so a change of interval mid-run takes effect, the same step
this also runs on."
  (let ((frames (animation-frames *working-animation*))
        (sessions (shown-animating-sessions)))
    (dolist (session sessions)
      (when frames
        (setf (session-animation-frame session)
              (mod (1+ (session-animation-frame session)) (length frames)))))
    (if (or sessions (global-status-counting-p))
        (ensure-working-timer)
        ;; *WORKING-TIMER* may already be NIL: this same function also runs
        ;; by hand, in tests, after it could have already stopped itself on
        ;; its own real schedule.
        (when *working-timer*
          (stop-timer *working-timer*)
          (setf *working-timer* nil *working-timer-interval* nil)))))

(defun working-seconds (session)
  "Seconds since SESSION's current turn began: the one clock for the chat's
status line, the global status and the headers of the turn."
  (- (get-universal-time) (or (session-turn-time session) (get-universal-time))))

(defun working-text (session &optional plain)
  "\"working\", with the animation (if any, and unless PLAIN) and the time
since the turn began, while SESSION works; otherwise the plain name of the
state. Ensures the shared timer is running: called only when the status
line has already decided to show this, so this is exactly the moment to
make sure it is ticking, including right after it had stopped for having
nothing left to show elsewhere."
  (if (not (eq :working (session-state session)))
      (string-downcase (session-state session))
      (let ((frames (and (not plain) (animation-frames *working-animation*)))
            (time (format-duration (working-seconds session))))
        (ensure-working-timer)
        (if frames
            ;; ELT, and its own MOD, not SESSION-ANIMATION-FRAME's raw value:
            ;; *WORKING-ANIMATION* can change to a shorter list of frames
            ;; between one step and the next, and the index must still land
            ;; inside it.
            (format nil "working ~A ~A" (elt frames (mod (session-animation-frame session) (length frames))) time)
            (format nil "working ~A" time)))))

;;; A rule or a question's frame is as wide as the chat's own window allows,
;;; minus BARS's margin, recomputed on every draw and whenever the window is
;;; resized (*WINDOW-SIZE-CHANGE-FUNCTIONS* below) — never a fixed guess that
;;; could make a line wrap.

(defparameter *default-width* 78 "Used only with no window yet: the headless tests.")
(defparameter *least-width* 20 "A rule or a frame is never drawn narrower than this.")

(defun chat-width (session)
  "The margin BARS draws (2 columns), plus one more everywhere: a line of
exactly WINDOW-WIDTH characters still wraps, on the cursor's own column.
Shown in more than one window at once, at different widths: the smallest,
so a line never wraps in any of them.
Remembers its own result (STYLE-ON-RESIZE's LAST-CHAT-WIDTH), not only
when called from there: a frame or header drawn while the chat is in no
window at all (a question that arrives in the background) must still be
corrected the first time the chat IS shown somewhere, which is not a
resize of an existing window."
  (let* ((windows (get-buffer-windows (session-buffer session)))
         (full (if windows (reduce #'min windows :key #'window-width) *default-width*))
         (margin (+ 1 (if (eq (session-look session) :bars) 2 0)))
         (width (max *least-width* (- full margin))))
    (setf (buffer-value (session-buffer session) 'last-chat-width) width)
    width))

(defun put-rule (point width)
  (put point (make-string width :initial-element (rule-char)) 'rule-attribute))

(defun put-frame-top (point width)
  (put point (format nil "~A~A~A" (corner :top-left)
                     (make-string (max 1 (- width 2)) :initial-element (rule-char))
                     (corner :top-right))
       'rule-attribute))

(defun put-frame-bottom (point width)
  (put point (format nil "~A~A~A" (corner :bottom-left)
                     (make-string (max 1 (- width 2)) :initial-element (rule-char))
                     (corner :bottom-right))
       'rule-attribute))

;;; Resizing: only the small, width-dependent pieces are redrawn — a CARDS
;;; header's own line, and a question's frame lines, each its own AREA, never
;;; the bigger area a header's turn or a question's own body already has.
;;; That bigger area is never touched by a resize, so a resize never moves a
;;; point inside it.
;;;
;;; A question's frame is kept on the QUESTION itself (FRAME-TOP, FRAME-BOTTOM
;;; slots in chat.lisp), covering one still waiting and one already answered
;;; alike: ASK puts every question drawn in SESSION-ALL-QUESTIONS, and that
;;; list is never shortened, unlike SESSION-QUESTIONS, which drops a question
;;; the moment it is answered.
;;;
;;; A CARDS header has no question to belong to, so it keeps its own flat
;;; list instead, STYLE-RESIZABLE.

(defun remember-resizable (session area)
  "AREA's own width was computed for the window as it was right now. Keep
it, so a later resize can give it back to REDRAW-RESIZABLE below."
  (push area (buffer-value (session-buffer session) 'style-resizable)))

(defun redraw-resizable (session)
  "A CARDS header: it fills the rest of its own line with its rule. One
drawn before a resize, or before the chat was shown in a narrower window
than it is now, does not shrink on its own, so it wraps — and a wrapped
line throws off which part of the buffer the window thinks it is
showing."
  (dolist (area (buffer-value (session-buffer session) 'style-resizable))
    (redraw-area area)))

(defun redraw-question-frames (session)
  "Every question this session has ever asked, open or answered alike:
its own frame lines, never its body. After the bottom frame is redrawn,
the question's own body AREA (chat.lisp) is told where that frame ends
now — or a later answer or TOOL-CALL-UPDATE, redrawing the body whole,
leaves the OLD bottom frame line behind, glued to the new one: the
body's own END point sat at the frame's old end, and a redraw of the
frame alone, elsewhere, never moved it."
  (dolist (question (session-all-questions session))
    (when (question-frame-top question) (redraw-area (question-frame-top question)))
    (when (question-frame-bottom question)
      (redraw-area (question-frame-bottom question))
      (move-point (area-end (question-area question)) (area-end (question-frame-bottom question))))))

(defun style-on-resize (window)
  "PLAIN has no width-dependent character at all: return at once — there
is nothing to fix, and redrawing anything would still move a point
inside it for no reason. Unchanged width (a height-only resize, or the
chat shown again at the same width it was already corrected for): skip
the work too. CHAT-WIDTH remembers its own result, so BEFORE is read
first, here, to compare against what CHAT-WIDTH is about to overwrite
it with."
  (let ((session (buffer-session (window-buffer window))))
    (when (and session (not (eq (session-look session) :plain)))
      (let* ((buffer (session-buffer session))
             (before (buffer-value buffer 'last-chat-width))
             (width (chat-width session)))
        (unless (eql width before)
          (redraw-resizable session)
          (redraw-question-frames session))))))

;;; A frame or header can also be drawn for the first time while the chat
;;; is in no window at all: *WINDOW-SHOW-BUFFER-FUNCTIONS* runs when a
;;; buffer is shown in a window for the first time, which is not a resize
;;; of an existing one, to correct that too.
(add-hook *window-size-change-functions* 'style-on-resize)
(add-hook *window-show-buffer-functions* 'style-on-resize)

(defun put-card-header (point session speaker time width)
  "A CARDS header and its rule, one line: \"── demo  05:55 ──────────\".
TIME is the turn's own time (SHORT-TIME's result, read once when the turn
began, never read again here): read fresh on every redraw, it would read
as the time of whatever resize last ran."
  (let* ((label (format nil "~A~@[  ~A~]" (speaker-label session speaker) time))
         (prefix (format nil "~A~A " (rule-char) (rule-char)))
         (fill (max 1 (- width (string-width prefix) (string-width label) 1))))
    (put point prefix 'rule-attribute)
    (put point label 'dim-attribute)
    (put point " " 'rule-attribute)
    (put point (make-string fill :initial-element (rule-char)) 'rule-attribute)))

(defun open-segment (session point speaker)
  "A new part of a turn begins at POINT: show who is speaking and when, in
BARS and CARDS. PLAIN is not touched: it is the look of 0.3. Not for
:QUESTION: its own frame already makes it unmistakable, right after the
tool call it belongs to, which already has this same header — showing it
twice said nothing twice. The time is the turn's own (SESSION-TURN-TIME),
read once here, not the time of day whenever this happens to run."
  (unless (or (eq (session-look session) :plain) (eq speaker :question))
    (let ((time (short-time (session-turn-time session))))
      (if (eq (session-look session) :cards)
          (let ((start (copy-point point :right-inserting)))
            (put-card-header point session speaker time (chat-width session))
            (remember-resizable
             session
             (make-area :start start :end (copy-point point :right-inserting)
                        :draw (lambda (p) (put-card-header p session speaker time (chat-width session)))
                        :speaker speaker)))
          (put point (format nil "~A~@[  ~A~]" (speaker-label session speaker) time) 'dim-attribute)))
    (put point (string #\Newline))))

;;; The context meter and the plan summary, two parts of the status line in
;;; every look (STATUS-LINE, status.lisp).

(defparameter *meter-width* 10 "Characters inside the brackets of the context meter.")

(defun usage-bar-text (percent)
  "PERCENT of the context as a small bar, never shown over full. Only the
picture: the number itself is the context's own part of the status line."
  (let* ((percent (min 100 (max 0 percent)))
         (filled (round (* percent *meter-width*) 100)))
    (format nil "[~A~A]"
            (make-string filled :initial-element #\#)
            (make-string (- *meter-width* filled) :initial-element #\.))))

;;; Tool calls in CARDS: the state at the right edge, not a "[state] " prefix.

(defparameter *card-line-width* 70 "Characters a CARDS tool line is padded to, before the state.")

(defun put-card-tool-line (point title state state-attribute)
  (let* ((tag (format nil "[~A]" state))
         (pad (max 1 (- *card-line-width* (string-width title) (string-width tag)))))
    (put point title 'title-attribute)
    (put point (make-string pad :initial-element #\Space))
    (put point tag state-attribute)))

;;; BARS: a coloured bar in the left margin, one colour per speaker. Read from
;;; the 'ACP-SPEAKER text property that PUT (in chat.lisp) leaves behind; it is
;;; metadata, like the existing 'ACP-TOOL property, not a character anyone sent.

(define-minor-mode acp-bars-mode (:name "ACP bars" :hide-from-modeline t))

(defmethod lem-core:compute-left-display-area-content ((mode acp-bars-mode) buffer point)
  (declare (ignore buffer))
  (let ((speaker (text-property-at point 'acp-speaker)))
    (when speaker
      (lem/buffer/line:make-content
       :string (format nil "~A " (bar-char))
       :attributes (list (list 0 1 (ensure-attribute (speaker-attribute speaker))))))))

(defun style-set-up-buffer (session)
  "Freeze *CHAT-LOOK* into this session's own LOOK: read once, here,
never the global again. Turn on the margin, in BARS. Not CHANGE-BUFFER-
MODE: the buffer has no window yet here, and that goes through SAVE-
EXCURSION, which needs one."
  (setf (session-look session) *chat-look*)
  (when (eq (session-look session) :bars)
    (pushnew 'acp-bars-mode (buffer-minor-modes (session-buffer session)))))

;;; The plan: always in the transcript, in every look (UPDATE-PLAN,
;;; chat.lisp). A window of our own to show it in, whether a side window or
;;; a floating one, turned out to have no safe shape: narrow, it could crash
;;; Lem outright; shown, it could cover a permission question, take over a
;;; window that was not ours, show one conversation's plan next to
;;; another's, stay on screen for good, or end Lem on a stray mouse click.
;;; Nothing here manages a window for it any more. What is here instead:
;;;   - PLAN-SUMMARY, read by STATUS-TEXT (chat.lisp): "Plan 2/3: Edit it",
;;;     next to the meter, in every look;
;;;   - C-c C-y shows the whole plan, cut to what fits around the step in
;;;     progress, in Lem's OWN popup message — the one MESSAGE itself uses.
;;;     Lem positions it, refuses it the mouse, and clears it at the very
;;;     next key or after a short timeout, all on its own; nothing here
;;;     creates, moves or deletes a window for it. ASK (chat.lisp) clears
;;;     it too, the moment a question arrives: nothing here may ever leave
;;;     it covering one, in any conversation on screen, not only its own.

(defparameter *plan-summary-width* 24 "The step in progress, cut to this many characters, in the status line.")
(defparameter *plan-popup-steps* 10 "Steps shown around the one in progress, at most; the rest are only counted.")
(defparameter *plan-popup-least-steps* 1 "Never fewer steps shown at once than this, however short the window.")
(defparameter *plan-popup-least-frame-rows* 12
  "A chat window shorter than this does not open the popup at all: Lem's
own sizing (PLAN-POPUP-STEP-COUNT) can no longer be trusted to keep the
step in progress on screen below it, so nothing is shown rather than
something broken.")
(defparameter *plan-popup-step-width* 40
  "A step's own text in the popup is cut to about this many columns: one
300 characters long must not push the step in progress out of a small
popup by taking several lines on its own.")
(defparameter *plan-popup-timeout* 8 "Seconds C-c C-y's popup stays up on its own, if no key ends it first.")

(defun plan-title (entries)
  (let ((done (count-if (lambda (entry) (equal (ref entry "status") "completed")) entries)))
    (format nil "Plan ~D/~D" done (length entries))))

(defun plan-summary (entries)
  "ENTRIES as \"Plan 2/3: Edit it\" — the step in progress, if there is one
and it has any text of its own (an empty step names nothing)."
  (when entries
    (let* ((current (find "in_progress" entries
                          :key (lambda (entry) (ref entry "status")) :test #'equal))
           (text (and current (one-line (ref current "content")))))
      (format nil "~A~@[: ~A~]" (plan-title entries)
              (and text (plusp (length text)) (cut-to text *plan-summary-width*))))))

(defun style-plan-summary (session)
  (plan-summary (session-plan-entries session)))

(define-attribute plan-current-attribute (t :bold t))

(defun plan-mark (status)
  (cond ((equal status "completed") "x")
        ((equal status "in_progress") "~")
        (t " ")))

(defun plan-popup-step-count (window)
  "How many steps to show at once in WINDOW — the chat's own; the
popup's does not exist yet — fewer in a short one, never more than
*PLAN-POPUP-STEPS* and never fewer than *PLAN-POPUP-LEAST-STEPS*. Also
bounded by about a third of the whole display, not of WINDOW: that is
what Lem itself gives a popup near the cursor, so a tall window split
beside others does not get a bigger popup than a lone, full-height one
would. NIL in a window shorter than *PLAN-POPUP-LEAST-FRAME-ROWS*: below
that, not even this bound keeps the step in progress reliably on
screen, so SHOW-PLAN-POPUP does not open anything at all."
  (when (>= (window-height window) *plan-popup-least-frame-rows*)
    (max *plan-popup-least-steps*
         (min *plan-popup-steps*
              (- (window-height window) 4)
              (1+ (* 2 (- (floor (- (display-height) 2) 3) 3)))))))

(defun plan-window-range (entries how-many)
  "The slice of ENTRIES to draw around the step in progress, HOW-MANY of
them at most (PLAN-POPUP-STEP-COUNT), so a plan of any length still fits
a small popup without scrolling anything to find the part that matters.
Two values, start and end, half open; with no step in progress, the
first HOW-MANY."
  (let* ((n (length entries))
         (current (or (position-if (lambda (entry) (equal (ref entry "status") "in_progress")) entries) 0))
         (before (min current (floor how-many 2)))
         (start (max 0 (- current before))))
    (values start (min n (+ start how-many)))))

(defun draw-plan-popup (entries point how-many)
  "Like DRAW-PLAN (chat.lisp), cut to PLAN-WINDOW-RANGE: the step in
progress bold, not only a different mark, and \"… N more\" where steps
are left out, before or after. Each step's own text is cut to
*PLAN-POPUP-STEP-WIDTH*, so one long step cannot push the step in
progress out of a short window on its own."
  (insert-string point (plan-title entries) :attribute 'title-attribute)
  (multiple-value-bind (start end) (plan-window-range entries how-many)
    (when (plusp start)
      (insert-string point (format nil "~%  … ~D more" start) :attribute 'dim-attribute))
    (loop :for i :from start :below end
          :for entry := (nth i entries)
          :for status := (ref entry "status")
          :do (insert-string point (format nil "~%  [~A] ~A" (plan-mark status)
                                           (cut-to (one-line (ref entry "content")) *plan-popup-step-width*))
                             :attribute (if (equal status "in_progress") 'plan-current-attribute 'dim-attribute)))
    (when (< end (length entries))
      (insert-string point (format nil "~%  … ~D more" (- (length entries) end)) :attribute 'dim-attribute))))

(defun plan-popup-buffer (session)
  (or (buffer-value (session-buffer session) 'plan-popup-buffer)
      (let ((buffer (make-buffer (unique-buffer-name (format nil " *acp plan: ~A*" (session-name session)))
                                 :enable-undo-p nil :temporary t)))
        ;; As Lem's own popup-message buffer does (SRC/EXT/POPUP-MESSAGE.
        ;; LISP): without this, a line wraps instead of running past the
        ;; window, which the popup then sizes itself around, so every step
        ;; took two lines and pushed the one in progress out of view.
        (setf (variable-value 'line-wrap :buffer buffer) nil)
        (setf (buffer-value (session-buffer session) 'plan-popup-buffer) buffer))))

(defun any-visible-question-p ()
  "True if some window on screen shows a conversation with a question
waiting — not only this session's own: the plan popup must never cover
ANY question, in any conversation, not only the one that opened it."
  (some (lambda (window)
          (let ((session (buffer-session (window-buffer window))))
            (and session (session-questions session))))
        (window-list)))

(defun show-plan-popup (session)
  "The plan, in Lem's own popup message. Never while any window shows a
question that waits — SHOW-MESSAGE would put it right next to the
cursor, which could be inside that question, in this conversation or
another one on screen beside it — never with nothing to show, and never
in a window too short for the step in progress to stay visible
(PLAN-POPUP-STEP-COUNT, NIL below *PLAN-POPUP-LEAST-FRAME-ROWS*)."
  (let ((entries (session-plan-entries session))
        (how-many (plan-popup-step-count (current-window))))
    (when (and entries how-many (not (any-visible-question-p)))
      (let ((buffer (plan-popup-buffer session)))
        (erase-buffer buffer)
        (draw-plan-popup entries (buffer-point buffer) how-many)
        (buffer-start (buffer-point buffer))
        (show-message buffer :timeout *plan-popup-timeout*)))))

(defun style-update-plan (session entries)
  (setf (session-plan-entries session) entries))

(defun style-session-closed (session)
  "The conversation ended: its plan is no longer the current one
(SEND-NOW, chat.lisp, covers the same thing between turns)."
  (setf (session-plan-entries session) nil))

(define-command acp-toggle-plan () ()
  "Show the agent's plan for a few seconds, in a small popup over the chat."
  (show-plan-popup (current-session)))
