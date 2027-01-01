;;;; Several conversations at once: a new one beside the others, a screen that
;;;; lists every one of them, and a mark that says when one of them waits for you.

(in-package :lem-acp)

;;; A conversation beside the ones that are already open

(define-command acp-new () ()
  "Start a new conversation about the current project, even if one is open.
M-x acp switches to one that is already open instead; a prefix argument on
M-x acp starts a new one too."
  (start-conversation #'start-new (acp-directory)))

;;; Every conversation

(defun every-session ()
  "Every conversation whose buffer still exists, open or ended, oldest first.
BUFFER-LIST is not that order: visiting a buffer moves it to the front
(UNBURY-BUFFER), so this sorts by SESSION-SERIAL instead."
  (sort (loop :for buffer :in (buffer-list)
              :for session := (buffer-session buffer)
              :when session
              :collect session)
        #'< :key #'session-serial))

(defun waiting-sessions ()
  (remove-if-not #'session-questions (every-session)))

;;; A mark in the modeline of every window

(defun waiting-status-text (window)
  "The plain text WAITING-STATUS would show with nothing to suppress it:
how many conversations wait, with no regard for GLOBAL-STATUS. Also what
GLOBAL-STATUS-BUDGET (below) reserves room for, since that must not call
WAITING-STATUS itself without becoming circular (GLOBAL-STATUS-BUDGET is
part of computing GLOBAL-STATUS, which WAITING-STATUS reads)."
  (declare (ignore window))
  (let ((n (length (waiting-sessions))))
    (if (zerop n) "" (format nil " ~D agent~:P ~:[wait~;waits~] " n (= n 1)))))

(defun global-status-session-has-a-question-p (window)
  "Whether the conversation GLOBAL-STATUS would show in WINDOW, if any,
asks a question of its own — without computing GLOBAL-STATUS itself
(which needs GLOBAL-STATUS-BUDGET, which needs this, to size the room it
leaves for WAITING-STATUS): an earlier, cheaper guess of the same thing,
read by GLOBAL-STATUS-BUDGET so that the room WAITING-STATUS would have
taken is not reserved for a mark expected to be covered instead. WAITING
-STATUS's own final decision (below) is not this guess: it reads what
GLOBAL-STATUS actually rendered, once known, since a width too narrow
for even GLOBAL-STATUS's own name still drops it to \"\", unlike this."
  (and window *global-status* (not (buffer-session (window-buffer window)))
       (let ((shown (global-status-session))) (and shown (session-questions shown)))))

(defun waiting-status (window)
  "How many conversations wait for an answer, in every window — except a
window where GLOBAL-STATUS (below) already says so for the very
conversation it is showing: saying it twice in the same modeline is not
saying it any more plainly. GLOBAL-STATUS's own second value, not merely
whether some session has a question, is what is asked here: a width too
narrow for even its own name and state drops GLOBAL-STATUS to \"\"
(never a claim at all), and this mark must still show when it does, or
the question would go unmarked in that window altogether. WINDOW can be
NIL (a test with no particular window in mind): then this is never
suppressed."
  (let ((text (waiting-status-text window)))
    (cond ((string= "" text) "")
          ((and window (nth-value 1 (global-status window))) "")
          (t (values text 'question-attribute)))))

(modeline-add-status-list 'waiting-status)

;;; A short status of another conversation, in every window

(defvar *global-status* t
  "Whether every window's own modeline shows a short status of one open
conversation, picked as GLOBAL-STATUS-SESSION documents: the one that most
needs attention, or else the one most recently visited. NIL turns it off.

  (setf lem-acp:*global-status* nil)")

(defun other-open-sessions (shown)
  "Every open conversation except SHOWN, oldest first."
  (remove shown (remove-if-not #'session-open-p (every-session))))

(defun global-status-session ()
  "Which conversation GLOBAL-STATUS shows: the one with the oldest pending
question, if any waits; else the one that has been working the longest;
else the one most recently visited (BUFFER-LIST's own order) — a
conversation that needs attention always wins over one that is merely
recent. NIL when none is open."
  (or (first (waiting-sessions))
      (let ((working (remove-if-not (lambda (session) (eq :working (session-state session)))
                                    (every-session))))
        (and working
             (first (sort (copy-list working) #'<
                          :key (lambda (session)
                                 (or (session-turn-time session) 0))))))
      (loop :for buffer :in (buffer-list)
            :for session := (buffer-session buffer)
            :when (and session (session-open-p session))
            :return session)))

(defun global-status-shows-p (session)
  "Whether some window, right now, would actually draw SESSION through
GLOBAL-STATUS — not merely whether GLOBAL-STATUS-SESSION happens to pick
it: every open window may itself be some chat buffer, each already
showing its own line, where GLOBAL-STATUS (above) never draws anything
at all. The shared timer (style.lisp) keeps running while this holds, with
no window open on the chat itself."
  (and *global-status* (eq session (global-status-session))
       (some (lambda (window) (not (buffer-session (window-buffer window)))) (window-list))))

(defun working-duration-text (session)
  "\"working 0:12\", only while SESSION's state is still :WORKING. Starts the
shared timer, so the seconds still move with no window open on the chat."
  (when (eq :working (session-state session))
    (ensure-working-timer)
    (format nil "working ~A" (format-duration (working-seconds session)))))

(defun global-status-own-state (session)
  "SESSION's own state, for GLOBAL-STATUS: how many questions of its own it
asks, or how long it has been working, or nothing when it is simply ready."
  (cond ((session-questions session) (format nil "asks ~D" (length (session-questions session))))
        (t (working-duration-text session))))

(defun global-status-trailer (shown)
  "The count GLOBAL-STATUS ends with: how many other open conversations
there are, besides SHOWN — always \"+N\", never a claim about whether any
of them ask something (that would mean two different things under the
same words, depending only on who else happens to be open)."
  (let ((others (other-open-sessions shown)))
    (and others (format nil "+~D" (length others)))))

(defparameter *global-status-width* 40
  "The most columns GLOBAL-STATUS ever takes, whatever room a window's own
modeline leaves free: a status of a conversation the user is not even
looking at should never crowd out the current buffer's own modeline.")

(defun minor-modes-width (window)
  "How many columns WINDOW's own minor modes take in Lem's own modeline
(LEM-CORE::MODELINE-MINOR-MODES already builds exactly that text, with
its own trailing spaces) — not counted by *MODELINE-OTHER-COLUMNS*' own
fixed guess, which predates ACP-REVIEW and any other minor mode a buffer
might carry."
  (string-width (lem-core::modeline-minor-modes window)))

(defun global-status-budget (window)
  "How many columns GLOBAL-STATUS may use in WINDOW. Leaves room for
WAITING-STATUS's own mark, unless the very conversation GLOBAL-STATUS is
about to show already asks a question of its own — WAITING-STATUS would
then be covered by GLOBAL-STATUS's own \"asks N\", so that room is not
reserved twice over for the one thing that says it."
  (let ((buffer (window-buffer window)))
    (min *global-status-width*
        (max 0 (- (window-width window)
                  (string-width (buffer-name buffer))
                  (string-width (mode-name (buffer-major-mode buffer)))
                  (minor-modes-width window)
                  (if (global-status-session-has-a-question-p window)
                      0
                      (string-width (waiting-status-text window)))
                  *modeline-other-columns*)))))

(defun global-status-text (shown width)
  "SHOWN's own short status for another window's modeline: its name and its
own state together, as one phrase (\"claude working 0:42\", \"claude asks
1\"), then its context and its tokens, then how many other conversations
are open — nearly SESSION's own compact line, built from the very same
fragment functions, but for a conversation that is not the current
buffer's. WIDTH is never exceeded: the tokens leave first, then the
context, then the count of other conversations, and if even the name and
its own state alone do not fit, \"\" — never a line cut into something
that reads as part of whatever Lem draws right after it."
  (let* ((name-and-state (format nil "~A~@[ ~A~]" (session-name shown) (global-status-own-state shown)))
         (context (context-fragment shown))
         (tokens (turn-tokens-fragment shown))
         (trailer (global-status-trailer shown)))
    (flet ((joined (parts trailer) (format nil "~{~A~^ · ~}~@[ · ~A~]" (remove nil parts) trailer))
           (fits-p (text) (<= (string-width text) width)))
      (dolist (candidate (list (joined (list name-and-state context tokens) trailer)
                               (joined (list name-and-state context) trailer)
                               (joined (list name-and-state) trailer)
                               (joined (list name-and-state) nil))
                         "")
        (when (fits-p candidate) (return candidate))))))

(defun global-status (window)
  "Another open conversation's own short status, for every window's
modeline but the chat buffers themselves (each already shows its own).
See GLOBAL-STATUS-SESSION for which one; \"\" when there is none, when
*GLOBAL-STATUS* is NIL, or when none of it fits WINDOW's own width."
  (if (or (not *global-status*) (buffer-session (window-buffer window)))
      ""
      (let ((session (global-status-session)))
        (if (null session)
            ""
            (let ((text (global-status-text session (global-status-budget window))))
              (if (string= "" text)
                  ""
                  (values (format nil " ~A " text)
                          (and (session-questions session) 'question-attribute))))))))

(modeline-add-status-list 'global-status)

(define-command acp-next-waiting () ()
  "Go to the next conversation that waits for your answer."
  (let ((waiting (or (waiting-sessions) (editor-error "No conversation waits for an answer"))))
    (switch-to-window
     (pop-to-buffer
      (session-buffer (or (first (rest (member (buffer-session) waiting)))
                          (first waiting)))))))

;;; One screen with every conversation

(defparameter *list-redraw-interval* 500
  "Milliseconds between redraws of M-x acp-list, while it is shown.")

(defparameter *list-buffer-name* "*acp sessions*")

(defvar *list-timer* nil
  "Redraws the list, while its buffer has a window. One for the whole editor:
there is only ever one list buffer. Looks the buffer up by name, so it does
not keep a dead buffer alive by closing over it.")

(define-major-mode acp-list-mode ()
    (:name "ACP List"
     :keymap *acp-list-mode-keymap*)
  (add-hook (variable-value 'kill-buffer-hook :buffer (current-buffer)) 'stop-list-timer))

(define-key *acp-list-mode-keymap* "Return" 'acp-list-go)
(define-key *acp-list-mode-keymap* "a" 'acp-list-answer)
(define-key *acp-list-mode-keymap* "c" 'acp-list-cancel)
(define-key *acp-list-mode-keymap* "k" 'acp-list-end)
(define-key *acp-list-mode-keymap* "n" 'acp-list-new)
(define-key *acp-list-mode-keymap* "g" 'acp-list-refresh)

(defun pad (text width)
  "TEXT, cut or padded with spaces to exactly WIDTH columns."
  (let ((text (one-line text)))
    (if (<= width (length text))
        (subseq text 0 width)
        (format nil "~VA" width text))))

(defun clip (text)
  "TEXT, cut to the width of the display, so a row never wraps onto another."
  (let ((width (display-width)))
    (if (< width (length text)) (subseq text 0 width) text)))

(defun session-age (session)
  "How long ago SESSION was opened, as a short text."
  (let ((seconds (max 0 (- (get-universal-time) (session-opened session)))))
    (cond ((< seconds 60) (format nil "~Ds" seconds))
          ((< seconds 3600) (format nil "~Dm" (round seconds 60)))
          (t (format nil "~Dh" (round seconds 3600))))))

(defun row-state (session)
  "SESSION's state, in the words M-x acp-list shows."
  (cond ((session-questions session) "needs an answer")
        ((session-cancelled-p session) "stopping")
        ((eq :closed (session-state session)) "ended")
        (t (string-downcase (session-state session)))))

(defun session-busy-p (session)
  "True when ending SESSION without asking first could lose something."
  (or (session-questions session)
      (member (session-state session) '(:starting :working))))

(defun session-project-label (session)
  "The last part of SESSION's project folder, short enough for one line."
  (let ((directory (string-right-trim "/" (session-directory session))))
    (let ((name (first (last (uiop:split-string directory :separator "/")))))
      (if (or (null name) (string= "" name)) directory name))))

(defun last-line-of (session)
  "The last line SESSION wrote before its prompt, or \"\" when there is none."
  (with-point ((point (session-input-point session)))
    (loop :while (and (line-offset point -1)
                      (string= "" (string-trim '(#\Space #\Tab) (line-string point)))))
    (one-line (line-string point))))

(defun row-last-line (session)
  "What the row shows after the state: the question, when SESSION is waiting
for one, since that is what needs reading; its last line otherwise."
  (let ((question (first (session-questions session))))
    (if question
        (question-text question)
        (last-line-of session))))

(defun header-text ()
  (format nil "~A  ~A  ~A  ~A  ~A  ~A"
          (pad "#" 4) (pad "Agent" 10) (pad "Project" 14) (pad "State" 18)
          (pad "Age" 5) "Last line"))

(defun row-text (session)
  "One line that describes SESSION, as M-x acp-list shows it."
  (format nil "~A  ~A  ~A  ~A  ~A  ~A"
          ;; Never cut: after a hundred conversations the number is what tells rows apart.
          (format nil "~4A" (format nil "#~D" (session-serial session)))
          (pad (session-name session) 10)
          (pad (session-project-label session) 14)
          (pad (row-state session) 18)
          (pad (session-age session) 5)
          (row-last-line session)))

(defun session-at-point ()
  (or (point-session (current-point))
      (editor-error "There is no conversation on this line")))

(defun point-session (point)
  "The session that POINT's line shows in the list buffer, or NIL."
  (text-property-at (line-start (copy-point point :temporary)) :acp-session))

(defun list-points (buffer)
  "BUFFER's own point, and the point of every window that shows it, without
repeating one: for the current window, both are the same point."
  (remove-duplicates (cons (buffer-point buffer) (mapcar #'window-point (get-buffer-windows buffer)))
                     :test #'eq))

(defun draw-row (point session text)
  "Insert TEXT, SESSION's row, at POINT, and move POINT after it."
  (with-point ((start point :right-inserting))
    (if (session-questions session)
        (insert-string point text :attribute 'question-attribute)
        (insert-string point text))
    (put-text-property start point :acp-session session)))

(defun redraw-list (buffer)
  "Write the state of every conversation into BUFFER, where M-x acp-list shows
it. Keeps the point of BUFFER, and of every window that shows it, on the same
conversation, whatever the current buffer is: a window on the list can be on
screen while another one is selected, or while a question is open elsewhere.
Does nothing when nothing changed, so a tick with nothing new costs no redraw."
  (let* ((sessions (every-session))
         (rows (mapcar (lambda (session) (cons session (clip (row-text session)))) sessions)))
    (unless (and (buffer-value buffer 'list-drawn-p) (equal rows (buffer-value buffer 'list-rows)))
      (let ((marks (mapcar (lambda (point)
                             (list point (point-session point) (line-number-at-point point)))
                           (list-points buffer)))
            (*inhibit-read-only* t))
        (erase-buffer buffer)
        (let ((point (buffer-point buffer)))
          (insert-string point (clip (header-text)) :attribute 'title-attribute)
          (if (null rows)
              (insert-string point (format nil "~%No conversation is open. Press n to start one."))
              (loop :for (session . text) :in rows
                    :do (insert-string point (string #\Newline))
                        (draw-row point session text))))
        (setf (buffer-value buffer 'list-drawn-p) t
              (buffer-value buffer 'list-rows) rows)
        (buffer-unmark buffer)
        (setf (buffer-read-only-p buffer) t)
        (loop :for (point session line) :in marks
              :for target := (position session rows :key #'car)
              :do (move-to-line point (if target (+ target 2) (min line (buffer-nlines buffer)))))))))

(defun redraw-list-if-shown ()
  "Called by the timer: redraws the list while it has a window, and stops
the timer as soon as it does not (closing its buffer does that too, through
ACP-LIST-MODE's kill-buffer-hook)."
  (let ((buffer (get-buffer *list-buffer-name*)))
    (if (and buffer (get-buffer-windows buffer))
        (redraw-list buffer)
        (stop-list-timer buffer))))

(defun stop-list-timer (buffer)
  (declare (ignore buffer))
  (when *list-timer*
    (stop-timer *list-timer*)
    (setf *list-timer* nil)))

(defun refresh-list ()
  "Redraw M-x acp-list now, if it is open."
  (let ((buffer (get-buffer *list-buffer-name*)))
    (when buffer
      (redraw-list buffer))))

(defun list-buffer ()
  (or (get-buffer *list-buffer-name*)
      (make-buffer *list-buffer-name* :enable-undo-p nil :directory (project-directory))))

(define-command acp-list () ()
  "Show every conversation on one screen: its number, agent, project, state,
how long it has been open, and its last line (or its question, when it waits
for one). Return goes there, a answers its oldest question, c stops it, k
ends it, n starts one about this screen's project, g refreshes.
It updates itself while it is shown. If you come back to it another way
(such as C-x b) instead of M-x acp-list, press g to catch up."
  (let ((directory (project-directory))
        (buffer (list-buffer)))
    (setf (buffer-directory buffer) directory)
    (redraw-list buffer)
    (switch-to-window (pop-to-buffer buffer))
    (acp-list-mode)
    (buffer-start (current-point))
    (unless *list-timer*
      (setf *list-timer*
            (start-timer (make-timer 'redraw-list-if-shown :name "acp-list")
                         *list-redraw-interval* :repeat t)))))

(define-command acp-list-go () ()
  "Go to the conversation on this line."
  (switch-to-window (pop-to-buffer (session-buffer (session-at-point)))))

(defun show-question (session question)
  "Switch to SESSION's buffer with the start of QUESTION on the screen."
  (switch-to-window (pop-to-buffer (session-buffer session)))
  (move-point (current-point) (area-start (question-area question)))
  (window-see (current-window)))

(define-command acp-list-answer () ()
  "Go to the conversation on this line, with its oldest question on the
screen, and answer it there (as C-c C-a does)."
  (let* ((session (session-at-point))
         (question (or (first (session-questions session))
                       (editor-error "~A has no question to answer" (session-name session)))))
    (show-question session question)
    (acp-answer)))

(define-command acp-list-cancel () ()
  "Stop the conversation on this line. It stays open."
  (cancel-turn (session-at-point))
  (refresh-list))

(define-command acp-list-end () ()
  "End the conversation on this line. Asks first if it is working or waits
for an answer."
  (let ((session (session-at-point)))
    (if (and (session-busy-p session)
            (not (prompt-for-y-or-n-p (format nil "End ~A? It ~A"
                                              (session-name session) (row-state session)))))
        (message "Not ended")
        (progn
          (end-session session "You ended the conversation.")
          (refresh-list)))))

(define-command acp-list-new () ()
  "Start a new conversation about this screen's project."
  (start-conversation #'start-new (acp-directory)))

(define-command acp-list-refresh () ()
  "Redraw the list now."
  (redraw-list (or (get-buffer *list-buffer-name*) (editor-error "The list is not open"))))
