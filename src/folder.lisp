;;;; Choosing and changing the folder of a conversation.
;;;;
;;;; M-x acp silently uses the project of the current buffer, unless that would be
;;;; the home folder or above it ("too wide"): then it asks, offering the projects
;;;; used recently, and still refuses to start there without one plain, separate
;;;; question answered yes -- the only place that question is asked, so every way
;;;; in goes through it. M-x acp-cd asks again, for a conversation that is already
;;;; open, and moves it there: a new session of the same agent, in the same
;;;; buffer, since the protocol fixes a session's folder when it is made.

(in-package :lem-acp)

;;; Choosing a folder

(defun canonical-folder (path)
  "PATH as the one form a folder is stored and compared in everywhere in
lem-acp, the same shape PROJECT-DIRECTORY already gives one: the real,
absolute path (symbolic links followed, no '..', no control characters --
the same care files.lisp takes with a path an agent asks for), with its
own last slash. Never reads PATH as a CL pathname (where '[', '*' or '?'
are wild, not plain characters), so a project named with one of those
still works. NIL when PATH cannot be resolved this way, or is not really
an existing directory (a plain file, or nothing at all)."
  (let ((real (real-path path)))
    (and real (real-directory-p real)
         (if (string= real "/") "/" (concatenate 'string real "/")))))

(defun expand-tilde (path)
  "PATH with a leading '~' or '~/' replaced by the user's own home folder,
as a shell would: the only expansion lem-acp does for a typed folder --
Lem's own path completion does not do it either, and CANONICAL-FOLDER
does not read '~' as anything special on its own."
  (let ((home (string-right-trim "/" (uiop:native-namestring (user-homedir-pathname)))))
    (cond ((string= path "~") home)
          ((and (<= 2 (length path)) (char= #\~ (char path 0)) (char= #\/ (char path 1)))
           (concatenate 'string home (subseq path 1)))
          (t path))))

(defun recent-folders (&optional exclude)
  "Folders used recently, most recent first, without repeats, each
CANONICAL-FOLDER already (so the same project, named two different ways,
is offered once): the folders lem-acp remembers an agent for (one per
conversation, so the freshest), then Lem's own saved projects. Never the
home folder, or above it: nobody wants it suggested. Never EXCLUDE, when
given -- the conversation's own folder, so M-x acp-cd does not suggest
the one it is leaving."
  (remove-if (lambda (folder) (or (too-wide-p folder) (equal folder exclude)))
             (remove-duplicates
              (remove-if-not #'identity
                             (mapcar (lambda (path) (ignore-errors (canonical-folder path)))
                                     (append (mapcar #'car (remembered-agents))
                                             (reverse (ignore-errors
                                                       (lem-core/commands/project:saved-projects))))))
              :test #'equal :from-end t)))

(defun strip-backslashes (candidate)
  "CANDIDATE, a string or one of Lem's own completion-item objects, with
every '\\' removed from the text a user would actually see: Lem's own path
completion escapes a literal '[' for display with one, and left in, it
would become part of the folder's own name and break CANONICAL-FOLDER. A
completion-item keeps its own START and END (where it replaces text in the
prompt): only its label changes."
  (if (stringp candidate)
      (remove #\\ candidate)
      (lem/completion-mode:make-completion-item
       :label (remove #\\ (lem/completion-mode:completion-item-label candidate))
       :start (lem/completion-mode::completion-item-start candidate)
       :end (lem/completion-mode::completion-item-end candidate))))

(defun folder-completion-strings (input directory exclude suggestion)
  "What the folder prompt offers for INPUT: when INPUT is empty, or still
the untouched SUGGESTION, every recent folder, most recent first -- Lem's
own path completion is not called at all then, since it needs the text
really typed, not a stand-in: calling it with one (such as \"./\") writes
that stand-in into the prompt instead of what the user meant to keep.
Once INPUT differs, the recent folders that still match (plain text,
never a pattern; prefix matches first) and Lem's own path completion for
whatever INPUT reads as a real path -- each candidate it returns (a plain
string, or one of its own completion-item objects, never assumed to be
either) with STRIP-BACKSLASHES -- and any error from a path it cannot
read as one (an open '[', say) ignored."
  (if (or (string= "" input) (equal input suggestion))
      (recent-folders exclude)
      (let ((matches (stable-sort (remove-if-not (lambda (folder) (search input folder :test #'char-equal))
                                                 (copy-list (recent-folders exclude)))
                                  #'<
                                  :key (lambda (folder)
                                         (if (eql 0 (search input folder :test #'char-equal)) 0 1)))))
        (append matches
                (when lem-core:*prompt-file-completion-function*
                  (mapcar #'strip-backslashes
                          (ignore-errors
                           (funcall lem-core:*prompt-file-completion-function*
                                    input directory :directory-only t))))))))

(defun prompt-for-conversation-folder (prompt &key (directory (buffer-directory)) exclude)
  "Ask for a folder: Lem's own prompt and path completion, with the
projects used recently offered first (plain text, never the home folder,
never EXCLUDE; a bare Tab lists them all), pre-filled with the most
recent one so a bare Return takes it -- or with nothing, when there is
none and DIRECTORY is too wide or is EXCLUDE: suggesting either would be
suggesting the folder to leave. An answer cleared to nothing chooses
nothing, refused plainly, not silently turned into DIRECTORY. Anything
else, '~' expanded first, is resolved with the same care as a path an
agent asks for (CANONICAL-FOLDER) and refused if it cannot be used as a
real, existing folder: lem-acp never makes one."
  (let* ((recent (recent-folders exclude))
         (suggestion (or (first recent)
                        (unless (or (too-wide-p directory) (equal directory exclude))
                          (uiop:native-namestring directory))
                        ""))
         (typed (prompt-for-string (format nil "~A(Tab: more) " prompt)
                                   :initial-value suggestion
                                   :completion-function
                                   (lambda (input) (folder-completion-strings input directory exclude suggestion))
                                   :history-symbol 'prompt-for-directory)))
    (when (string= "" typed)
      (editor-error "Nothing was chosen"))
    (or (canonical-folder (expand-tilde typed))
        (editor-error "Not a real, existing folder: ~A" typed))))

(defun confirm-wide-folder-p (directory)
  "True when DIRECTORY is fine to start or move a conversation in: it is
not too wide, or the user just said yes to the one question that allows
it anyway. The only place that question is asked; every way in (M-x acp,
acp-in, acp-new, acp-list-new, acp-resume, acp-cd) goes through it."
  (or (not (too-wide-p directory))
      (prompt-for-y-or-n-p
       "This is your home folder or above it. Use it? Every file will ask first")))

(defun acp-directory (&optional ask)
  "The folder for a new conversation: the project of the current buffer,
or asked for, when ASK, or when that project would be too wide to use
without asking. Never actually used while too wide without the user
confirming it even then (CONFIRM-WIDE-FOLDER-P): there is no second path
in."
  (let ((directory (project-directory)))
    (when (or ask (too-wide-p directory))
      (setf directory (prompt-for-conversation-folder "Folder for this conversation: " :directory directory)))
    (unless (confirm-wide-folder-p directory)
      (editor-error "Not started."))
    directory))

(defun folder-legend (directory)
  "What OPEN-SESSION and ACP-CD say about DIRECTORY under its first line:
nothing when it is a real project, *TOO-WIDE-LEGEND* when it is too wide."
  (when (too-wide-p directory)
    *too-wide-legend*))

(defun start-or-switch-in (directory new start)
  "Switch to the conversation already open in DIRECTORY, unless NEW, or
there is none: then start one with START."
  (let ((existing (and (not new)
                       (find directory (open-sessions) :key #'session-directory :test #'equal))))
    (if existing
        (switch-to-window (pop-to-buffer (session-buffer existing)))
        (start-conversation start directory))))

(define-command acp (new) (:universal-nil)
  "Start a conversation with a coding agent about the current project.
Switches to one that is already open for this project, unless NEW: with a
prefix argument, or with M-x acp-new, it always starts one.
Asks for the folder first when the current buffer has none to offer
silently: a scratch buffer, or one in the home folder. M-x acp-in always
asks; M-x acp-cd moves a conversation that is already open."
  (start-or-switch-in (acp-directory) new #'start-new))

(define-command acp-in (new) (:universal-nil)
  "Like M-x acp, but always asks first for the conversation's folder."
  (start-or-switch-in (acp-directory t) new #'start-new))

(define-command acp-resume () ()
  "Continue an old conversation about the current project."
  (start-conversation #'start-old (acp-directory)))

;;; Moving a conversation that is already open: M-x acp-cd

(defun check-can-change-directory (session)
  (when (session-questions session)
    (editor-error "A question waits for an answer: answer it first, with C-c C-a"))
  (when (plusp (session-settings-pending session))
    (editor-error "A setting is still being changed: wait for it to finish"))
  (case (session-state session)
    (:closed (editor-error "The conversation has ended"))
    (:starting (editor-error "The conversation is still starting"))
    (:working (editor-error "~A is working: C-c C-c stops it, or wait for it to finish"
                            (session-name session)))))

(defun after-carry-over (session failed)
  "Send what is waiting once CARRY-OVER-SETTINGS is done, unless FAILED
names what the new session refused: then nothing is sent, with a line
saying which -- and, only when there really was a message waiting, that
it was not sent -- and what was waiting stays in the input
(RETURN-WAITING), for the user to decide."
  (if failed
      (let ((what (format nil "~{~A~^, ~}" failed)))
        (setf (char what 0) (char-upcase (char what 0)))
        (add-note session
                  (format nil "~A could not be set again here.~:[~; Your message was not sent.~]"
                          what (session-waiting session))
                  'error-attribute)
        (return-waiting session))
      (send-waiting session)))

(defun carry-over-settings (session mode values done)
  "Set MODE (an id the user had chosen, and still in force when the move
began) and VALUES (an alist of option id . value, the same) again, each
only when the new SESSION still offers that exact value -- never one it
does not offer. A setting that cannot be carried keeps the new session's
own default, with one line saying which, and does not count as a
failure. Calls DONE with a list of what the new session actually
refused, once every attempt that was really tried has answered: the
empty list when nothing failed, or there was nothing to try.
SESSION-SETTINGS-PENDING and SESSION-CARRYING-P both count for the whole
span of this call, from here until DONE is actually called: SESSION is
already :READY by the time this runs (ON-READY sets that before any of
this starts), so without them a message typed right then could go out
before a mode or a setting carried over here has actually been confirmed,
in whatever the agent's own default turns out to be instead of what the
user chose -- and a second M-x acp-cd, for the same reason, must wait for
this to finish too. SESSION-CARRYING-P, not SESSION-SETTINGS-PENDING, is
what SEND-PROMPT itself checks: an ordinary M-x acp-set-mode or
M-x acp-set-option also raises SESSION-SETTINGS-PENDING, for M-x acp-cd's
own sake, but never empties SESSION-WAITING again on its own -- only this
function does, through AFTER-CARRY-OVER -- so SEND-PROMPT must not queue
a message on the strength of that counter alone."
  (incf (session-settings-pending session))
  (setf (session-carrying-p session) t)
  (let ((pending 0) (failed '()))
    (flet ((maybe-done ()
             (when (zerop pending)
               (decf (session-settings-pending session))
               (setf (session-carrying-p session) nil)
               (funcall done failed))))
      (cond
        ((and mode (find mode (session-modes session) :key (lambda (m) (ref m "id")) :test #'equal))
         (incf pending)
         (set-mode (session-agent session) (session-id session) mode
                   (lambda (result)
                     (declare (ignore result))
                     (setf (session-mode session) mode (session-chosen-mode session) mode)
                     (note-mode session)
                     (decf pending) (maybe-done))
                   (lambda (code message data)
                     (declare (ignore code data))
                     (push (format nil "the mode (~A)" message) failed)
                     (decf pending) (maybe-done))))
        (mode
         (add-note session "Kept its own mode: this one does not offer the mode you had chosen.")))
      (dolist (entry values)
        (destructuring-bind (id . value) entry
          (let* ((option (find id (adjoin-model-option session (session-options session))
                               :key (lambda (o) (ref o "id")) :test #'equal))
                 (offered (and option (find value (option-values option)
                                           :key (lambda (entry) (ref entry "value")) :test #'equal))))
            (cond
              (offered
               (incf pending)
               (send-setting session id value
                           (lambda (result)
                             (when (ref-list result "configOptions")
                               (setf (session-options session) (ref-list result "configOptions")))
                             (note-change-result session result)
                             (setf (session-chosen-options session)
                                   (cons (cons id value)
                                         (remove id (session-chosen-options session) :key #'car :test #'equal)))
                             (decf pending) (maybe-done))
                           (lambda (code message data)
                             (declare (ignore code data))
                             (push (format nil "~A (~A)" (one-line (ref option "name")) message) failed)
                             (decf pending) (maybe-done))))
              (t
               (add-note session (format nil "Kept its own ~A: this one does not offer what you had chosen."
                                         (if option (one-line (ref option "name")) id))))))))
      (maybe-done))))

(defun wait-for-agent-to-end (agent then)
  "Call THEN, with no arguments, once AGENT's own process has really
ended. STOP-AGENT has no way to say when it is done, and M-x acp-cd must
know: otherwise the new process's own attempt to continue the old
session can race the old one still holding it (reproduced with an agent
that keeps its session open for a moment after its input closes).
Polls with a short timer, bounded in practice by STOP-AGENT's own
escalation (at most a few seconds)."
  (if (agent-alive-p agent)
      (start-timer (make-timer (lambda () (wait-for-agent-to-end agent then)) :name "lem-acp acp-cd wait")
                  150)
      (funcall then)))

(defun start-after-cd (session old-agent old-id old-mode old-values)
  "Like START-NEW, but first offers OLD-ID to SESSION's agent, once
OLD-AGENT (the one OLD-ID belongs to) has actually ended
(WAIT-FOR-AGENT-TO-END), in case it can continue that conversation in
SESSION's new folder: SESSION/RESUME when it is offered (the protocol's
own way to continue without a replay), SESSION/LOAD otherwise, with
SESSION-REPLAYING-P set meanwhile, since the protocol says an agent
sending it MUST replay the whole conversation, and the text of it is
already above -- only what would be drawn again is dropped; the commands
it announces, its mode and its settings still update SESSION as usual.
Most agents refuse either one outright, since the protocol fixes a
session's folder when it is made, or the new session cannot be opened at
all: either falls back to a plain new conversation, and the text already
in the buffer is never touched. Either way, nothing is sent until MODE
and VALUES (what the user had chosen before) have answered, through
CARRY-OVER-SETTINGS and AFTER-CARRY-OVER."
  (flet ((fresh ()
           (add-note session
                     (format nil "a new session, now in ~A: it does not remember what is above.~@[~%~A~]"
                             (session-directory session) (folder-legend (session-directory session))))
           (start-new session (lambda (started)
                                 (carry-over-settings started old-mode old-values
                                                      (lambda (failed) (after-carry-over started failed)))))))
    (let ((resump (ref (session-capabilities session) "sessionCapabilities" "resume"))
          (loadp (ref (session-capabilities session) "loadSession")))
      (cond
        ((not (or resump loadp))
         (fresh))
        (t
         (setf (session-id session) old-id)
         (when (and loadp (not resump))
           (setf (session-replaying-p session) t))
         (wait-for-agent-to-end
          old-agent
          (lambda ()
           (when (session-open-p session)
            (funcall (if resump #'resume-session #'load-session)
                     (session-agent session) old-id (session-directory session)
                     (lambda (result)
                       (setf (session-replaying-p session) nil)
                       (add-note session
                                 (if resump
                                     (format nil "the same session, now in ~A: it cannot show what came before.~@[~%~A~]"
                                             (session-directory session) (folder-legend (session-directory session)))
                                     (format nil "the same session, now in ~A.~@[~%~A~]"
                                             (session-directory session) (folder-legend (session-directory session)))))
                       (on-ready session result)
                       (carry-over-settings session old-mode old-values
                                            (lambda (failed) (after-carry-over session failed))))
                     (lambda (code message data)
                       (declare (ignore code message data))
                       (setf (session-replaying-p session) nil
                             (session-id session) nil)
                       (fresh))
                     :extra (image-mcp-servers session))))))))))

(defun set-buffer-directory (buffer directory)
  "Give BUFFER the directory DIRECTORY, a plain string CANONICAL-FOLDER has
already checked is a real, existing folder. Never through (SETF
BUFFER-DIRECTORY): that reads DIRECTORY as a CL pathname, where '[', '*'
or '?' are wild, and signals an error for a real folder simply named with
one -- the same trap CANONICAL-FOLDER itself does not fall into.
OPEN-SESSION never hits this, since MAKE-BUFFER stores a fresh buffer's
directory as the plain string it was given, the same way."
  (setf (lem/buffer/internal::buffer-%directory buffer) directory))

(defun rename-for-folder (buffer name directory)
  "Give BUFFER the name a fresh conversation in DIRECTORY would have. Does
nothing when it already has that exact name: UNIQUE-BUFFER-NAME would see
it as taken by itself and append a number."
  (let ((target (format nil "*acp: ~A (~A)*" name (directory-label directory))))
    (unless (equal target (buffer-name buffer))
      (ignore-errors (buffer-rename buffer (unique-buffer-name target))))))

(defun still-chosen-mode (old)
  "OLD's SESSION-CHOSEN-MODE, only if it is still OLD's current mode: a
choice the agent (or anything else) has since moved away from is not
really in force any more, and must not be pushed onto the new session."
  (let ((chosen (session-chosen-mode old)))
    (and chosen (equal chosen (session-mode old)) chosen)))

(defun still-chosen-options (old)
  "OLD's SESSION-CHOSEN-OPTIONS, only those still equal to that option's
current value in OLD: the same care as STILL-CHOSEN-MODE, for settings."
  (loop :for (id . value) :in (session-chosen-options old)
        :for option := (find id (adjoin-model-option old (session-options old))
                             :key (lambda (o) (ref o "id")) :test #'equal)
        :when (and option (equal value (ref option "currentValue")))
        :collect (cons id value)))

(defun acp-cd-to (old directory)
  "Move OLD to DIRECTORY: a new session of the same agent, in OLD's own
buffer, trying first to continue OLD's conversation there
(START-AFTER-CD). Starts the new agent before touching OLD at all: if
that fails, OLD is untouched. Once it has started, OLD is closed the way
END-SESSION is (any question of its own cancelled first, with a line that
says so, since it was about the conversation that is about to be
replaced, and its unfinished tool calls marked stopped, so none is left
showing as pending; the agent stops after, so that it still gets the
answer), and what is OLD's own but still useful -- the draft being
typed, the blocks waiting to go with it, the message history -- moves to
the new session."
  (let* ((buffer (session-buffer old))
         (draft (input-string old))
         (draft-blocks (session-draft-blocks old))
         (old-agent (session-agent old))
         (old-mode (still-chosen-mode old))
         (old-values (still-chosen-options old))
         (old-id (session-id old))
         (new (make-instance 'session :name (session-name old) :directory directory
                                      :buffer buffer :command (session-command old)
                                      :history (session-history old)
                                      :start (lambda (started)
                                               (start-after-cd started old-agent old-id old-mode old-values)))))
    (handler-case
        (setf (session-agent new)
              (start-agent (session-command new)
                           :directory directory
                           :dispatch (lambda (function) (call-in-editor new function))
                           :on-notification (lambda (method params) (on-notification new method params))
                           :on-request (lambda (id method params) (on-request new id method params))
                           :on-exit (lambda (code) (on-exit new code))))
      (error (condition)
        (editor-error "~A did not start in ~A: ~A" (session-name old) directory condition)))
    ;; Everything below that can still go wrong (the buffer's own rename, say) runs
    ;; before OLD is touched at all, so a problem here can never cost the conversation
    ;; the way a later one, after OLD was already closed, once did.
    (set-buffer-directory buffer directory)
    (rename-for-folder buffer (session-name old) directory)
    (setf (session-state old) :closed)
    (when (session-questions old)
      (add-note old "A question was waiting for an answer: cancelled, since the conversation is moving.")
      (cancel-questions old))
    (mark-unfinished-tools old "stopped")
    (image-session-closed old)
    (image-clear-approval old)
    (stop-agent old-agent)
    (as-agent (buffer)
      (delete-between-points (session-output-point old) (buffer-end-point buffer)))
    (forget-undo buffer)
    (remember-agent directory (session-name old))
    (set-up-buffer new)
    ;; The text above stays as it was drawn: the same look goes on below it, and
    ;; the questions in it keep their frames at the window's width (style.lisp).
    (setf (session-look new) (session-look old)
          (session-all-questions new) (copy-list (session-all-questions old)))
    (setf (session-draft-blocks new) draft-blocks)
    (when draft-blocks
      (add-note new "The selected text or mentions chosen before the move still goes with your next message."))
    (unless (string= "" draft)
      (set-input new draft))
    (initialize (session-agent new)
                (lambda (result) (on-initialized new result))
                (on-failed-start new "The start"))
    new))

(define-command acp-cd () ()
  "Move this conversation to another folder: a new session of the same
agent, in this same buffer. Refuses while the agent is working, a
question already waits, or a setting is still being changed; a question
that arrives while the new folder is being chosen does not block the
move, but is cancelled, with a line that says so."
  (let ((session (current-session)))
    (check-can-change-directory session)
    (let ((directory (prompt-for-conversation-folder "New folder: "
                                                      :directory (session-directory session)
                                                      :exclude (session-directory session))))
      (unless (confirm-wide-folder-p directory)
        (editor-error "Not moved."))
      ;; The folder prompt, and the question above, both yield to the agent's own
      ;; events: check once more, now that nothing further yields before the move.
      (when (eq :working (session-state session))
        (editor-error "~A is working: C-c C-c stops it, or wait for it to finish" (session-name session)))
      (cond ((eq :closed (session-state session))
             (editor-error "The conversation has ended"))
            ((equal directory (session-directory session))
             (message "Already in that folder."))
            (t
             (acp-cd-to session directory))))))

(define-key *acp-mode-keymap* "C-c C-d" 'acp-cd)
