;;;; Working in thirty seconds: no agent found, a login that is missing, and the
;;;; first keys to learn. Nothing here writes outside Lem's own settings folder
;;;; (LEM-CORE:CONFIG, which lives in (LEM-HOME)).

(in-package :lem-acp)

;;; What to do for each agent

(defstruct agent-help
  "INSTALL and LOGIN are plain sentences: a command to run, or where to read more."
  install login)

(defparameter *agent-help*
  (list
   (cons "claude"
         (make-agent-help
          :install "npm install -g @agentclientprotocol/claude-agent-acp"
          :login "It uses the login of Claude Code. Run `claude` and sign in, then start again."))
   (cons "codex"
         (make-agent-help
          :install "npm install -g @agentclientprotocol/codex-acp"
          :login "Log in when the chat asks for it. See https://github.com/agentclientprotocol/codex-acp for CODEX_API_KEY, OPENAI_API_KEY and other ways."))
   (cons "gemini"
         (make-agent-help
          :install "npm install -g @google/gemini-cli"
          :login "Set GEMINI_API_KEY: personal Google accounts cannot sign in here since Google moved them to Antigravity."))
   (cons "goose"
         (make-agent-help
          :install "See https://github.com/block/goose for how to install it."
          :login "See https://github.com/block/goose for how to configure a provider."))
   (cons "kimi"
         (make-agent-help
          :install "kimi-cli is archived. Its replacement, kimi-code, installs with: curl -fsSL https://code.kimi.com/kimi-code/install.sh | bash"
          :login "Inside it, run /login and choose Kimi Code OAuth or an API key."))
   (cons "opencode"
         (make-agent-help
          :install "curl -fsSL https://opencode.ai/v2/install | bash"
          :login "Run `opencode auth login`.")))
  "What to do for each name of lem-acp:*agents*. An agent added by the user that
is not here gets a generic answer: see its own documentation.")

(defun agent-help (name)
  (or (cdr (assoc name *agent-help* :test #'string=))
      (make-agent-help :install "See its own documentation."
                        :login "See its own documentation.")))

(defun show-install-help ()
  "A buffer with every agent lem-acp knows, instead of an error."
  (let ((buffer (make-buffer "*acp: install an agent*" :enable-undo-p nil)))
    (erase-buffer buffer)
    (let ((point (buffer-point buffer)))
      (insert-string point
                     (format nil "No agent is installed. lem-acp:*agents* knows these:~%"))
      (dolist (entry *agents*)
        (let* ((name (first entry))
               (help (agent-help name)))
          (insert-string point
                         (format nil "~%~A~%  Install: ~A~%  Log in:  ~A~%"
                                 name (agent-help-install help) (agent-help-login help)))))
      (insert-string point
                     (format nil "~%Add another in init.lisp:~%  (push (list \"name\" \"program\" \"argument\"...) lem-acp:*agents*)~%~%M-x acp-doctor checks again once something is installed.")))
    (buffer-start (buffer-point buffer))
    (pop-to-buffer buffer)))

;;; Remembering the last agent of a project

(defparameter *remembered-projects* 200
  "How many projects keep a remembered agent. The oldest is forgotten first.
Their paths live in Lem's own config.lisp, next to its other settings.")

(defun project-key (directory)
  "DIRECTORY as a stable key: the real path, so a symbolic link to the same
project remembers the same agent."
  (or (real-path directory) directory))

(defun remembered-pair-p (entry)
  (and (consp entry) (stringp (car entry)) (stringp (cdr entry))))

(defun remembered-agents ()
  "The remembered (project . agent) pairs, oldest last, or () when what is
stored is not shaped like that: a hand-edited or an older config.lisp."
  (let ((value (ignore-errors (config :lem-acp-last-agent))))
    (and (listp value) (every #'remembered-pair-p value) value)))

(defun last-agent (directory)
  (cdr (assoc (project-key directory) (remembered-agents) :test #'equal)))

(defun remember-agent (directory name)
  "Best effort: an unusable settings folder must not stop the conversation
from opening."
  (ignore-errors
   (let* ((key (project-key directory))
          (kept (remove key (remembered-agents) :key #'car :test #'equal)))
     (setf (config :lem-acp-last-agent)
           (cons (cons key name)
                 (subseq kept 0 (min (1- *remembered-projects*) (length kept))))))))

(defun choose-agent (directory agents)
  "Pick one of AGENTS, (name program argument...)...: the only one, or the
user's choice, offering the one last used in DIRECTORY first. Return takes it."
  (if (null (rest agents))
      (first (first agents))
      (let* ((names (mapcar #'first agents))
             (remembered (last-agent directory))
             (usable (and (member remembered names :test #'string=) remembered))
             (offered (if usable (cons usable (remove usable names :test #'string=)) names)))
        (match-choice (prompt-for-string "Agent: "
                                         :initial-value (or usable "")
                                         :completion-function
                                         (lambda (input) (complete-choice input offered))
                                         :test-function
                                         (lambda (input) (match-choice input offered))
                                         :history-symbol 'lem-acp)
                      names))))

;;; First conversation ever

(defparameter *key-hint*
  (format nil "Return sends; M-Return or C-j makes a new line.~%C-c C-c stops the agent.~%C-c C-a answers its question.")
  "Shown once, the first time a conversation opens in this Lem.")

(defun maybe-show-key-hint (session)
  "Best effort, like REMEMBER-AGENT: a settings folder that cannot be read or
written must not stop the conversation from opening."
  (unless (ignore-errors (config :lem-acp-seen-keys))
    (ignore-errors (setf (config :lem-acp-seen-keys) t))
    (add-note session *key-hint*)))

;;; Logging in

(defparameter *flagged-variables*
  (list "PATH" "NODE_OPTIONS" "DYLD_INSERT_LIBRARIES" "LD_*")
  "Names whose value changes how programs are found or loaded. A prefix ending
in * matches the start of the name, as in \"LD_*\".")

(defun flagged-variable-p (name)
  (some (lambda (pattern)
          (if (alexandria:ends-with #\* pattern)
              (uiop:string-prefix-p (subseq pattern 0 (1- (length pattern))) name)
              (string-equal pattern name)))
        *flagged-variables*))

(defun unsafe-word-p (word)
  "True when WORD has a character that could break a shell line someone
reads and pastes: a control character, or one that changes the reading
direction. VISIBLE already turns these into text for anything shown as a
message, but a command is meant to be run, not just read."
  (some (lambda (character)
          (let ((code (char-code character)))
            (or (< code 32) (= code 127)
                (<= #x202A code #x202E)
                (<= #x2066 code #x2069))))
        (text-of word)))

(defun shell-word (word)
  (uiop:escape-sh-token (visible word)))

(defun shell-words (words)
  "WORDS, strings, as one shell command line a user can read and run."
  (format nil "~{~A~^ ~}" (mapcar #'shell-word words)))

(defun env-pairs (method)
  "The extra environment of an AuthMethod of type \"terminal\", as (key . value)."
  (let ((env (ref method "env")) (pairs '()))
    (when (hash-table-p env)
      (maphash (lambda (key value) (push (cons key value) pairs)) env))
    (nreverse pairs)))

(defun flagged-variables (method)
  "Names in the method's env that change how programs are found or loaded."
  (loop :for (key . nil) :in (env-pairs method)
        :when (flagged-variable-p (text-of key))
        :collect (one-line key)))

(defun terminal-login-command (session method)
  "The command that logs in from a terminal, for an AuthMethod of type
\"terminal\": the agent's own program and arguments, with what the method adds
and only the value of each variable quoted. NIL when something in it has a
character that could break a shell line: lem-acp refuses to print that."
  (let ((pairs (env-pairs method))
        (args (or (ref method "args") '())))
    (unless (or (some (lambda (pair) (or (unsafe-word-p (car pair)) (unsafe-word-p (cdr pair))))
                      pairs)
                (some #'unsafe-word-p args))
      (format nil "~{~A~^ ~}"
              (append (loop :for (key . value) :in pairs
                            :collect (format nil "~A=~A" (one-line key) (shell-word value)))
                      (mapcar #'shell-word (session-command session))
                      (mapcar #'shell-word args))))))

(defun auth-method-kind (method)
  "AGENT (the default, callable through the protocol's own AUTHENTICATE),
TERMINAL, or :OTHER for a type the protocol does not define yet, such as one
naming environment variables to set by hand."
  (let ((type (ref method "type")))
    (cond ((or (null type) (equal type "agent")) :agent)
          ((equal type "terminal") :terminal)
          (t :other))))

(defun usable-auth-methods (session)
  "The AUTH-METHODS of SESSION that the protocol itself can retry: a button,
not a command to run by hand."
  (remove-if-not (lambda (method) (eq :agent (auth-method-kind method)))
                 (session-auth-methods session)))

(defun try-authenticate (session method)
  (authenticate (session-agent session) (ref method "id")
               (lambda (result)
                 (declare (ignore result))
                 (add-note session (format nil "Logged in with ~A."
                                           (one-line (ref method "name"))))
                 (if (eq :starting (session-state session))
                     (funcall (session-start session) session)
                     (add-note session "Send your message again.")))
               (on-error session "The login")))

(defun describe-terminal-method (session method)
  "What OFFER-LOGIN shows for a method of type \"terminal\": the command, or
why it will not print one."
  (let ((command (terminal-login-command session method))
        (flagged (flagged-variables method)))
    (cond
      ((null command)
       (format nil "~A sent a login command with a character that could break a shell; see its own documentation."
               (one-line (session-name session))))
      (flagged
       (format nil "Run in a terminal: ~A (also sets ~{~A~^, ~}: read it before you paste it)"
               command flagged))
      (t
       (format nil "Run in a terminal: ~A" command)))))

(defun describe-other-method (method)
  "What OFFER-LOGIN shows for a method of a type it does not understand: the
names of the environment variables it mentions, if any."
  (let ((names (mapcar (lambda (pair) (one-line (car pair))) (env-pairs method))))
    (format nil "~A~@[: set ~{~A~^, ~}~]" (one-line (ref method "name")) names)))

(defun offer-login (session)
  "After an auth-required error, say how to log in: from the agent's own
AUTH-METHODS (a button for one the protocol itself can do, a command for one
of type \"terminal\", and the names of the variables for anything else), or
this agent's own help when it offered no method at all."
  (let ((methods (session-auth-methods session)))
    (if (null methods)
        (add-note session
                  (agent-help-login (agent-help (session-name session)))
                  'error-attribute)
        (let ((point (session-output-point session)))
          (blank-line-at point)
          (put point "Log in:" 'error-attribute)
          (dolist (method methods)
            (put point (format nil "~%    "))
            (ecase (auth-method-kind method)
              (:terminal (put point (describe-terminal-method session method) 'dim-attribute))
              (:other (put point (describe-other-method method) 'dim-attribute))
              (:agent (put-button point (format nil "[Log in with ~A]" (one-line (ref method "name")))
                                 'question-attribute
                                 (lambda () (try-authenticate session method))))))
          (setf (session-stream session) :note)))))

;;; M-x acp-doctor

(defparameter *doctor-timeout* 5000
  "Milliseconds that M-x acp-doctor waits for each agent to answer `initialize`.")

(defun version-below-p (version minimum)
  "True when the list of numbers VERSION is below MINIMUM, read the same way."
  (loop :for a :in version :for b :in minimum
        :when (< a b) :return t
        :when (> a b) :return nil
        :finally (return nil)))

(defun version-of (string)
  (mapcar (lambda (part) (or (parse-integer part :junk-allowed t) 0))
          (uiop:split-string (or string "") :separator ".")))

(defun lem-version-line ()
  (let* ((system (ignore-errors (asdf:find-system :lem nil)))
         (version (and system (asdf:component-version system))))
    (format nil "Lem: ~A~:[~; -- lem-acp needs 2.3.0 or later~]"
            (or version "unknown, cannot tell")
            (and version (version-below-p (version-of version) '(2 3 0))))))

(defun program-path (program)
  "Where PROGRAM is in PATH, or NIL."
  (let ((path (ignore-errors
               (string-trim '(#\Newline #\Space)
                            (with-output-to-string (out)
                              (uiop:run-program (list "which" program)
                                                :output out :ignore-error-status t))))))
    (and path (plusp (length path)) path)))

(defvar *doctor-running-p* nil
  "True while M-x acp-doctor is still checking agents: a second run is refused,
so that the two do not write into the buffer at the same time.")

(defun doctor-seconds ()
  "*DOCTOR-TIMEOUT* as a plain duration: milliseconds when under a second,
which a plain (ROUND *DOCTOR-TIMEOUT* 1000) would print as a useless \"0s\"."
  (if (< *doctor-timeout* 1000)
      (format nil "~Dms" *doctor-timeout*)
      (format nil "~Ds" (round *doctor-timeout* 1000))))

(defun doctor-line (buffer text &optional attribute)
  "Add TEXT as its own line at the end of BUFFER, wherever the user's cursor
is, or do nothing once the buffer is gone."
  (unless (deleted-buffer-p buffer)
    (insert-string (buffer-end-point buffer) (format nil "~A~%" text) :attribute attribute)
    (redraw-display)))

(defun check-agent (command on-done)
  "Start COMMAND, a list of strings, ask it to answer `initialize`, and call
ON-DONE once with (:ok version), (:error code message log) or (:timeout).
LOG is the agent's last words on its error output, for an error that is not
an auth-required one. Always stops the agent again, without blocking the
editor meanwhile."
  (let ((donep nil) (agent nil) (timer nil))
    (flet ((done (value)
             (unless donep
               (setf donep t)
               (when timer (stop-timer timer))
               (when agent (stop-agent agent))
               (funcall on-done value))))
      (handler-case
          (setf agent (start-agent command :dispatch (lambda (function) (send-event function))))
        (error (condition)
          (return-from check-agent
            (funcall on-done (list :error nil (princ-to-string condition) nil)))))
      (setf timer (start-timer (make-timer (lambda () (done (list :timeout)))
                                           :name "lem-acp doctor")
                               (max 1 *doctor-timeout*)))
      (initialize agent
                 (lambda (result) (done (list :ok (ref result "protocolVersion"))))
                 (lambda (code message data)
                   (declare (ignore data))
                   (done (list :error code message (last (agent-log agent) 5))))))))

(defun doctor-report (name path outcome)
  (format nil "~A: found at ~A, ~A" name path
          (ecase (first outcome)
            (:ok (format nil "answers initialize (protocol ~A)." (second outcome)))
            (:timeout (format nil "no answer in ~A. It may just be slow to start; try again."
                              (doctor-seconds)))
            (:error (destructuring-bind (code message log) (rest outcome)
                      (cond
                        ((eql code +auth-required+)
                         (format nil "needs a login. ~A" (agent-help-login (agent-help name))))
                        (log
                         (format nil "~A~@[ (~A)~].~{~%    ~A~}" message code (mapcar #'visible log)))
                        (t
                         (format nil "~A~@[ (~A)~]. A real conversation shows its log with C-c C-l."
                                 message code))))))))

(defun doctor-check-all (buffer entries)
  "Check every entry of ENTRIES (lem-acp:*agents*, or what is left of it), one
after another, stopping early if BUFFER was killed."
  (cond
    ((deleted-buffer-p buffer)
     (setf *doctor-running-p* nil))
    ((null entries)
     (doctor-line buffer "Done." 'dim-attribute)
     (setf *doctor-running-p* nil))
    (t
     (destructuring-bind (name program &rest arguments) (first entries)
       (let ((path (program-path program)))
         (if (null path)
             (progn
               (doctor-line buffer (format nil "~A: not found. Install: ~A" name
                                          (agent-help-install (agent-help name)))
                           'error-attribute)
               (doctor-check-all buffer (rest entries)))
             (check-agent (cons program arguments)
                         (lambda (outcome)
                           (doctor-line buffer (doctor-report name path outcome)
                                       (unless (eq (first outcome) :ok) 'error-attribute))
                           (doctor-check-all buffer (rest entries))))))))))

(define-command acp-doctor () ()
  "Check that lem-acp can talk to an agent: the version of Lem, which agents
are installed and where, and whether each answers `initialize`."
  (when *doctor-running-p*
    (editor-error "acp-doctor is already checking; wait for it to finish"))
  (setf *doctor-running-p* t)
  (let ((buffer (make-buffer "*acp doctor*" :enable-undo-p nil)))
    (erase-buffer buffer)
    (doctor-line buffer (lem-version-line))
    (pop-to-buffer buffer)
    (doctor-check-all buffer *agents*)))
