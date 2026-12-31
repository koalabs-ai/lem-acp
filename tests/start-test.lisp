(uiop:define-package :lem-acp/tests/start-test
  (:use :cl :rove :lem-acp :lem-acp/client)
  (:import-from :lem-acp/tests/client-test
                :*fake-agent*))
(in-package :lem-acp/tests/start-test)

;;; Helpers, as in chat-test.lisp: the tests play the part of the editor.

(defun run-events (done-p &optional (seconds 10))
  (loop :with end := (+ (get-internal-real-time)
                        (* seconds internal-time-units-per-second))
        :until (funcall done-p)
        :do (assert (< (get-internal-real-time) end) () "Nothing happened in ~D seconds" seconds)
            (lem:receive-event 0.02))
  t)

(defmacro with-events ((&rest args) &body body)
  "Run BODY inside the fake interface and a timer manager, as every test that
touches a session, a timer or M-x acp-doctor needs."
  (declare (ignore args))
  `(lem-fake-interface:with-fake-interface ()
     (lem/common/timer:with-timer-manager (make-instance 'lem-core::lem-timer-manager)
       ,@body)))

(defun state-p (session state)
  (lambda () (eq state (lem-acp::session-state session))))

(defun text (session)
  (lem:buffer-text (lem-acp::session-buffer session)))

(defun shows-p (session string)
  (search string (text session)))

(defun say (session text)
  (lem-acp::send-prompt session text)
  (run-events (lambda () (not (funcall (state-p session :working))))))

(defun call-with-session (function &key (suffix "project"))
  (with-events ()
    (uiop:with-temporary-file (:pathname marker)
      (let* ((directory (uiop:ensure-directory-pathname
                         (format nil "~A-~A" (uiop:native-namestring marker) suffix)))
             (session nil))
        (ensure-directories-exist directory)
        (unwind-protect
             (progn
               (setf session (lem-acp::open-session "fake" *fake-agent*
                                                     (uiop:native-namestring directory)
                                                     #'lem-acp::start-new))
               (when (string= suffix "project")
                 (run-events (state-p session :ready)))
               (funcall function session))
          (when session
            (lem-acp::close-session session)
            (lem:delete-buffer (lem-acp::session-buffer session)))
          (uiop:delete-directory-tree directory :validate t))))))

(defmacro with-session ((session) &body body)
  `(call-with-session (lambda (,session) ,@body)))

(defmacro with-starting-session ((session) &body body)
  "Like WITH-SESSION, but the project's path makes the fake agent's
session/new fail with auth-required, so SESSION never reaches :READY by
itself."
  `(call-with-session (lambda (,session) ,@body) :suffix "needs-login-project"))

(defun press-button (session button-text)
  "Simulate clicking the button whose text is BUTTON-TEXT."
  (lem:with-point ((point (lem:buffer-start-point (lem-acp::session-buffer session))))
    (unless (lem:search-forward point button-text)
      (error "No such button: ~A" button-text))
    (lem:character-offset point (- (length button-text)))
    (lem/button:button-action (lem/button:button-at point))))

(defmacro with-lem-home ((directory) &body body)
  "Run BODY with LEM_HOME pointing at a fresh, temporary DIRECTORY: so that
LEM-CORE:CONFIG, used to remember the last agent and the key hint, never
touches the real settings of whoever runs the tests."
  (let ((old (gensym)) (home (gensym)))
    `(uiop:with-temporary-file (:pathname marker :keep nil)
       (let* ((,home (uiop:ensure-directory-pathname
                      (format nil "~A-home" (uiop:native-namestring marker))))
              (,directory (uiop:native-namestring ,home))
              (,old (uiop:getenv "LEM_HOME")))
         (ensure-directories-exist ,home)
         (sb-posix:setenv "LEM_HOME" ,directory 1)
         (unwind-protect (progn ,@body)
           (if ,old (sb-posix:setenv "LEM_HOME" ,old 1) (sb-posix:unsetenv "LEM_HOME"))
           (uiop:delete-directory-tree ,home :validate t))))))

(defvar *captured-initial-value* :unset
  "What WITH-STUBBED-PROMPT's stand-in for PROMPT-FOR-STRING was offered.")

(defmacro with-stubbed-prompt (&body body)
  "Run BODY as if the user pressed Return at a PROMPT-FOR-STRING right away,
accepting whatever :INITIAL-VALUE it was offered (also kept in
*CAPTURED-INITIAL-VALUE*, to check what that was). The package is locked, so
the swap is temporary and restored even if BODY signals."
  (let ((old (gensym)))
    `(let ((,old (symbol-function 'lem:prompt-for-string))
          (*captured-initial-value* :unset))
       (sb-ext:without-package-locks
         (setf (symbol-function 'lem:prompt-for-string)
               (lambda (prompt &rest args &key initial-value &allow-other-keys)
                 (declare (ignore prompt args))
                 (setf *captured-initial-value* initial-value))))
       (unwind-protect (progn ,@body)
         (sb-ext:without-package-locks
           (setf (symbol-function 'lem:prompt-for-string) ,old))))))

;;; Tests

(deftest help-for-an-agent
  (testing "every agent of lem-acp:*agents* has its own entry in *agent-help*"
    (dolist (entry lem-acp:*agents*)
      (ok (assoc (first entry) lem-acp::*agent-help* :test #'string=))))
  (testing "every entry has something to say"
    (dolist (pair lem-acp::*agent-help*)
      (ok (plusp (length (lem-acp::agent-help-install (cdr pair)))))
      (ok (plusp (length (lem-acp::agent-help-login (cdr pair)))))))
  (testing "one that the user added gets a generic answer"
    (let ((help (lem-acp::agent-help "a brand new one")))
      (ok (equal "See its own documentation." (lem-acp::agent-help-install help)))
      (ok (equal "See its own documentation." (lem-acp::agent-help-login help))))))

(deftest install-help
  (testing "lists every known agent, with something to do"
    (with-events ()
      (let ((lem-acp:*agents* (list (list "claude" "claude-agent-acp")
                                    (list "mystery" "mystery-program"))))
        (lem-acp::show-install-help)
        (let ((buffer (lem:get-buffer "*acp: install an agent*")))
          (unwind-protect
               (let ((text (lem:buffer-text buffer)))
                 (ok (search "No agent is installed" text))
                 (ok (search "claude" text))
                 (ok (search "npm install -g @agentclientprotocol/claude-agent-acp" text))
                 (ok (search "mystery" text))
                 (ok (search "See its own documentation." text))
                 (ok (search "acp-doctor" text)))
            (lem:delete-buffer buffer)))))))

(deftest choosing-the-only-agent
  (testing "with one agent installed, there is nothing to ask"
    (ok (equal "solo" (lem-acp::choose-agent "/project/" '(("solo" "program")))))))

(deftest choosing-among-several-with-one-remembered
  (with-lem-home (home)
    (lem-acp::remember-agent "/many/" "gemini")
    (let ((agents '(("claude" "p1") ("gemini" "p2") ("opencode" "p3"))))
      (testing "the remembered one is pre-filled and Return takes it"
        (with-stubbed-prompt
          (ok (equal "gemini" (lem-acp::choose-agent "/many/" agents)))
          (ok (equal "gemini" *captured-initial-value*))))
      (testing "one that is no longer installed is not pre-filled"
        (with-stubbed-prompt
          (lem-acp::choose-agent "/many/" '(("claude" "p1") ("opencode" "p3")))
          (ok (equal "" *captured-initial-value*)))))))

(deftest remembering-the-agent
  (with-lem-home (home)
    (testing "nothing remembered yet"
      (ok (null (lem-acp::last-agent "/a/project/"))))
    (lem-acp::remember-agent "/a/project/" "claude")
    (ok (equal "claude" (lem-acp::last-agent "/a/project/")))
    (testing "a second project remembers its own agent"
      (lem-acp::remember-agent "/another/project/" "opencode")
      (ok (equal "claude" (lem-acp::last-agent "/a/project/")))
      (ok (equal "opencode" (lem-acp::last-agent "/another/project/"))))
    (testing "using another agent in the same project replaces it"
      (lem-acp::remember-agent "/a/project/" "gemini")
      (ok (equal "gemini" (lem-acp::last-agent "/a/project/"))))
    (testing "a malformed stored value is not used, and does not signal"
      (setf (lem-core:config :lem-acp-last-agent) "not a list of pairs")
      (ok (null (lem-acp::last-agent "/a/project/")))
      (ok (lem-acp::remember-agent "/a/project/" "claude"))
      (ok (equal "claude" (lem-acp::last-agent "/a/project/"))))
    (testing "the list does not grow without limit"
      (let ((lem-acp:*remembered-projects* 3))
        (dotimes (i 5) (lem-acp::remember-agent (format nil "/p~D/" i) "claude"))
        (ok (<= (length (lem-core:config :lem-acp-last-agent)) 3))
        (ok (equal "claude" (lem-acp::last-agent "/p4/")))))))

(deftest config-failures-are-not-fatal
  (uiop:with-temporary-file (:pathname marker :keep t)
    (let ((old (uiop:getenv "LEM_HOME"))
          ;; A path whose parent is an ordinary file: config.lisp cannot be created there.
          (unusable (format nil "~A/settings/" (uiop:native-namestring marker))))
      (sb-posix:setenv "LEM_HOME" unusable 1)
      (unwind-protect
           (progn
             (testing "remembering an agent"
               (ok (handler-case (progn (lem-acp::remember-agent "/somewhere/" "claude") t)
                     (error () nil)))
               (ok (null (lem-acp::last-agent "/somewhere/"))))
             (with-session (session)
               (testing "the key hint"
                 (ok (handler-case (progn (lem-acp::maybe-show-key-hint session) t)
                       (error () nil)))
                 (ok (shows-p session "Return sends")))))
        (if old (sb-posix:setenv "LEM_HOME" old 1) (sb-posix:unsetenv "LEM_HOME"))
        (uiop:delete-file-if-exists marker)))))

(deftest the-key-hint-is-shown-once
  (with-lem-home (home)
    (with-session (session)
      (testing "shown the first time"
        (lem-acp::maybe-show-key-hint session)
        (ok (shows-p session "Return sends"))
        (ok (shows-p session "C-c C-c stops"))
        (ok (shows-p session "C-c C-a answers")))
      (testing "not shown again, even in another conversation"
        (let ((before (length (text session))))
          (lem-acp::maybe-show-key-hint session)
          (ok (= before (length (text session)))))))))

(deftest login-commands
  (testing "words are quoted like a shell line"
    (ok (equal "a \"b c\"" (lem-acp::shell-words '("a" "b c")))))
  (testing "names that change how programs are found or loaded are flagged"
    (ok (lem-acp::flagged-variable-p "PATH"))
    (ok (lem-acp::flagged-variable-p "LD_PRELOAD"))
    (ok (lem-acp::flagged-variable-p "NODE_OPTIONS"))
    (ok (not (lem-acp::flagged-variable-p "TOKEN"))))
  (with-session (session)
    (setf (slot-value session 'lem-acp::command) (list "my-agent" "--acp"))
    (testing "a terminal method adds its own arguments and environment"
      (let ((method (object "type" "terminal" "args" '("--login")
                            "env" (object "TOKEN" "x"))))
        (ok (equal "TOKEN=x my-agent --acp --login"
                   (lem-acp::terminal-login-command session method)))))
    (testing "without extra arguments"
      (ok (equal "my-agent --acp"
                 (lem-acp::terminal-login-command session (object "type" "terminal")))))
    (testing "only the value of a multi-word variable is quoted"
      (ok (equal (format nil "TOKEN=~A my-agent --acp" (uiop:escape-sh-token "a b"))
                 (lem-acp::terminal-login-command
                  session (object "type" "terminal" "env" (object "TOKEN" "a b"))))))
    (testing "a flagged variable is named in DESCRIBE-TERMINAL-METHOD"
      (ok (search "also sets PATH"
                  (lem-acp::describe-terminal-method
                   session (object "type" "terminal" "env" (object "PATH" "/x"))))))
    (testing "a control character refuses the whole command"
      (ok (null (lem-acp::terminal-login-command
                 session (object "type" "terminal"
                                 "args" (list (format nil "a~Ab" (code-char 7)))))))
      (ok (search "could break a shell"
                  (lem-acp::describe-terminal-method
                   session (object "type" "terminal"
                                   "args" (list (format nil "a~Ab" (code-char 7))))))))
    (testing "a type the protocol does not define lists its variables, not a button"
      (ok (eq :other (lem-acp::auth-method-kind (object "type" "env_var"))))
      (ok (search "TOKEN"
                  (lem-acp::describe-other-method
                   (object "type" "env_var" "name" "A key" "env" (object "TOKEN" ""))))))))

(deftest logging-in-when-the-agent-asks
  (with-session (session)
    (lem-acp::send-prompt session "needs login")
    (run-events (state-p session :ready))
    (testing "the fake agent's two auth methods are offered"
      (ok (shows-p session "Log in:"))
      (ok (shows-p session "Run in a terminal: sbcl"))
      (ok (shows-p session "--login")))
    (testing "pressing the button logs in with the protocol itself"
      (press-button session "[Log in with Log in]")
      (run-events (lambda () (shows-p session "Logged in with Log in")))
      (ok (shows-p session "Logged in with Log in"))
      (ok (shows-p session "Send your message again."))))
  (testing "this agent's own help when it offered no method"
    (with-session (session)
      (setf (lem-acp::session-auth-methods session) '())
      (lem-acp::offer-login session)
      (ok (shows-p session "See its own documentation.")))))

(deftest auth-required-from-a-new-session
  (with-starting-session (session)
    (run-events (lambda () (shows-p session "Log in:")))
    (testing "the session stays open, ready for the button"
      (ok (eq :starting (lem-acp::session-state session)))
      (ok (lem-acp::session-agent session))
      (ok (agent-alive-p (lem-acp::session-agent session))))
    (press-button session "[Log in with Log in]")
    (run-events (state-p session :ready))
    (ok (shows-p session "Logged in with Log in"))
    (ok (not (shows-p session "Send your message again.")))))

;;; M-x acp-doctor

(deftest doctor-checks
  (with-events ()
    (let ((buffer (lem:make-buffer "*doctor test*" :enable-undo-p nil))
          ;; Long enough for the scripted agent to start on a busy machine.
          (lem-acp::*doctor-timeout* 4000)
          (before (length (running-agents))))
      (unwind-protect
           (progn
             (lem-acp::doctor-check-all
              buffer
              (list (cons "ok" *fake-agent*)
                    (list "crash" "false")
                    (list "slow" "sleep" "60")))
             (ok (run-events (lambda () (search "Done." (lem:buffer-text buffer))) 30))
             (let ((text (lem:buffer-text buffer)))
               (testing "each one is reported, in the order given"
                 (ok (< (search "ok: found" text) (search "crash: found" text)
                        (search "slow: found" text) (search "Done." text))))
               (testing "success says the protocol version"
                 (ok (search "ok: found at" text))
                 (ok (search "answers initialize (protocol 1)." text)))
               (testing "a crash is not confused with a login problem"
                 (ok (search "crash: found at" text))
                 (ok (search "A real conversation shows its log with C-c C-l." text))
                 (ok (not (search "Log in" (subseq text (search "crash:" text)
                                                   (search "slow:" text))))))
               (testing "a timeout says it may be slow, not a login problem"
                 (ok (search "slow: found at" text))
                 (ok (search "no answer in 4s. It may just be slow to start" text))))
             (testing "no process is left running"
               (ok (run-events (lambda () (= before (length (running-agents)))) 5))))
        (lem:delete-buffer buffer)))))

(deftest doctor-refuses-a-second-run
  (with-events ()
    (let ((lem-acp:*agents* (list (list "slow" "sleep" "60")))
          (lem-acp::*doctor-timeout* 200))
      (unwind-protect
           (progn
             (acp-doctor)
             (ok (signals (acp-doctor) 'lem:editor-error)))
        (ok (run-events (lambda () (not lem-acp::*doctor-running-p*)) 5))
        (let ((buffer (lem:get-buffer "*acp doctor*")))
          (when buffer (lem:delete-buffer buffer)))))))

(deftest doctor-stops-when-the-buffer-is-killed
  (with-events ()
    (let ((buffer (lem:make-buffer "*doctor kill test*" :enable-undo-p nil))
          (lem-acp::*doctor-timeout* 200))
      (setf lem-acp::*doctor-running-p* t)
      (lem-acp::doctor-check-all buffer (list (list "a" "sleep" "60") (list "b" "sleep" "60")))
      (lem:delete-buffer buffer)
      (testing "the flag clears, and nothing signals, with the buffer gone"
        (ok (run-events (lambda () (not lem-acp::*doctor-running-p*)) 5))))))
