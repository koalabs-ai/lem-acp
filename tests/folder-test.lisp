(uiop:define-package :lem-acp/tests/folder-test
  (:use :cl :rove :lem-acp :lem-acp/client)
  (:import-from :lem-acp/tests/client-test
                :*fake-agent*))
(in-package :lem-acp/tests/folder-test)

;;; Helpers, as in chat-test.lisp and sessions-test.lisp: the tests play the part
;;; of the editor.

(defun run-events (done-p &optional (seconds 10))
  (loop :with end := (+ (get-internal-real-time)
                        (* seconds internal-time-units-per-second))
        :until (funcall done-p)
        :do (assert (< (get-internal-real-time) end) () "Nothing happened in ~D seconds" seconds)
            (lem:receive-event 0.02)))

(defmacro with-test-environment (&body body)
  `(lem-fake-interface:with-fake-interface ()
     (lem/common/timer:with-timer-manager (make-instance 'lem-core::lem-timer-manager)
       ,@body)))

(defun state-p (session state)
  (lambda () (eq state (lem-acp::session-state session))))

(defun asked-p (session)
  (lambda () (lem-acp::session-questions session)))

(defun say (session text)
  (lem-acp::send-prompt session text)
  (run-events (lambda () (not (funcall (state-p session :working))))))

(defun ask-permission (session id command)
  "Make SESSION ask to run COMMAND, as sessions-test.lisp's helper of the
same name does: a question with its own id, outside any real turn."
  (lem-acp::on-request session id "session/request_permission"
                       (object "toolCall" (object "toolCallId" (format nil "t~A" id) "title" "run"
                                                  "rawInput" (object "command" command))
                               "options" (list (object "optionId" "yes" "name" "Allow")))))

(defmacro with-temporary-directory ((directory &optional (suffix "project")) &body body)
  `(uiop:with-temporary-file (:pathname marker)
     (let ((,directory (uiop:native-namestring
                        (uiop:ensure-directory-pathname
                         (format nil "~A-~A" (uiop:native-namestring marker) ,suffix)))))
       (ensure-directories-exist ,directory)
       (unwind-protect (progn ,@body)
         (uiop:delete-directory-tree (uiop:ensure-directory-pathname ,directory) :validate t)))))

(defmacro with-lem-home ((directory) &body body)
  "Run BODY with LEM_HOME pointing at a fresh, temporary DIRECTORY, as
start-test.lisp does: so that the projects Lem remembers, and the agent
lem-acp remembers, never touch the real settings of whoever runs the tests.
Lem's own project history (LEM-CORE/COMMANDS/PROJECT::*PROJECTS-HISTORY*)
is cached for the life of the process the first time anything asks for it,
never re-read from LEM_HOME again after that: left alone, one test's saved
projects would leak into every other test that runs after it in the same
run. Unbound on the way in and the way out, so SAVED-PROJECTS always reads
this DIRECTORY's own, empty history file, not a stale one from before."
  (let ((old (gensym)) (home (gensym)))
    `(uiop:with-temporary-file (:pathname marker :keep nil)
       (let* ((,home (uiop:ensure-directory-pathname
                      (format nil "~A-home" (uiop:native-namestring marker))))
              (,directory (uiop:native-namestring ,home))
              (,old (uiop:getenv "LEM_HOME")))
         (ensure-directories-exist ,home)
         (sb-posix:setenv "LEM_HOME" ,directory 1)
         (sb-ext:without-package-locks
           (makunbound 'lem-core/commands/project::*projects-history*))
         (unwind-protect (progn ,@body)
           (sb-ext:without-package-locks
             (makunbound 'lem-core/commands/project::*projects-history*))
           (if ,old (sb-posix:setenv "LEM_HOME" ,old 1) (sb-posix:unsetenv "LEM_HOME"))
           (uiop:delete-directory-tree ,home :validate t))))))

(defmacro with-fake-home ((directory) &body body)
  "Run BODY with $HOME pointing at a fresh, temporary DIRECTORY: so that
TOO-WIDE-P can be made true without touching the real home of whoever runs
the tests."
  (let ((old (gensym)) (home (gensym)))
    `(uiop:with-temporary-file (:pathname marker :keep nil)
       (let* ((,home (uiop:ensure-directory-pathname
                      (format nil "~A-home" (uiop:native-namestring marker))))
              (,directory (uiop:native-namestring ,home))
              (,old (uiop:getenv "HOME")))
         (ensure-directories-exist ,home)
         (sb-posix:setenv "HOME" ,directory 1)
         (unwind-protect (progn ,@body)
           (if ,old (sb-posix:setenv "HOME" ,old 1) (sb-posix:unsetenv "HOME"))
           (uiop:delete-directory-tree ,home :validate t))))))

(defvar *captured-initial-value* :unset
  "What WITH-STUBBED-PROMPT's stand-in for PROMPT-FOR-STRING was offered.")

(defvar *captured-completion-function* nil
  "The :COMPLETION-FUNCTION WITH-STUBBED-PROMPT's stand-in for
PROMPT-FOR-STRING was given: calling it is the same Tab a real prompt
would run, through the real closure lem-acp actually wires in, not the
exported function called directly.")

(defmacro with-stubbed-prompt (&body body)
  "Run BODY as if the user pressed Return at a PROMPT-FOR-STRING right away,
accepting whatever :INITIAL-VALUE it was offered (also kept in
*CAPTURED-INITIAL-VALUE*, to check what that was, and
*CAPTURED-COMPLETION-FUNCTION*, to check what Tab would really do)."
  (let ((old (gensym)))
    `(let ((,old (symbol-function 'lem:prompt-for-string))
          (*captured-initial-value* :unset)
          (*captured-completion-function* nil))
       (sb-ext:without-package-locks
         (setf (symbol-function 'lem:prompt-for-string)
               (lambda (prompt &rest args &key initial-value completion-function &allow-other-keys)
                 (declare (ignore prompt args))
                 (setf *captured-completion-function* completion-function)
                 (setf *captured-initial-value* initial-value))))
       (unwind-protect (progn ,@body)
         (sb-ext:without-package-locks
           (setf (symbol-function 'lem:prompt-for-string) ,old))))))

(defmacro with-typed-prompt ((value) &body body)
  "Run BODY as if the user typed VALUE at a PROMPT-FOR-STRING and pressed
Return, whatever it offered."
  (let ((old (gensym)) (value-var (gensym)))
    `(let ((,old (symbol-function 'lem:prompt-for-string))
          (,value-var ,value))
       (sb-ext:without-package-locks
         (setf (symbol-function 'lem:prompt-for-string)
               (lambda (&rest args) (declare (ignore args)) ,value-var)))
       (unwind-protect (progn ,@body)
         (sb-ext:without-package-locks
           (setf (symbol-function 'lem:prompt-for-string) ,old))))))

(defmacro with-prompt-side-effect ((value effect) &body body)
  "Run BODY as if the user typed VALUE at a PROMPT-FOR-STRING and pressed
Return, but only once EFFECT has run first -- standing in for something
happening while a real, modal prompt is still open."
  (let ((old (gensym)) (value-var (gensym)))
    `(let ((,old (symbol-function 'lem:prompt-for-string))
          (,value-var ,value))
       (sb-ext:without-package-locks
         (setf (symbol-function 'lem:prompt-for-string)
               (lambda (&rest args) (declare (ignore args)) ,effect ,value-var)))
       (unwind-protect (progn ,@body)
         (sb-ext:without-package-locks
           (setf (symbol-function 'lem:prompt-for-string) ,old))))))

(defmacro with-confirmed-prompt ((&optional (value t)) &body body)
  "Run BODY as if the user answered VALUE (T or NIL) to every
PROMPT-FOR-Y-OR-N-P: the one question CONFIRM-WIDE-FOLDER-P asks."
  (let ((old (gensym)) (value-var (gensym)))
    `(let ((,old (symbol-function 'lem:prompt-for-y-or-n-p))
          (,value-var ,value))
       (sb-ext:without-package-locks
         (setf (symbol-function 'lem:prompt-for-y-or-n-p)
               (lambda (&rest args) (declare (ignore args)) ,value-var)))
       (unwind-protect (progn ,@body)
         (sb-ext:without-package-locks
           (setf (symbol-function 'lem:prompt-for-y-or-n-p) ,old))))))

(defun open-fake (directory)
  "Open a conversation with the fake agent in DIRECTORY, and wait until it is ready."
  (let ((session (lem-acp::open-session "fake" *fake-agent* directory #'lem-acp::start-new)))
    (run-events (state-p session :ready))
    session))

(defun close-whatever-is-there (session)
  "Close whichever session SESSION's buffer now shows (ACP-CD may have
replaced it with another one) and delete the buffer."
  (let* ((buffer (lem-acp::session-buffer session))
         (current (lem-acp::buffer-session buffer)))
    (when current (lem-acp::close-session current))
    (lem:delete-buffer buffer)))

(defun messages-text ()
  (let ((buffer (lem:get-buffer "*Messages*")))
    (if buffer (lem:buffer-text buffer) "")))

(defun image-tokens-for (session)
  "The tokens *IMAGE-SESSIONS* still has for SESSION, if any."
  (let ((tokens '()))
    (maphash (lambda (token conversation)
               (when (eq (lem-acp::image-conversation-session conversation) session)
                 (push token tokens)))
             lem-acp::*image-sessions*)
    tokens))

(defmacro with-moved-session ((new old) (a b) &body body)
  "Open a conversation in temporary project A, move it to temporary
project B with M-x acp-cd (stubbed to type B's own path), bind NEW to
whatever session the buffer shows afterward and OLD to the one it
replaced, wait for NEW to be ready, run BODY, and close whichever session
is there at the end."
  (let ((session (gensym)))
    `(with-temporary-directory (,a)
       (with-temporary-directory (,b)
         (let ((,session (open-fake ,a)))
           (unwind-protect
                (progn
                  (setf (lem:current-buffer) (lem-acp::session-buffer ,session))
                  (with-typed-prompt (,b)
                    (lem-acp::acp-cd))
                  (let ((,old ,session)
                        (,new (lem-acp::buffer-session (lem-acp::session-buffer ,session))))
                    (run-events (state-p ,new :ready))
                    ,@body))
             (close-whatever-is-there ,session)))))))

;;; Choosing a folder to start in

(deftest recent-folders-combines-lem-and-lem-acp-without-repeats
  (with-test-environment
    (with-lem-home (home)
      (with-temporary-directory (a)
        (with-temporary-directory (b)
          (uiop:with-temporary-file (:pathname marker)
            (let ((gone (uiop:native-namestring
                        (uiop:ensure-directory-pathname
                         (format nil "~A-gone" (uiop:native-namestring marker))))))
              (ensure-directories-exist gone)
              (lem-acp::remember-agent a "claude")
              (lem-core/commands/project::remember-project b)
              (lem-core/commands/project::remember-project a)
              (lem-acp::remember-agent gone "claude")
              (uiop:delete-directory-tree (uiop:ensure-directory-pathname gone) :validate t)
              (let ((folders (lem-acp::recent-folders)))
                (testing "both sources are offered, each with its own last slash"
                  (ok (member (lem-acp::canonical-folder a) folders :test #'equal))
                  (ok (member (lem-acp::canonical-folder b) folders :test #'equal)))
                (testing "a project that is remembered by both is offered once"
                  (ok (= 1 (count (lem-acp::canonical-folder a) folders :test #'equal))))
                (testing "a folder that no longer exists is not offered"
                  (ok (not (member (lem-acp::canonical-folder gone) folders :test #'equal))))))))))))

(deftest recent-folders-never-the-home-folder-and-can-exclude-one
  (with-test-environment
    (with-fake-home (home)
      (with-lem-home (lem-home)
        (with-temporary-directory (a)
          (with-temporary-directory (b)
            (lem-acp::remember-agent home "claude")
            (lem-acp::remember-agent a "claude")
            (lem-acp::remember-agent b "claude")
            (let ((folders (lem-acp::recent-folders)))
              (testing "the home folder is never offered"
                (ok (not (member (lem-acp::canonical-folder home) folders :test #'equal))))
              (testing "both ordinary projects are"
                (ok (member (lem-acp::canonical-folder a) folders :test #'equal))
                (ok (member (lem-acp::canonical-folder b) folders :test #'equal))))
            (testing "EXCLUDE leaves one more out"
              (ok (not (member (lem-acp::canonical-folder a) (lem-acp::recent-folders (lem-acp::canonical-folder a))
                               :test #'equal))))))))))

(defmacro with-odd-path-directory ((directory) &body body)
  "Like WITH-TEMPORARY-DIRECTORY, but the folder's own name has '[' and ']'
in it, made and removed with a plain shell command, never a CL pathname
(which would read them as a pattern, as UIOP:ENSURE-DIRECTORY-PATHNAME and
friends do -- the very trap this helper exists to not fall into itself)."
  (let ((marker (gensym)))
    `(uiop:with-temporary-file (:pathname ,marker)
       (let ((,directory (format nil "~A-pro[1]ject/" (uiop:native-namestring ,marker))))
         (uiop:run-program (list "mkdir" "-p" ,directory))
         (unwind-protect (progn ,@body)
           (uiop:run-program (list "rm" "-rf" ,directory)))))))

(deftest a-project-with-wild-looking-characters-in-its-path
  (with-test-environment
    (with-lem-home (home)
      (with-odd-path-directory (odd)
        (lem-acp::remember-agent odd "claude")
        (testing "CANONICAL-FOLDER resolves it, without reading it as a pattern"
          (ok (lem-acp::canonical-folder odd)))
        (testing "RECENT-FOLDERS does not choke on it, and still offers it"
          (ok (member (lem-acp::canonical-folder odd) (lem-acp::recent-folders) :test #'equal)))
        (uiop:with-temporary-file (:pathname file :keep t)
          (testing "a plain file is refused: it is not a directory"
            (ok (not (lem-acp::canonical-folder (uiop:native-namestring file))))))))))

(deftest starting-from-a-wide-folder-asks
  (with-test-environment
    (with-fake-home (home)
      (with-temporary-directory (target)
        (let* ((lem-acp:*agents* (list (list* "fake" *fake-agent*)))
               (marker (lem:make-buffer "*folder-test marker*" :temporary t :directory home)))
          (unwind-protect
               (progn
                 (setf (lem:current-buffer) marker)
                 (ok (lem-acp::too-wide-p (lem:buffer-directory marker)))
                 (with-typed-prompt (target)
                   (lem-acp::acp nil))
                 (let ((session (first (lem-acp::open-sessions))))
                   (ok session)
                   (ok (equal (lem-acp::canonical-folder target) (lem-acp::session-directory session)))
                   (lem-acp::close-session session)
                   (lem:delete-buffer (lem-acp::session-buffer session))))
            (lem:delete-buffer marker)))))))

(deftest an-empty-answer-chooses-nothing
  (with-test-environment
    (with-fake-home (home)
      (let ((marker (lem:make-buffer "*folder-test marker 2b*" :temporary t :directory home)))
        (unwind-protect
             (progn
               (setf (lem:current-buffer) marker)
               (with-typed-prompt ("")
                 (ok (signals (lem-acp::acp nil) 'lem:editor-error))))
          (lem:delete-buffer marker))))))

(deftest refused-without-confirming-the-home-folder
  "confirm-wide-folder-p always true: a real agent bound, so a broken
confirmation would actually start it, not fail for an unrelated reason
(no agent installed)"
  (with-test-environment
    (with-fake-home (home)
      (let* ((lem-acp:*agents* (list (list* "fake" *fake-agent*)))
             (marker (lem:make-buffer "*folder-test marker 2c*" :temporary t :directory home)))
        (unwind-protect
             (progn
               (setf (lem:current-buffer) marker)
               (with-typed-prompt (home)
                 (with-confirmed-prompt (nil)
                   (ok (signals (lem-acp::acp nil) 'lem:editor-error))))
               (ok (null (lem-acp::open-sessions))))
          (lem:delete-buffer marker))))))

(deftest a-recent-project-is-offered-and-return-takes-it
  (with-test-environment
    (with-lem-home (home)
      (with-temporary-directory (used)
        (with-temporary-directory (elsewhere)
          (lem-acp::remember-agent used "claude")
          (let ((marker (lem:make-buffer "*folder-test marker 3*" :temporary t :directory elsewhere)))
            (unwind-protect
                 (progn
                   (setf (lem:current-buffer) marker)
                   (with-stubbed-prompt
                     (let ((chosen (lem-acp::acp-directory t)))
                       (ok (equal (lem-acp::canonical-folder used) *captured-initial-value*))
                       (ok (equal (lem-acp::canonical-folder used) chosen)))))
              (lem:delete-buffer marker))))))))

;;; M-x acp from the moved-to project finds the moved conversation

(deftest acp-from-the-new-project-finds-the-moved-conversation
  (with-test-environment
    (with-moved-session (new old) (a b)
      (let ((marker (lem:make-buffer "*folder-test marker 4*" :temporary t :directory b)))
        (unwind-protect
             (progn
               (setf (lem:current-buffer) marker)
               (lem-acp::acp nil)
               (ok (eq (lem:current-buffer) (lem-acp::session-buffer new)))
               (ok (= 1 (length (lem-acp::open-sessions)))))
          (lem:delete-buffer marker))))))

;;; Moving a conversation that is already open

(deftest acp-cd-moves-the-conversation
  (with-test-environment
    (with-moved-session (new old) (a b)
      (let ((buffer (lem-acp::session-buffer old)))
        (testing "a new session, in the same buffer, for the new folder"
          (ok (not (eq old new)))
          (ok (equal (lem-acp::canonical-folder b) (lem-acp::session-directory new)))
          (ok (equal (lem-acp::canonical-folder b)
                    (lem:buffer-directory buffer))))
        (testing "the old conversation is closed, but its text stays"
          (ok (eq :closed (lem-acp::session-state old)))
          (ok (search "fake in" (lem:buffer-text buffer))))
        (testing "a clear line says the new folder"
          (ok (search (format nil "now in ~A" (lem-acp::canonical-folder b))
                     (lem:buffer-text buffer))))
        (testing "the list no longer shows the old session, only the new one"
          (ok (not (member old (lem-acp::every-session))))
          (ok (member new (lem-acp::every-session))))
        (testing "a spec-following agent refuses to continue: a new session, and it says so"
          (ok (search "does not remember" (lem:buffer-text buffer))))))))

(deftest acp-cd-renames-the-buffer-even-to-a-project-of-the-same-last-name
  (with-test-environment
    (with-temporary-directory (a "shop")
      (uiop:with-temporary-file (:pathname marker)
        (let* ((b (uiop:native-namestring
                   (uiop:ensure-directory-pathname (format nil "~Ab/shop" (uiop:native-namestring marker)))))
               (session (progn (ensure-directories-exist b) (open-fake a))))
          (unwind-protect
               (progn
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (b)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (run-events (state-p new :ready))
                   (ok (equal (lem:buffer-name (lem-acp::session-buffer session))
                             (format nil "*acp: fake (shop)*")))))
            (close-whatever-is-there session)
            (uiop:delete-directory-tree (uiop:ensure-directory-pathname b) :validate t)))))))

(deftest acp-cd-moves-to-a-folder-with-wild-looking-characters-in-its-name
  "(SETF BUFFER-DIRECTORY) and PROJECT-DIRECTORY both read a string as a
CL pathname, where '[', '*' or '?' are wild, not plain characters: moving
to a real folder simply named with one must not kill the conversation
(the move used to close the old session and only then fail setting the
new folder, losing both), and a later command in that same chat must
still find its own project instead of showing a backtrace."
  (with-test-environment
    (with-temporary-directory (a)
      (with-odd-path-directory (odd)
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (odd)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (run-events (state-p new :ready))
                   (testing "the move itself succeeded, in the real folder"
                     (ok (equal (lem-acp::canonical-folder odd) (lem-acp::session-directory new)))
                     (ok (equal (lem-acp::canonical-folder odd)
                               (lem:buffer-directory (lem-acp::session-buffer new)))))
                   (testing "a later command in this buffer finds the project, no backtrace"
                     (setf (lem:current-buffer) (lem-acp::session-buffer new))
                     (ok (equal (lem-acp::canonical-folder odd) (lem-acp::project-directory))))))
            (close-whatever-is-there session)))))))

;;; Six ways ACP-CD-TO could quietly carry the wrong thing, or drop the right
;;; thing, across a move: each checked directly against what the old and the
;;; new session actually do, not just what the code looks like it does.

(deftest file-checks-really-follow-the-move-not-just-on-paper
  "allowed-p keeps using the first folder of the buffer"
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b)
        (with-open-file (out (merge-pathnames "in-b.txt" b) :direction :output) (write-string "b" out))
        (with-open-file (out (merge-pathnames "in-a.txt" a) :direction :output) (write-string "a" out))
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (b)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (run-events (state-p new :ready))
                   (testing "a file of the new folder is read without asking"
                     (say new (format nil "read ~Ain-b.txt" b))
                     (ok (not (lem-acp::session-questions new))))
                   (testing "a file of the old folder now asks"
                     (lem-acp::send-prompt new (format nil "read ~Ain-a.txt" a))
                     (run-events (asked-p new))
                     (ok (lem-acp::session-questions new))
                     (let ((question (first (lem-acp::session-questions new))))
                       (lem-acp::answer new question (first (lem-acp::question-options question))))
                     (run-events (state-p new :ready)))))
            (close-whatever-is-there session)))))))

(deftest always-allowed-roots-do-not-carry-over
  "\"Allow to read all of\" is copied to the new session"
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b)
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (push (cons :read (string-right-trim "/" a)) (lem-acp::session-roots session))
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (b)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (run-events (state-p new :ready))
                   (ok (null (lem-acp::session-roots new)))))
            (close-whatever-is-there session)))))))

(deftest always-approved-code-does-not-carry-over
  "\"Always run any code\" is kept (image-session-closed removed): also
check image-session-closed's own effect directly (its token), not only
image-clear-approval's, which a broken ACP-CD-TO could pass alone"
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b)
        (let* ((lem-acp:*image-tools* t)
               (session (open-fake a)))
          (unwind-protect
               (progn
                 (lem-acp::image-approve-always session)
                 (ok (lem-acp::image-approved-p session))
                 (ok (image-tokens-for session))
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (b)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (run-events (state-p new :ready))
                   (testing "the approval does not carry over (buffer-local, image-clear-approval)"
                     (ok (not (lem-acp::image-approved-p new))))
                   (testing "the old session's own tokens are gone (image-session-closed)"
                     (ok (null (image-tokens-for session))))))
            (close-whatever-is-there session)))))))

(deftest the-old-agent-is-stopped
  "The old agent is never stopped"
  (with-test-environment
    (with-moved-session (new old) (a b)
      new
      (let ((agent (lem-acp::session-agent old)))
        (run-events (lambda () (not (member agent (running-agents)))))
        (ok (not (member agent (running-agents))))))))

(deftest settings-are-carried-over-to-a-brand-new-session-too
  "Settings are not carried over to a *new* session"
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b) ; no "elsewhere-ok": the agent refuses, a plain new one starts
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (lem-acp::change-option session "model" "m2" t)
                 (run-events (lambda () (equal "m2" (lem-acp::ref
                                                     (lem-acp::option-of-category session "model")
                                                     "currentValue"))))
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (b)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (run-events (state-p new :ready))
                   (ok (search "a new session" (lem:buffer-text (lem-acp::session-buffer session))))
                   (ok (equal "m2" (lem-acp::ref (lem-acp::option-of-category new "model") "currentValue")))))
            (close-whatever-is-there session)))))))

(deftest a-model-known-only-from-the-models-field-is-carried-over
  ;; Such an agent offers no setting for its model: both the choice and the
  ;; move to another folder go through session/set_model.
  (with-test-environment
    (with-temporary-directory (a "models-only")
      (with-temporary-directory (b "models-only")
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (lem-acp::change-model session "big" t)
                 (run-events (lambda () (search "Big" (lem-acp::status-text session))))
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (b)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (run-events (state-p new :ready))
                   (run-events (lambda () (search "Big" (lem-acp::status-text new))))
                   (ok (not (search "Kept its own" (lem:buffer-text (lem-acp::session-buffer new)))))
                   (ok (not (search "could not be set" (lem:buffer-text (lem-acp::session-buffer new)))))))
            (close-whatever-is-there session)))))))

(deftest the-legend-follows-a-move-to-or-from-the-home-folder
  "The home folder legend is gone"
  (with-test-environment
    (with-fake-home (home)
      (with-temporary-directory (a)
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (home)
                   (with-confirmed-prompt (t)
                     (lem-acp::acp-cd)))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (run-events (state-p new :ready))
                   (testing "moving into the home folder shows the legend"
                     (ok (search "not one project" (lem:buffer-text (lem-acp::session-buffer session)))))
                   (testing "moving back out of it does not"
                     (with-temporary-directory (c)
                       (setf (lem:current-buffer) (lem-acp::session-buffer new))
                       (with-typed-prompt (c)
                         (lem-acp::acp-cd))
                       (let ((newer (lem-acp::buffer-session (lem-acp::session-buffer session))))
                         (run-events (state-p newer :ready))
                         (ok (not (search "not one project"
                                         (subseq (lem:buffer-text (lem-acp::session-buffer session))
                                                 (search "now in" (lem:buffer-text (lem-acp::session-buffer session))
                                                        :from-end t))))))))))
            (close-whatever-is-there session)))))))

;;; Already-noticed breaks, kept

(deftest acp-cd-refuses-while-working
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b)
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (lem-acp::send-prompt session "slow")
                 (run-events (lambda () (eq :working (lem-acp::session-state session))))
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (ok (signals (lem-acp::acp-cd) 'lem:editor-error))
                 (lem-acp::cancel-turn session)
                 (run-events (state-p session :ready)))
            (close-whatever-is-there session)))))))

(deftest acp-cd-refuses-with-a-pending-question
  (with-test-environment
    (with-temporary-directory (a)
      (let ((session (open-fake a)))
        (unwind-protect
             (progn
               (lem-acp::send-prompt session "permission")
               (run-events (asked-p session))
               (setf (lem:current-buffer) (lem-acp::session-buffer session))
               (ok (signals (lem-acp::acp-cd) 'lem:editor-error))
               (let ((question (first (lem-acp::session-questions session))))
                 (lem-acp::answer session question (first (lem-acp::question-options question))))
               (run-events (state-p session :ready)))
          (close-whatever-is-there session))))))

(deftest a-question-that-arrives-while-the-folder-prompt-is-open-does-not-block-the-move
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b)
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-prompt-side-effect (b (ask-permission session 42 "echo during the prompt"))
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (run-events (state-p new :ready))
                   (testing "the move went ahead"
                     (ok (equal (lem-acp::canonical-folder b) (lem-acp::session-directory new))))
                   (testing "the question was cancelled, not left open"
                     (ok (null (lem-acp::session-questions session)))
                     (ok (search "cancelled" (lem:buffer-text (lem-acp::session-buffer session)))))))
            (close-whatever-is-there session)))))))

(deftest acp-cd-to-the-same-folder-does-nothing
  (with-test-environment
    (with-temporary-directory (a)
      (let ((session (open-fake a)))
        (unwind-protect
             (let ((before (length (messages-text))))
               (setf (lem:current-buffer) (lem-acp::session-buffer session))
               (with-typed-prompt (a)
                 (lem-acp::acp-cd))
               (ok (search "Already in that folder." (subseq (messages-text) before)))
               (ok (eq session (lem-acp::buffer-session (lem-acp::session-buffer session)))))
          (close-whatever-is-there session))))))

(deftest acp-cd-refuses-a-folder-that-does-not-exist-and-never-makes-one
  (with-test-environment
    (with-temporary-directory (a)
      (let* ((session (open-fake a))
             (missing (format nil "~Ano-such-folder/" a)))
        (unwind-protect
             (progn
               (setf (lem:current-buffer) (lem-acp::session-buffer session))
               (with-typed-prompt (missing)
                 (ok (signals (lem-acp::acp-cd) 'lem:editor-error)))
               (ok (eq session (lem-acp::buffer-session (lem-acp::session-buffer session))))
               (ok (not (probe-file missing))))
          (close-whatever-is-there session))))))

(deftest acp-cd-moves-at-completion-and-the-project-label
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b)
        (with-open-file (out (merge-pathnames "hello.txt" b) :direction :output)
          (write-string "hi" out))
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (b)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (run-events (state-p new :ready))
                   (testing "'@' offers the files of the new folder"
                     (ok (member "hello.txt" (lem-acp::session-mentions new)
                                 :key #'lem-acp::mention-label :test #'equal)))
                   (testing "M-x acp-list shows the new folder"
                     (ok (equal (lem-acp::session-project-label new)
                                (first (last (uiop:split-string (string-right-trim "/" b)
                                                                :separator "/"))))))))
            (close-whatever-is-there session)))))))

(deftest a-lenient-agent-continues-without-replaying-the-conversation-twice
  "Settings are carried over to a continued session too, not only to a
brand new one; a load must replay, but the already-shown text must not be
drawn again."
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b "elsewhere-ok-project")
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (lem-acp::change-option session "model" "m2" t)
                 (run-events (lambda () (equal "m2" (lem-acp::ref
                                                     (lem-acp::option-of-category session "model")
                                                     "currentValue"))))
                 (setf (lem-acp::session-mode session) "code"
                       (lem-acp::session-chosen-mode session) "code")
                 (lem-acp::set-input session "unsent draft")
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (b)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (testing "the draft is carried over right away"
                     (ok (equal "unsent draft" (lem-acp::input-string new))))
                   (run-events (state-p new :ready))
                   (testing "a lenient agent is offered to continue the same conversation"
                     (ok (search "the same session" (lem:buffer-text (lem-acp::session-buffer session))))
                     (ok (not (search "does not remember" (lem:buffer-text (lem-acp::session-buffer session))))))
                   (testing "what it replayed, per the protocol, is dropped, not drawn twice"
                     (ok (not (search "REPLAYED" (lem:buffer-text (lem-acp::session-buffer session))))))
                   ;; :READY is set before CARRY-OVER-SETTINGS's own round trip answers:
                   ;; the mode and the setting are not actually in place yet at that point.
                   (run-events (lambda () (zerop (lem-acp::session-settings-pending new))))
                   (testing "the mode and the setting are set again"
                     (ok (equal "code" (lem-acp::session-mode new)))
                     (ok (equal "m2" (lem-acp::ref (lem-acp::option-of-category new "model")
                                                   "currentValue"))))))
            (close-whatever-is-there session)))))))

(deftest a-value-the-new-session-does-not-offer-is-not-sent
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b2 "elsewhere-ok-project2")
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 ;; Not through CHANGE-OPTION's USER-CHOSEN: an agent-set value, not
                 ;; something the user picked, must not even be considered. Its own
                 ;; currentValue is set to match, so STILL-CHOSEN-OPTIONS (a different
                 ;; check, for a choice no longer in force) does not filter it out first.
                 (setf (lem-acp::session-options session)
                       (list (object "id" "model" "name" "Model" "category" "model"
                                    "currentValue" "not-offered"
                                    "options" (list (object "group" "g" "name" "Group"
                                                            "options" (list (object "value" "m1" "name" "Small")
                                                                            (object "value" "m2" "name" "Large")))))))
                 (setf (lem-acp::session-chosen-options session) '(("model" . "not-offered")))
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (b2)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (run-events (state-p new :ready))
                   (ok (equal "m2" (lem-acp::ref (lem-acp::option-of-category new "model") "currentValue")))
                   (ok (search "Kept its own" (lem:buffer-text (lem-acp::session-buffer session))))))
            (close-whatever-is-there session)))))))

(deftest draft-blocks-and-history-move-with-the-conversation
  "By reading: the message history (M-p) is lost too"
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b)
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (lem/common/history:add-history (lem-acp::session-history session) "an old message")
                 (setf (lem-acp::session-draft-blocks session)
                       (list (object "type" "text" "text" "picked before the move")))
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (b)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (testing "the blocks picked before the move are still there, and said"
                     (ok (lem-acp::session-draft-blocks new))
                     (ok (search "still goes with your next message"
                                (lem:buffer-text (lem-acp::session-buffer session)))))
                   (testing "the same history object, so M-p still finds the old message"
                     (ok (eq (lem-acp::session-history session) (lem-acp::session-history new))))))
            (close-whatever-is-there session)))))))

(deftest a-message-sent-during-the-move-waits-until-its-settings-are-set
  "on-ready calls send-waiting, and on-ready-extra (the carried-over settings)
runs after it: a message queued during the move must not go out first"
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b)
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (lem-acp::change-option session "model" "m2" t)
                 (run-events (lambda () (equal "m2" (lem-acp::ref
                                                     (lem-acp::option-of-category session "model")
                                                     "currentValue"))))
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (b)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   ;; SEND-PROMPT's own :STARTING branch (unchanged) queues this: the new
                   ;; session has not even answered session/new yet.
                   (lem-acp::send-prompt new "queued message")
                   (ok (lem-acp::session-waiting new))
                   (run-events (state-p new :ready))
                   (testing "the carried-over setting reached the new session"
                     (ok (equal "m2" (lem-acp::ref (lem-acp::option-of-category new "model") "currentValue"))))
                   (testing "the queued message was still sent, once ready"
                     (ok (search "echo: queued message" (lem:buffer-text (lem-acp::session-buffer session)))))))
            (close-whatever-is-there session)))))))

;;; The folder prompt again: the list, '~', a refused setting, the old
;;; process, suggestions, broken completion, a stale choice, a replay, order,
;;; small wording, a cancelled tool.

(deftest folder-completion-offers-every-recent-folder-cleanly
  "Picking a recent folder from the full list Tab shows must give back a
path that is actually accepted, with nothing of the path-completion
machinery itself (such as the stand-in text used to ask for it) stuck
onto what the user picked."
  (with-test-environment
    (with-lem-home (home)
      (with-temporary-directory (a)
        (with-temporary-directory (b)
          (lem-acp::remember-agent a "claude")
          (lem-acp::remember-agent b "claude")
          (testing "empty input: the full list, no path-completion artefact (no \"./\")"
            (let ((items (lem-acp::folder-completion-strings "" "/tmp/" nil "/tmp/")))
              (ok (member (lem-acp::canonical-folder a) items :test #'equal))
              (ok (member (lem-acp::canonical-folder b) items :test #'equal))
              (ok (notany (lambda (i) (search "./" i)) items))))
          (testing "input left exactly as suggested: the same, not narrowed to it alone"
            (let ((items (lem-acp::folder-completion-strings (lem-acp::canonical-folder a) "/tmp/"
                                                             nil (lem-acp::canonical-folder a))))
              (ok (member (lem-acp::canonical-folder b) items :test #'equal))))
          (testing "picking one of them resolves correctly"
            (let* ((items (lem-acp::folder-completion-strings "" "/tmp/" nil "/tmp/"))
                   (picked (first items)))
              (ok (lem-acp::canonical-folder picked)))))))))

(deftest expand-tilde-test
  "EXPAND-TILDE is the only place lem-acp treats a leading '~' specially:
CANONICAL-FOLDER itself never does, by design, so a typed '~' or '~/...'
must be turned into the real home folder before it gets there."
  (let ((home (string-right-trim "/" (uiop:native-namestring (user-homedir-pathname)))))
    (ok (equal home (lem-acp::expand-tilde "~")))
    (ok (equal (format nil "~A/proj" home) (lem-acp::expand-tilde "~/proj")))
    (ok (equal "/abs/path" (lem-acp::expand-tilde "/abs/path")))
    (ok (equal "~other" (lem-acp::expand-tilde "~other")))))

(deftest a-typed-tilde-is-expanded-to-the-home-folder
  (with-test-environment
    (with-fake-home (home)
      (ensure-directories-exist (format nil "~Aproj/" home))
      (let* ((lem-acp:*agents* (list (list* "fake" *fake-agent*)))
             (marker (lem:make-buffer "*folder-test tilde*" :temporary t :directory home)))
        (unwind-protect
             (progn
               (setf (lem:current-buffer) marker)
               (with-typed-prompt ("~/proj")
                 (lem-acp::acp nil))
               (let ((session (first (lem-acp::open-sessions))))
                 (ok session)
                 (ok (equal (lem-acp::canonical-folder (format nil "~Aproj" home))
                           (lem-acp::session-directory session)))
                 (lem-acp::close-session session)
                 (lem:delete-buffer (lem-acp::session-buffer session))))
          (lem:delete-buffer marker))))))

(deftest a-refused-setting-keeps-the-message-in-the-input
  "A message typed right after a move must not go out in the wrong mode
just because the new session already answered :READY; it must wait for
the carried-over mode to actually be confirmed, and come back to the
input, unsent, if the new session refuses it."
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b "refuse-mode-project")
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (setf (lem-acp::session-mode session) "code"
                       (lem-acp::session-chosen-mode session) "code")
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (b)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (lem-acp::send-prompt new "should not go yet")
                   (run-events (lambda () (search "could not be set again"
                                                  (lem:buffer-text (lem-acp::session-buffer session)))))
                   (testing "nothing was sent"
                     (ok (not (search "echo: should not go yet" (lem:buffer-text (lem-acp::session-buffer session))))))
                   (testing "the message is back in the input, for the user to decide"
                     (ok (search "should not go yet" (lem-acp::input-string new))))))
            (close-whatever-is-there session)))))))

(deftest a-plain-mode-change-does-not-hold-a-message-forever
  "CHANGE-OPTION and ACP-SET-MODE's own dedicated path both raise
SESSION-SETTINGS-PENDING, the same counter M-x acp-cd refuses to move
while it is above zero -- but neither one ever empties SESSION-WAITING
again on its own: only CARRY-OVER-SETTINGS, after a move, does that.
SEND-PROMPT must not queue a message on the strength of
SESSION-SETTINGS-PENDING alone then, or a message sent while a plain mode
change is still unanswered would wait forever for something that will
never send it."
  (with-test-environment
    (with-temporary-directory (a)
      (let ((session (open-fake a)))
        (unwind-protect
             (progn
               (setf (lem:current-buffer) (lem-acp::session-buffer session))
               (with-typed-prompt ("Code")
                 (lem-acp::acp-set-mode))
               (testing "the setting is still unanswered, and the message is sent anyway"
                 (ok (plusp (lem-acp::session-settings-pending session)))
                 (lem-acp::send-prompt session "go now"))
               (run-events (lambda () (search "echo: go now" (lem:buffer-text (lem-acp::session-buffer session)))))
               (testing "nothing is left waiting"
                 (ok (null (lem-acp::session-waiting session))))
               (testing "the mode was really set"
                 (ok (equal "code" (lem-acp::session-mode session)))))
          (close-whatever-is-there session))))))

(deftest acp-cd-waits-for-the-old-agent-to-really-end-first
  "ACP-CD-TO starts the new process and lets it try to continue the old
session right away; a real agent that still holds that session for a
moment after its own input closes could refuse, or fail outright, if asked
before it has really ended. WAIT-FOR-AGENT-TO-END must make the attempt
wait for that. Checked by order, not by how long the whole move took (a
plain minimum-elapsed-time check can pass on a busy machine even when
nothing really waited for anything): the new, lenient agent here only
accepts SESSION/LOAD once a lock file the old one removes right before it
really exits is itself gone, so accepting at all proves the wait worked."
  (with-test-environment
    (uiop:with-temporary-file (:pathname marker)
      (let* ((root (format nil "~A-lock/" (uiop:native-namestring marker)))
             (a (format nil "~Aold-write-lock/" root))
             (b (format nil "~Anew-elsewhere-ok-check-lock/" root)))
        (ensure-directories-exist a)
        (ensure-directories-exist b)
        (unwind-protect
             (let ((session (open-fake a)))
               (unwind-protect
                    (progn
                      (say session "hold-exit")
                      (setf (lem:current-buffer) (lem-acp::session-buffer session))
                      (with-typed-prompt (b)
                        (lem-acp::acp-cd))
                      (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                        (run-events (state-p new :ready) 10)
                        (let ((text (lem:buffer-text (lem-acp::session-buffer session))))
                          (testing "the new process really waited: accepted, not refused as too old"
                            (ok (search "the same session" text))
                            (ok (not (search "a new session" text)))))))
                 (close-whatever-is-there session)))
          (uiop:delete-directory-tree (uiop:ensure-directory-pathname root) :validate t))))))

(deftest settings-reach-the-new-session-before-the-message-on-the-wire
  "Checks the order things actually arrived in on the wire, not just the
end state: a carried-over setting must reach the new session before a
message that was queued during the move."
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b)
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (lem-acp::change-option session "model" "m2" t)
                 (run-events (lambda () (equal "m2" (lem-acp::ref
                                                     (lem-acp::option-of-category session "model")
                                                     "currentValue"))))
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (b)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (lem-acp::send-prompt new "queued message")
                   (run-events (state-p new :ready))
                   (say new "order?")
                   (let ((text (lem:buffer-text (lem-acp::session-buffer session))))
                     (ok (< (search "session/set_config_option" text)
                           (search "session/prompt(queued message)" text))))))
            (close-whatever-is-there session)))))))

(deftest acp-new-asks-from-the-home-folder
  "M-x acp-new goes through ACP-DIRECTORY like every other way in: it must
ask too, not quietly use the home folder just because it is already a
deliberate \"start another one\" command."
  (with-test-environment
    (with-fake-home (home)
      (with-temporary-directory (target)
        (let* ((lem-acp:*agents* (list (list* "fake" *fake-agent*)))
               (marker (lem:make-buffer "*folder-test acp-new*" :temporary t :directory home)))
          (unwind-protect
               (progn
                 (setf (lem:current-buffer) marker)
                 (with-typed-prompt (target)
                   (lem-acp::acp-new))
                 (let ((session (first (lem-acp::open-sessions))))
                   (ok session)
                   (ok (equal (lem-acp::canonical-folder target) (lem-acp::session-directory session)))
                   (lem-acp::close-session session)
                   (lem:delete-buffer (lem-acp::session-buffer session))))
            (lem:delete-buffer marker)))))))

(deftest acp-list-new-asks-from-the-home-folder
  "The same as ACP-NEW, for \"n\" in M-x acp-list: it must go through
ACP-DIRECTORY too."
  (with-test-environment
    (with-fake-home (home)
      (with-temporary-directory (target)
        (let ((lem-acp:*agents* (list (list* "fake" *fake-agent*))))
          (unwind-protect
               (progn
                 (let ((marker (lem:make-buffer "*folder-test list-new*" :temporary t :directory home)))
                   (setf (lem:current-buffer) marker)
                   (lem-acp::acp-list))
                 (with-typed-prompt (target)
                   (lem-acp::acp-list-new))
                 (let ((session (first (lem-acp::open-sessions))))
                   (ok session)
                   (ok (equal (lem-acp::canonical-folder target) (lem-acp::session-directory session)))
                   (lem-acp::close-session session)
                   (lem:delete-buffer (lem-acp::session-buffer session))))
            (lem-acp::stop-list-timer nil)
            (let ((list-buffer (lem:get-buffer lem-acp::*list-buffer-name*)))
              (when list-buffer (lem:delete-buffer list-buffer)))))))))

(deftest acp-resume-asks-from-the-home-folder
  "M-x acp-resume goes through ACP-DIRECTORY, the same as every other way
in: starting from the home folder, it must ask for a real project too,
not quietly try to resume a conversation there."
  (with-test-environment
    (with-fake-home (home)
      (with-temporary-directory (target)
        (let* ((lem-acp:*agents* (list (list* "fake" *fake-agent*)))
               (marker (lem:make-buffer "*folder-test acp-resume*" :temporary t :directory home)))
          (unwind-protect
               (progn
                 (setf (lem:current-buffer) marker)
                 (with-typed-prompt (target)
                   (lem-acp::acp-resume))
                 (let ((session (first (lem-acp::open-sessions))))
                   (ok session)
                   (ok (equal (lem-acp::canonical-folder target) (lem-acp::session-directory session)))
                   ;; Whatever ACP-RESUME does next (asking which old conversation, here)
                   ;; is not this test's concern: only that it asked for the right folder.
                   (close-whatever-is-there session)))
            (lem:delete-buffer marker)))))))

(deftest acp-cd-refuses-the-home-folder-without-confirming
  "M-x acp-cd asks the same \"use the home folder anyway?\" question as
every other way in (CONFIRM-WIDE-FOLDER-P), and a plain \"n\" moves
nothing: the conversation stays exactly where it was."
  (with-test-environment
    (with-fake-home (home)
      (with-temporary-directory (a)
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (home)
                   (with-confirmed-prompt (nil)
                     (ok (signals (lem-acp::acp-cd) 'lem:editor-error))))
                 (ok (eq session (lem-acp::buffer-session (lem-acp::session-buffer session)))))
            (close-whatever-is-there session)))))))

(deftest acp-cd-refuses-when-work-starts-during-the-prompt
  "The folder prompt and the home-folder question both yield back to the
agent's own events while they wait for the user: a turn starting during
either must still be caught and refused, checked again once nothing
further yields before the move."
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b)
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-prompt-side-effect (b (setf (lem-acp::session-state session) :working))
                   (ok (signals (lem-acp::acp-cd) 'lem:editor-error)))
                 (setf (lem-acp::session-state session) :ready))
            (close-whatever-is-there session)))))))

(deftest the-folder-prompt-really-offers-completion
  "Earlier tests of what Tab offers called FOLDER-COMPLETION-STRINGS
directly, never checking that it is actually the function
PROMPT-FOR-CONVERSATION-FOLDER wires in as :COMPLETION-FUNCTION. This goes
through the real prompt instead, captures the closure Lem would really
call on Tab, and calls it itself, the same way Lem's own prompt window
would."
  (with-test-environment
    (with-lem-home (home)
      (with-temporary-directory (a)
        (with-temporary-directory (b)
          (lem-acp::remember-agent a "claude")
          (let ((marker (lem:make-buffer "*folder-test completion wiring*" :temporary t :directory b)))
            (unwind-protect
                 (progn
                   (setf (lem:current-buffer) marker)
                   (with-stubbed-prompt
                     (lem-acp::acp-directory t)
                     (ok *captured-completion-function*)
                     (testing "a bare Tab really lists the recent folders, through the real wiring"
                       (ok (member (lem-acp::canonical-folder a)
                                 (funcall *captured-completion-function* "")
                                 :test #'equal)))))
              (lem:delete-buffer marker))))))))

(deftest no-suggestion-when-there-is-nothing-better-than-the-folder-to-leave
  "With nothing better to offer, the prompt must open empty, not pre-filled
with the very folder the user is trying to get away from (the home folder,
or the one M-x acp-cd is moving out of)."
  (with-test-environment
    (with-lem-home (lem-home)
      (with-fake-home (home)
        (with-temporary-directory (a)
          (testing "starting from the home folder, with nothing recent: no suggestion"
            (with-stubbed-prompt
              (ok (signals (lem-acp::prompt-for-conversation-folder "Folder: " :directory home)
                           'lem:editor-error))
              (ok (equal "" *captured-initial-value*))))
          (testing "moving away from the only known project: no suggestion either"
            (with-stubbed-prompt
              (ok (signals (lem-acp::prompt-for-conversation-folder "Folder: " :directory a :exclude a)
                           'lem:editor-error))
              (ok (equal "" *captured-initial-value*)))))))))

(deftest folder-completion-ignores-a-broken-path-completion-and-strips-backslashes
  "An open '[' with nothing to close it reads as an unterminated wildcard
pattern to Lem's own path completion, which signals an error instead of
returning anything; that error must not propagate out of the folder
prompt. Lem's own path completion also escapes a literal '[' with a '\\'
for display, which must not end up part of the folder's own name. The
stand-in below returns what that completion really returns -- its own
completion-item objects, never plain strings -- so a fix that only works
for strings is caught here."
  (with-test-environment
    (with-lem-home (home)
      (let ((lem-core:*prompt-file-completion-function*
              (lambda (input directory &key directory-only)
                (declare (ignore directory directory-only))
                (if (search "[" input)
                    (error "Can't reliably convert wild pathname")
                    (list (lem/completion-mode:make-completion-item
                           :label (format nil "~Abr\\[1]/" input)))))))
        (testing "an error from path completion does not propagate"
          (ok (equal '() (lem-acp::folder-completion-strings "/tmp/br[" "/tmp/" nil "nope"))))
        (testing "a backslash in a completion-item's own label is removed, not left in"
          (let ((items (lem-acp::folder-completion-strings "/tmp/" "/tmp/" nil "nope")))
            (ok (member "/tmp/br[1]/" items
                       :key #'lem/completion-mode:completion-item-label
                       :test #'equal))))))))

(deftest a-choice-no-longer-in-force-is-not-carried-over
  "SESSION-CHOSEN-MODE must only be carried while it still equals the
session's own current mode: here the agent (or anything else) moved the
session back to \"ask\" without the user choosing that, so the move must
not push the stale \"code\" choice onto the new session."
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b)
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (setf (lem-acp::session-chosen-mode session) "code")
                 ;; The agent (or anything else) moved it back, without the user asking.
                 (setf (lem-acp::session-mode session) "ask")
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (b)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (run-events (state-p new :ready))
                   (ok (equal "ask" (lem-acp::session-mode new)))))
            (close-whatever-is-there session)))))))

(deftest acp-cd-refuses-while-a-setting-is-still-being-changed
  "CHANGE-OPTION already counts SESSION-SETTINGS-PENDING for a plain
SESSION/SET_CONFIG_OPTION call; this checks M-x acp-cd really refuses
while a genuine one is still in flight over the wire -- not a count the
test raised by its own hand, which would pass even if CHANGE-OPTION never
touched the counter at all."
  (with-test-environment
    (with-temporary-directory (a)
      (let ((session (open-fake a)))
        (unwind-protect
             (progn
               (lem-acp::change-option session "model" "m2" t)
               (run-events (lambda () (plusp (lem-acp::session-settings-pending session))))
               (setf (lem:current-buffer) (lem-acp::session-buffer session))
               (ok (signals (lem-acp::acp-cd) 'lem:editor-error))
               (run-events (lambda () (zerop (lem-acp::session-settings-pending session)))))
          (close-whatever-is-there session))))))

(deftest commands-still-update-during-a-replay
  "SESSION-REPLAYING-P must only drop what would be drawn again (a message,
a tool call, the plan): a command the agent announces during the replay is
new information, not a repeat, and must still update the session."
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b "elsewhere-ok-project4")
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-typed-prompt (b)
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (run-events (state-p new :ready))
                   (ok (find "continued" (lem-acp::session-commands new)
                            :key (lambda (c) (lem-acp::ref c "name")) :test #'equal))))
            (close-whatever-is-there session)))))))

(deftest recent-folders-puts-remembered-agents-first
  "The folders lem-acp itself remembers an agent for must sort before
Lem's own saved projects, however long ago the latter were saved: a
conversation only lem-acp knows about (every M-x acp-cd, every fresh
start) must not be pushed behind something merely older."
  (with-test-environment
    (with-lem-home (home)
      (with-temporary-directory (old-save)
        (with-temporary-directory (just-used)
          (lem-core/commands/project::remember-project old-save)
          (lem-acp::remember-agent just-used "claude")
          (let ((folders (lem-acp::recent-folders)))
            (ok (< (position (lem-acp::canonical-folder just-used) folders :test #'equal)
                  (position (lem-acp::canonical-folder old-save) folders :test #'equal)))))))))

(deftest a-cancelled-tool-call-is-marked-stopped-not-left-pending
  "A tool call whose only question was cancelled because the conversation
moved must be marked \"stopped\", the same as MARK-UNFINISHED-TOOLS
already does when a session ends outright -- not left showing [pending]
against a session that no longer exists."
  (with-test-environment
    (with-temporary-directory (a)
      (with-temporary-directory (b)
        (let ((session (open-fake a)))
          (unwind-protect
               (progn
                 (setf (lem:current-buffer) (lem-acp::session-buffer session))
                 (with-prompt-side-effect (b (ask-permission session 55 "echo pending tool"))
                   (lem-acp::acp-cd))
                 (let ((new (lem-acp::buffer-session (lem-acp::session-buffer session))))
                   (run-events (state-p new :ready))
                   (let ((tool (gethash "t55" (lem-acp::session-tools session))))
                     (ok tool)
                     (ok (equal "stopped" (lem-acp::tool-ref tool "status"))))))
            (close-whatever-is-there session)))))))
