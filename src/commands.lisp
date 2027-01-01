;;;; What the user can do: the mode, its keys and the commands.

(in-package :lem-acp)

(defvar *agents*
  '(("claude" "claude-agent-acp")
    ("codex" "codex-acp")
    ("gemini" "gemini" "--acp")
    ("goose" "goose" "acp")
    ("kimi" "kimi" "acp")
    ("opencode" "opencode" "acp"))
  "The agents M-x acp offers: (name program argument...).
Only the ones that are installed are shown.")

(define-major-mode acp-mode ()
    (:name "ACP"
     :keymap *acp-mode-keymap*)
  (setf (variable-value 'highlight-line :buffer (current-buffer)) nil)
  (add-hook (variable-value 'kill-buffer-hook :buffer (current-buffer))
            'on-kill-buffer)
  (modeline-add-status-list 'modeline-status (current-buffer)))

(define-key *acp-mode-keymap* "Return" 'acp-return)
(define-key *acp-mode-keymap* "M-Return" 'acp-newline)
(define-key *acp-mode-keymap* "C-j" 'acp-newline)
(define-key *acp-mode-keymap* "C-a" 'acp-beginning-of-line)
(define-key *acp-mode-keymap* "M-p" 'acp-previous-input)
(define-key *acp-mode-keymap* "M-n" 'acp-next-input)
(define-key *acp-mode-keymap* "C-c C-c" 'acp-cancel)
(define-key *acp-mode-keymap* "C-c C-a" 'acp-answer)
(define-key *acp-mode-keymap* "C-c C-o" 'acp-set-mode)
(define-key *acp-mode-keymap* "C-c C-s" 'acp-set-option)
(define-key *acp-mode-keymap* "C-c C-i" 'acp-status)
(define-key *acp-mode-keymap* "C-c /" 'acp-insert-command)
(define-key *acp-mode-keymap* "C-c C-l" 'acp-show-log)
(define-key *acp-mode-keymap* "C-c C-t" 'acp-toggle-tool)
(define-key *acp-mode-keymap* "C-c C-e" 'acp-toggle-tools)
(define-key *acp-mode-keymap* "C-c C-y" 'acp-toggle-plan)
(define-key *acp-mode-keymap* "C-c C-q" 'acp-quit)

(defparameter *modeline-other-columns* 20
  "A fixed guess at what Lem's own modeline takes beyond what
MODELINE-BUDGET measures directly: the leading pad, the \"read-only\" or
\"modified\" mark, the posline, the position, and a few columns of spacing
between segments.")

(defun modeline-budget (window)
  "How many columns are left for the chat's own status text, once Lem's own
modeline elements for WINDOW are accounted for: the buffer's name, its
major mode's name, its minor modes', and the global waiting count,
measured directly; the rest (posline, position, spacing) by
*MODELINE-OTHER-COLUMNS*. An estimate, not exact: a long name can still
leave the line too tight to show everything, the way a very narrow window
does."
  (let ((buffer (window-buffer window)))
    (max 0 (- (window-width window)
              (string-width (buffer-name buffer))
              (string-width (mode-name (buffer-major-mode buffer)))
              (minor-modes-width window)
              (string-width (waiting-status window))
              *modeline-other-columns*))))

(defun modeline-status (window)
  (let ((session (buffer-session (window-buffer window))))
    (if session
        (values (status-text session (modeline-budget window))
                (when (session-questions session) 'question-attribute))
        "")))

(defun on-kill-buffer (buffer)
  (let ((session (buffer-session buffer)))
    (when session
      (close-session session))))

(defun close-all-sessions ()
  "Some agents go on when their input closes, so do not leave before they end."
  (let ((sessions (open-sessions)))
    (dolist (session sessions)
      (setf (session-state session) :closed)
      (image-session-closed session))
    (stop-agents-now (running-agents))))

(add-hook *exit-editor-hook* 'close-all-sessions)

(defun match-choice (input choices)
  "The one of CHOICES that INPUT names: all of it, or a part that only one has."
  (or (find input choices :test #'string=)
      (find input choices :test #'string-equal)
      (let ((found (remove-if-not (lambda (choice) (search input choice :test #'char-equal))
                                  choices)))
        (when (and (string/= "" input) found (null (rest found)))
          (first found)))))

(defun complete-choice (input choices)
  "The CHOICES that contain INPUT, in any case. First those that start with it."
  (flet ((place (choice) (search input choice :test #'char-equal)))
    (or (stable-sort (remove-if-not #'place (copy-list choices)) #'<
                     :key (lambda (choice) (if (eql 0 (place choice)) 0 1)))
        ;; A copy, because this sorts its list in place and loses a part of it.
        (completion-strings input (copy-list choices)))))

(defun choose (prompt choices)
  "Let the user pick one of the strings CHOICES."
  (match-choice (prompt-for-string prompt
                                   :completion-function (lambda (input)
                                                          (complete-choice input choices))
                                   :test-function (lambda (input) (match-choice input choices))
                                   :history-symbol 'lem-acp)
                choices))

(defun installed-agents ()
  (remove-if-not (lambda (agent) (exist-program-p (second agent))) *agents*))

(defun project-root-p (directory)
  (or (lem-core/commands/project::directory-root-p directory)
      (lem-core/commands/project::file-root-p directory)
      ;; In a worktree of Git it is a file.
      (probe-file (merge-pathnames ".git" directory))))

(defun project-directory ()
  "The project of the current buffer, or its own folder if there is none.
Lem has FIND-ROOT, but without a project it gives a folder just below the home.
BUFFER-DIRECTORY is read with PARSE-NATIVE-NAMESTRING, never bare: a buffer
whose own directory has '[', '*' or '?' in it (M-x acp-cd can give one) would
otherwise have that read as a CL pathname wildcard, and every command that
calls this one would fail with a backtrace instead of finding the project."
  (let ((directory (uiop:ensure-directory-pathname (uiop:parse-native-namestring (buffer-directory)))))
    (uiop:native-namestring
     (loop :for parent := directory
             :then (uiop:pathname-parent-directory-pathname parent)
           :until (too-wide-p (uiop:native-namestring parent))
           :when (project-root-p parent)
             :return parent
           :finally (return directory)))))

(defun start-conversation (start &optional (directory (project-directory)))
  (let ((agents (installed-agents)))
    (if (null agents)
        (show-install-help)
        (let* ((name (choose-agent directory agents))
               (session (open-session name (rest (assoc name agents :test #'string=)) directory start)))
          (remember-agent directory name)
          (switch-to-window (pop-to-buffer (session-buffer session)))
          (acp-mode)
          (buffer-end (current-point))
          (maybe-show-key-hint session)))))

(define-command acp-return () ()
  "Send the message, press the button under the cursor, or open a file
reference under it."
  (let ((session (current-session)))
    (if (point< (current-point) (session-input-point session))
        (let ((button (lem/button:button-at (current-point))))
          (cond (button (lem/button:button-action button))
                ((open-reference-at session (current-point)))
                (t
                 ;; Reading, not writing: sending a half-written message would be a surprise.
                 (buffer-end (current-point)))))
        (let ((text (string-trim '(#\Space #\Newline #\Tab) (input-string session))))
          (cond ((and (session-questions session) (string/= "" text))
                 (editor-error "Answer the question first, with C-c C-a"))
                ((session-questions session)
                 (acp-answer))
                ((string/= "" text)
                 (send-prompt session text (shiftf (session-draft-blocks session) '()))
                 (lem/common/history:add-history (session-history session) text)
                 (set-input session "")
                 (forget-undo (session-buffer session))))))))

(define-command acp-beginning-of-line () ()
  "Go to the start of the line, or of the message on its first line."
  (let ((start (session-input-point (current-session))))
    (if (same-line-p (current-point) start)
        (move-point (current-point) start)
        (line-start (current-point)))))

(define-command acp-newline () ()
  "Add a line to the message."
  (insert-character (current-point) #\Newline))

(define-command acp-cancel () ()
  "Stop what the agent is doing. The conversation stays open."
  (cancel-turn (current-session)))

(define-command acp-answer () ()
  "Answer the oldest question of the agent with a number."
  (let* ((session (current-session))
         (question (or (first (session-questions session))
                       (editor-error "There is no question to answer")))
         (options (question-options question))
         (contents (question-contents question))
         (character (prompt-for-character
                     (format nil "~A~%~{~A~^  ~} "
                             (question-text question)
                             (loop :for option :in options
                                   :for number :from 1
                                   :collect (format nil "[~D] ~A" number (option-label option))))))
         (number (digit-char-p character)))
    (cond ((not (equal contents (question-contents question)))
           (message "The question changed. Read it again"))
          ((and number (<= 1 number (length options)))
           (answer session question (nth (1- number) options)))
          (t
           (message "Not answered")))))

(defun choose-entry (prompt entries id-key)
  "Let the user pick one of ENTRIES, JSON objects with a name, and return its ID-KEY."
  (let* ((names (mapcar (lambda (entry) (one-line (ref entry "name"))) entries))
         (labels (loop :for entry :in entries
                       :for name :in names
                       :collect (if (< 1 (count name names :test #'string=))
                                    (format nil "~A (~A)" name (ref entry id-key))
                                    name))))
    (ref (nth (position (choose prompt labels) labels :test #'string=) entries)
         id-key)))

(defun choose-value (session option)
  (let ((value (choose-entry (format nil "~A: " (one-line (ref option "name")))
                             (option-values option) "value")))
    ;; The model has its own method when there is no real config option for
    ;; it (CHANGE-MODEL decides which): every other setting always does.
    (if (equal "model" (ref option "category"))
        (change-model session value t)
        (change-option session (ref option "id") value t))))

(defun need-ready (session)
  (when (member (session-state session) '(:starting :closed))
    (editor-error "The conversation is ~(~A~)" (session-state session))))

(defun change-mode-by-id (session id)
  "Change SESSION's mode to ID through session/set_mode, for an agent with
only MODES, no \"mode\" config option. That method's own result confirms
nothing: NOTE-MODE must be told, or the status line keeps the old mode."
  (incf (session-settings-pending session))
  (set-mode (session-agent session) (session-id session) id
            (lambda (result)
              (declare (ignore result))
              (decf (session-settings-pending session))
              (setf (session-mode session) id
                    (session-chosen-mode session) id)
              (note-mode session))
            (lambda (code message data)
              (decf (session-settings-pending session))
              (funcall (on-error session "The change of mode") code message data))))

(define-command acp-set-mode () ()
  "Change the mode of the agent, for example to ask before every edit."
  (let* ((session (current-session))
         (option (option-of-category session "mode")))
    (need-ready session)
    (cond (option
           (choose-value session option))
          ((session-modes session)
           (change-mode-by-id session (choose-entry "Mode: " (session-modes session) "id")))
          (t
           (editor-error "~A has no modes" (session-name session))))))

(define-command acp-set-option () ()
  "Change a setting of the agent: the model, the effort and others that it offers."
  (let* ((session (current-session))
         (options (progn
                    (need-ready session)
                    (or (remove-if-not #'option-values
                                       (adjoin-model-option session (session-options session)))
                        (editor-error "~A has no settings to change here" (session-name session)))))
         (id (choose-entry "Setting: " options "id")))
    (choose-value session (find id options :key (lambda (option) (ref option "id"))
                                           :test #'equal))))

(define-command acp-insert-command () ()
  "Insert one of the slash commands of the agent."
  (let* ((session (current-session))
         (commands (or (session-commands session)
                       (editor-error "~A has no commands" (session-name session))))
         (name (choose "Command: /" (mapcar (lambda (command) (ref command "name")) commands))))
    (set-input session (format nil "/~A ~A" name (input-string session)))))

(defun move-in-history (session function)
  (let ((history (session-history session)))
    (lem/common/history:backup-edit-string history (input-string session))
    (multiple-value-bind (text foundp) (funcall function history)
      (if foundp
          (set-input session text)
          (when (eq function #'lem/common/history:next-history)
            (multiple-value-bind (text foundp)
                (lem/common/history:restore-edit-string history)
              (when foundp
                (set-input session text))))))))

(define-command acp-previous-input () ()
  (move-in-history (current-session) #'lem/common/history:previous-history))

(define-command acp-next-input () ()
  (move-in-history (current-session) #'lem/common/history:next-history))

(defun open-sessions ()
  (loop :for buffer :in (buffer-list)
        :for session := (buffer-session buffer)
        :when (and session (session-open-p session))
        :collect session))

(defun region-block (session buffer start end)
  "The text between START and END as a content block the agent accepts."
  (let ((text (points-to-string start end))
        (uri (if (buffer-filename buffer)
                 (format nil "file://~A#L~D-L~D"
                         (uiop:native-namestring (buffer-filename buffer))
                         (line-number-at-point start)
                         ;; A whole line ends at the start of the next one.
                         (if (and (start-line-p end) (point< start end))
                             (1- (line-number-at-point end))
                             (line-number-at-point end)))
                 (format nil "buffer:~A" (buffer-name buffer)))))
    (if (session-embedded-context-p session)
        (object "type" "resource" "resource" (object "uri" uri "text" text))
        (object "type" "text" "text" (format nil "~A~%```~%~A~%```" uri text)))))

(defun choose-session ()
  "The conversation of the current project, or one that the user picks."
  (let* ((sessions (or (open-sessions)
                       (editor-error "There is no conversation. Start one with M-x acp")))
         (directory (project-directory))
         (here (remove directory sessions :key #'session-directory :test-not #'equal)))
    (flet ((label (session)
             (format nil "~A  ~A" (buffer-name (session-buffer session))
                     (session-directory session))))
      (cond ((null (rest sessions)) (first sessions))
            ((and here (null (rest here))) (first here))
            (t
             (let ((name (choose "Conversation: " (mapcar #'label sessions))))
               (find name sessions :key #'label :test #'equal)))))))

(define-command acp-send-region (start end) (:region)
  "Ask the agent about the selected text."
  (let* ((session (choose-session))
         (block (region-block session (current-buffer) start end))
         (text (string-trim " " (prompt-for-string
                                 (format nil "Ask ~A about this text: " (session-name session))))))
    (when (string= "" text)
      (editor-error "Nothing was sent"))
    (send-prompt session text (list block))
    (pop-to-buffer (session-buffer session))))

(define-command acp-show-log () ()
  "Show what the agent wrote to its error output."
  (let* ((session (current-session))
         (buffer (make-buffer (format nil "*acp log: ~A*" (session-name session))
                              :enable-undo-p nil)))
    (erase-buffer buffer)
    (insert-string (buffer-end-point buffer)
                   (format nil "~{~A~%~}" (agent-log (session-agent session))))
    (pop-to-buffer buffer)))

(define-command acp-toggle-tool () ()
  "Open or close the tool call under the cursor."
  (current-session) ; signals if this is not a conversation
  (toggle-tool-at-point (current-point)))

(define-command acp-toggle-tools () ()
  "Open or close every tool call in the conversation."
  (toggle-all-tools (current-session)))

(define-command acp-quit () ()
  "End the conversation. Its text stays in the buffer."
  (end-session (current-session) "You ended the conversation."))
