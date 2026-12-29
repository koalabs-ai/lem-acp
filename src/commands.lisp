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
(define-key *acp-mode-keymap* "M-p" 'acp-previous-input)
(define-key *acp-mode-keymap* "M-n" 'acp-next-input)
(define-key *acp-mode-keymap* "C-c C-c" 'acp-cancel)
(define-key *acp-mode-keymap* "C-c C-a" 'acp-answer)
(define-key *acp-mode-keymap* "C-c C-o" 'acp-set-mode)
(define-key *acp-mode-keymap* "C-c /" 'acp-insert-command)
(define-key *acp-mode-keymap* "C-c C-l" 'acp-show-log)
(define-key *acp-mode-keymap* "C-c C-q" 'acp-quit)

(defun modeline-status (window)
  (let ((session (buffer-session (window-buffer window))))
    (if session
        (values (status-text session)
                (when (session-questions session) 'question-attribute))
        "")))

(defun on-kill-buffer (buffer)
  (let ((session (buffer-session buffer)))
    (when session
      (close-session session))))

(defun close-all-sessions ()
  (dolist (buffer (buffer-list))
    (on-kill-buffer buffer)))

(add-hook *exit-editor-hook* 'close-all-sessions)

(defun choose (prompt choices)
  "Let the user pick one of the strings CHOICES."
  (prompt-for-string prompt
                     :completion-function (lambda (input) (completion-strings input choices))
                     :test-function (lambda (input) (member input choices :test #'string=))
                     :history-symbol 'lem-acp))

(defun installed-agents ()
  (remove-if-not (lambda (agent) (exist-program-p (second agent))) *agents*))

(defun project-directory ()
  (let ((directory (buffer-directory)))
    (uiop:native-namestring
     (or (lem-core/commands/project:find-root directory) directory))))

(define-command acp () ()
  "Start a conversation with a coding agent about the current project."
  (let* ((directory (project-directory))
         (agents (or (installed-agents)
                     (editor-error "No agent is installed. See lem-acp:*agents*")))
         (name (if (rest agents)
                   (choose "Agent: " (mapcar #'first agents))
                   (first (first agents))))
         (session (open-session name (rest (assoc name agents :test #'string=)) directory)))
    (switch-to-window (pop-to-buffer (session-buffer session)))
    (acp-mode)
    (buffer-end (current-point))))

(define-command acp-return () ()
  "Send the message, or press the button under the cursor."
  (let* ((session (current-session))
         (button (when (point< (current-point) (session-input-point session))
                   (lem/button:button-at (current-point)))))
    (if button
        (lem/button:button-action button)
        (let ((text (string-trim '(#\Space #\Newline #\Tab) (input-string session))))
          (cond ((string/= "" text)
                 (send-prompt session text)
                 (lem/common/history:add-history (session-history session) text)
                 (set-input session ""))
                ((session-questions session)
                 (acp-answer)))))))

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
         (character (prompt-for-character
                     (format nil "~{~A~^  ~} "
                             (loop :for option :in options
                                   :for number :from 1
                                   :collect (format nil "[~D] ~A" number (option-label option))))))
         (number (digit-char-p character)))
    (if (and number (<= 1 number (length options)))
        (answer session question (nth (1- number) options))
        (message "Not answered"))))

(define-command acp-set-mode () ()
  "Change the mode of the agent, for example to ask before every edit."
  (let* ((session (current-session))
         (modes (or (session-modes session)
                    (editor-error "~A has no modes" (session-name session))))
         (name (choose "Mode: " (mapcar (lambda (mode) (ref mode "name")) modes)))
         (id (ref (find name modes :key (lambda (mode) (ref mode "name")) :test #'equal) "id")))
    (set-mode (session-agent session) (session-id session) id
              (lambda (result)
                (declare (ignore result))
                (setf (session-mode session) id))
              (on-error session "The change of mode"))))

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
                         (line-number-at-point end))
                 (format nil "buffer:~A" (buffer-name buffer)))))
    (if (session-embedded-context-p session)
        (object "type" "resource" "resource" (object "uri" uri "text" text))
        (object "type" "text" "text" (format nil "~A~%```~%~A~%```" uri text)))))

(define-command acp-send-region (start end) (:region)
  "Ask the agent about the selected text."
  (let* ((buffer (current-buffer))
         (sessions (or (open-sessions)
                       (editor-error "There is no conversation. Start one with M-x acp")))
         (session (if (rest sessions)
                      (let ((name (choose "Conversation: "
                                          (mapcar (lambda (session)
                                                    (buffer-name (session-buffer session)))
                                                  sessions))))
                        (buffer-session (get-buffer name)))
                      (first sessions)))
         (block (region-block session buffer start end))
         (text (prompt-for-string "About this text: ")))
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

(define-command acp-quit () ()
  "End the conversation. Its text stays in the buffer."
  (let ((session (current-session)))
    (when (session-open-p session)
      (cancel-questions session)
      (add-note session "You ended the conversation.")
      (close-session session))))
