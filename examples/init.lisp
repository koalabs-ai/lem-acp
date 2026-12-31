;;;; An example of ~/.config/lem/init.lisp with lem-acp.
;;;; Copy what you like: everything after the installation is optional.

(in-package :lem-user)

;;; Install: use ONE of these two.

;; Lem 2.3.0, after: git clone https://github.com/koalabs-ai/lem-acp ~/.config/lem/lem-acp
(asdf:load-asd (merge-pathnames "lem-acp/lem-acp.asd" (lem-home)))
(asdf:load-system :lem-acp)

;; The development version of Lem downloads it by itself:
;; (lem-extension-manager:lem-use-package "lem-acp"
;;   :source (:type :git :url "https://github.com/koalabs-ai/lem-acp"))

;;; Keys. lem-acp does not take any key outside its own buffers.

(define-key *global-keymap* "C-c a" 'lem-acp:acp)
(define-key *global-keymap* "C-c r" 'lem-acp:acp-send-region)
(define-key *global-keymap* "C-c o" 'lem-acp:acp-resume)

;; More commands, without keys unless you give them one:
;; (define-key *global-keymap* "C-c n" 'lem-acp:acp-new)
;; (define-key *global-keymap* "C-c l" 'lem-acp:acp-list)
;; (define-key *global-keymap* "C-c w" 'lem-acp:acp-next-waiting)
;; (define-key *global-keymap* "C-c b" 'lem-acp:acp-send-buffer)
;; (define-key *global-keymap* "C-c f" 'lem-acp:acp-send-defun)
;; (define-key *global-keymap* "C-c e" 'lem-acp:acp-send-error)
;; (define-key *global-keymap* "C-c v" 'lem-acp:acp-review)
;; (define-key *global-keymap* "C-c d" 'lem-acp:acp-doctor)

;; Enter makes a new line and C-c Return sends, if you write long messages:
;; (define-key lem-acp:*acp-mode-keymap* "Return" 'lem-acp:acp-newline)
;; (define-key lem-acp:*acp-mode-keymap* "C-c Return" 'lem-acp:acp-return)

;;; Agents: (name program argument...). Only the installed ones are offered.

;; One more agent:
(push '("my-agent" "my-agent-program" "--acp") lem-acp:*agents*)

;; The same agent with other settings, through a variable of its environment:
(push '("claude (work)" "env" "CLAUDE_CONFIG_DIR=/home/me/.claude-work" "claude-agent-acp")
      lem-acp:*agents*)

;; With a single agent in the list, M-x acp starts it without asking:
;; (setf lem-acp:*agents* '(("opencode" "opencode" "acp")))

;; Settings for new conversations, with the names that each agent uses:
;; (setf lem-acp:*options* '(("opencode" ("mode" . "plan"))))

;;; What the chat shows

(setf lem-acp:*tool-lines* 12)   ; lines of a running or failed tool call before the rest is folded
(setf lem-acp:*diff-context* 3)  ; unchanged lines around a change

;; The answers as plain text, and no marks in the files that an agent changes:
;; (setf lem-acp:*render-markdown* nil)
;; (setf lem-acp:*review-edits* nil)

;; How long M-x acp-doctor waits for each agent, in milliseconds:
;; (setf lem-acp:*doctor-timeout* 15000)

;;; Tools onto the running Lisp, off by default. The agent can look up symbols
;;; without a question, and asks before it runs code. After a yes, that code runs
;;; inside your editor and can do everything that you can. Needs sbcl on PATH.

;; (setf lem-acp:*image-tools* t)
;; (setf lem-acp:*evaluation-timeout* 30)  ; seconds, for evaluate and macroexpand
;; (setf lem-acp:*test-timeout* 180)       ; seconds, for a system's tests

;;; Names that ask before the agent writes them through the editor, or before @ and the send commands send them

(push ".env" lem-acp:*protected-names*)
