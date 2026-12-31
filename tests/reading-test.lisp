(uiop:define-package :lem-acp/tests/reading-test
  (:use :cl :rove :lem-acp :lem-acp/client :lem-acp/tests/chat-test))
(in-package :lem-acp/tests/reading-test)

;;; Helpers

(defun press (session command)
  (setf (lem:current-buffer) (lem-acp::session-buffer session))
  (funcall command))

(defun goto (session point)
  (setf (lem:current-buffer) (lem-acp::session-buffer session))
  (lem:move-point (lem:buffer-point (lem-acp::session-buffer session)) point))

(defun item-kinds (session)
  (map 'list #'lem-acp::ritem-kind (lem-acp::session-items session)))

(defun at-offset (session offset)
  "A point at OFFSET characters from the start of SESSION's buffer."
  (let ((point (lem:copy-point (lem:buffer-start-point (lem-acp::session-buffer session))
                               :temporary)))
    (lem:character-offset point offset)
    point))

(defun at-text (session needle)
  "A point right at the start of NEEDLE, which must be in the buffer once."
  (at-offset session (or (search needle (text session))
                        (error "~S is not in the buffer" needle))))

(defun goto-text (session needle)
  (goto session (at-text session needle)))

(defun killed-text ()
  (lem/common/killring:peek-killring-item (lem:current-killring) 0))

(defun attribute-at (session offset)
  (lem:ensure-attribute (lem:text-property-at (at-offset session offset) :attribute) nil))

(defun with-bare-session (function)
  "A session with no agent, for feeding notifications straight to ON-NOTIFICATION."
  (lem-fake-interface:with-fake-interface ()
    (lem/common/timer:with-timer-manager (make-instance 'lem-core::lem-timer-manager)
      (let* ((buffer (lem:make-buffer (lem:unique-buffer-name "*reading-fuzz*") :enable-undo-p nil))
             (session (make-instance 'lem-acp::session :name "fuzz" :directory "/tmp/"
                                     :buffer buffer :start (constantly nil))))
        (lem-acp::set-up-buffer session)
        (unwind-protect (funcall function session)
          (lem:delete-buffer buffer))))))

(defun feed-chunks (session chunks)
  (dolist (chunk chunks)
    (lem-acp::on-notification
     session "session/update"
     (object "update" (object "sessionUpdate" "agent_message_chunk"
                              "content" (object "type" "text" "text" chunk))))))

(defun tool-notification (session id title)
  (lem-acp::on-notification
   session "session/update"
   (object "update" (object "sessionUpdate" "tool_call" "toolCallId" id
                            "title" title "kind" "execute" "status" "completed"))))

;;; Items are marks, not patterns read from the text

(deftest items-are-drawn-in-order
  (with-session (session)
    (say session "hello")
    (ok (equal '(:user :answer) (item-kinds session)))
    (say session "hello")
    (ok (equal '(:user :answer :user :answer) (item-kinds session)))))

(deftest an-answer-that-looks-like-a-prompt-is-still-an-answer
  (with-session (session)
    (say session "echo > fake prompt")
    (ok (equal '(:user :answer) (item-kinds session)))
    (ok (eq :answer (lem-acp::ritem-kind (aref (lem-acp::session-items session) 1))))))

(deftest a-quote-line-in-an-answer-is-not-a-user-message
  (with-session (session)
    (say session "quote")
    (ok (equal '(:user :answer) (item-kinds session)))
    (press session 'lem-acp:acp-first-item)
    (ok (signals (press session 'lem-acp:acp-next-user-message) 'lem:editor-error))))

(deftest a-tool-call-a-question-and-a-plan-are-items-too
  (with-session (session)
    (say session "tool")
    (ok (equal '(:user :tool :answer) (item-kinds session))))
  (with-session (session)
    (lem-acp::send-prompt session "permission")
    (run-events (asked-p session))
    (ok (member :question (item-kinds session)))
    (answer-with session "Reject")
    (run-events (state-p session :ready)))
  (with-session (session)
    (say session "plan")
    (ok (member :plan (item-kinds session)))))

;;; Moving between items

(deftest next-and-previous-item
  (with-session (session)
    (say session "one")
    (say session "two")
    (goto session (lem:buffer-start-point (lem-acp::session-buffer session)))
    (press session 'lem-acp:acp-next-item)
    (ok (lem-acp::item-at-point session (lem:current-point)))
    (ok (eq :user (lem-acp::ritem-kind (lem-acp::item-at-point session (lem:current-point)))))
    (press session 'lem-acp:acp-next-item)
    (ok (eq :answer (lem-acp::ritem-kind (lem-acp::item-at-point session (lem:current-point)))))
    (press session 'lem-acp:acp-previous-item)
    (ok (eq :user (lem-acp::ritem-kind (lem-acp::item-at-point session (lem:current-point)))))
    (ok (signals (press session 'lem-acp:acp-previous-item) 'lem:editor-error))))

(deftest previous-item-leaves-a-tool-call-even-from-its-own-end
  (with-bare-session
   (lambda (session)
     (feed-chunks session (list "first answer"))
     (lem-acp::finish-markdown-stream session)
     (tool-notification session "u1" "Running")
     (let ((tool-item (aref (lem-acp::session-items session)
                            (1- (length (lem-acp::session-items session))))))
       ;; As an update's own redraw can leave it: at the tool call's own end,
       ;; not its start.
       (goto session (lem-acp::ritem-end tool-item))
       (press session 'lem-acp:acp-previous-item)
       (ok (not (eq tool-item (lem-acp::item-at-point session (lem:current-point)))))
       (ok (eq :answer (lem-acp::ritem-kind (lem-acp::item-at-point session (lem:current-point)))))))))

(deftest first-and-last-item
  (with-session (session)
    (say session "one")
    (say session "two")
    (press session 'lem-acp:acp-first-item)
    (ok (eq :user (lem-acp::ritem-kind (lem-acp::item-at-point session (lem:current-point)))))
    (ok (search "one" (lem:line-string (lem:current-point))))
    (press session 'lem-acp:acp-last-item)
    (ok (eq :answer (lem-acp::ritem-kind (lem-acp::item-at-point session (lem:current-point)))))))

(deftest next-and-previous-user-message
  (with-session (session)
    (say session "alpha")
    (say session "beta")
    (press session 'lem-acp:acp-first-item)
    (press session 'lem-acp:acp-next-user-message)
    (ok (search "beta" (lem:line-string (lem:current-point))))
    (ok (signals (press session 'lem-acp:acp-next-user-message) 'lem:editor-error))
    (press session 'lem-acp:acp-previous-user-message)
    (ok (search "alpha" (lem:line-string (lem:current-point))))))

(deftest next-and-previous-waiting-question
  (with-session (session)
    (lem-acp::send-prompt session "permission")
    (run-events (asked-p session))
    (press session 'lem-acp:acp-first-item)
    (press session 'lem-acp:acp-next-waiting-question)
    (ok (eq :question (lem-acp::ritem-kind (lem-acp::item-at-point session (lem:current-point)))))
    (answer-with session "Reject")
    (run-events (state-p session :ready))
    (press session 'lem-acp:acp-first-item)
    (ok (signals (press session 'lem-acp:acp-next-waiting-question) 'lem:editor-error))))

;;; Folding

(deftest folding-a-long-answer-keeps-every-character
  (with-session (session)
    (say session "long")
    (let ((whole (text session)))
      (goto-text session "line 0 of")
      (press session 'lem-acp:acp-toggle-item-fold)
      (ok (not (search "line 5 of" (text session))))
      (ok (search "(5 more lines)" (text session)))
      ;; C-c C-f again, from wherever folding itself left the cursor: no re-locating.
      (press session 'lem-acp:acp-toggle-item-fold)
      (ok (string= whole (text session))))))

(deftest a-short-item-does-not-fold
  (with-session (session)
    (say session "hi")
    (goto-text session "> hi")
    (ok (signals (press session 'lem-acp:acp-toggle-item-fold) 'lem:editor-error))))

(deftest a-waiting-permission-question-never-folds
  (with-session (session)
    (lem-acp::send-prompt session "permission")
    (run-events (asked-p session))
    (goto-text session "Allow this")
    (ok (signals (press session 'lem-acp:acp-toggle-item-fold) 'lem:editor-error))
    (answer-with session "Reject")
    (run-events (state-p session :ready))))

(deftest an-answered-question-does-not-fold-either
  (with-session (session)
    (lem-acp::send-prompt session "permission")
    (run-events (asked-p session))
    (answer-with session "Reject")
    (run-events (state-p session :ready))
    (goto-text session "Allow this")
    (ok (signals (press session 'lem-acp:acp-toggle-item-fold) 'lem:editor-error))))

(deftest a-finished-tool-call-folds-the-old-way
  (with-session (session)
    (say session "tool")
    (ok (search "[done] Edit a.txt" (text session)))
    (ok (not (search "TWO" (text session))))
    (goto-text session "[done] Edit a.txt")
    (press session 'lem-acp:acp-toggle-item-fold)
    (ok (search "TWO" (text session)))
    ;; C-c C-f again, from wherever folding left the cursor: no re-locating.
    (press session 'lem-acp:acp-toggle-item-fold)
    (ok (not (search "TWO" (text session))))))

(deftest a-running-tool-call-cannot-fold
  (with-session (session)
    (lem-acp::send-prompt session "permission")
    (run-events (asked-p session))
    (goto-text session "List files")
    (ok (signals (press session 'lem-acp:acp-toggle-item-fold) 'lem:editor-error))
    (answer-with session "Reject")
    (run-events (state-p session :ready))))

(deftest folding-every-thought
  (with-session (session)
    (say session "thought")
    (ok (search "line three" (text session)))
    (press session 'lem-acp:acp-fold-thoughts)
    (ok (not (search "line three" (text session))))
    (ok (search "line one" (text session)))
    (goto-text session "line one")
    (press session 'lem-acp:acp-toggle-item-fold)
    (ok (search "line three" (text session)))))

(deftest folding-the-tool-calls-of-a-turn-into-one-line
  (with-session (session)
    (say session "two-tools")
    (ok (search "First" (text session)))
    (ok (search "Second" (text session)))
    (goto-text session "First")
    (press session 'lem-acp:acp-fold-tool-calls)
    (ok (search "[2 tool calls]" (text session)))
    (ok (not (search "First" (text session))))
    (ok (not (search "Second" (text session))))
    (press session 'lem-acp:acp-toggle-item-fold) ; unfold, from where folding left the cursor
    (ok (search "First" (text session)))
    (ok (search "Second" (text session)))
    (ok (not (search "[2 tool calls]" (text session))))))

(deftest unfolding-a-group-keeps-each-tools-own-open-state-and-output
  (with-session (session)
    (say session "two-tools-with-diffs")
    (goto-text session "First")
    (press session 'lem-acp:acp-toggle-item-fold) ; open "First" fully: shows "ONE"
    (ok (search "ONE" (text session)))
    (goto-text session "First")
    (press session 'lem-acp:acp-fold-tool-calls)
    (ok (search "[2 tool calls]" (text session)))
    (ok (not (search "ONE" (text session))))
    (press session 'lem-acp:acp-toggle-item-fold) ; unfold the group
    (ok (search "ONE" (text session))) ; First's own open state and output survived
    (ok (not (search "TWO" (text session)))))) ; Second was never opened, and still is not

(deftest a-note-between-tool-calls-splits-the-run-and-is-kept
  (with-bare-session
   (lambda (session)
     (tool-notification session "a" "First")
     (lem-acp::add-note session "NOTE KEEP ME")
     (tool-notification session "b" "Second")
     (ok (= 2 (length (lem-acp::tool-runs-of-turn session (lem-acp::session-turn session)))))
     (goto-text session "First")
     (press session 'lem-acp:acp-fold-tool-calls)
     (ok (search "NOTE KEEP ME" (text session)))
     (ok (search "First" (text session)))
     (ok (search "Second" (text session))))))

(deftest fold-tool-calls-does-not-cross-text-between-tools
  (with-session (session)
    (say session "tool-text-tool")
    (ok (= 2 (length (lem-acp::tool-runs-of-turn session (lem-acp::session-turn session)))))
    (goto-text session "First")
    (press session 'lem-acp:acp-fold-tool-calls)
    (ok (search "in between" (text session)))
    (ok (search "First" (text session)))
    (ok (search "Second" (text session)))))

(deftest fold-tool-calls-does-not-cross-a-question
  (with-session (session)
    (lem-acp::send-prompt session "tool-question-tool")
    (run-events (asked-p session))
    (answer-with session "Allow once")
    (run-events (state-p session :ready))
    (ok (search "Risky" (text session)))
    (let* ((items (coerce (lem-acp::session-items session) 'list))
           (question-index (position :question items :key #'lem-acp::ritem-kind))
           (runs (lem-acp::tool-runs-of-turn session (lem-acp::session-turn session))))
      (ok (notany (lambda (run)
                   (and (some (lambda (i) (< (position i items) question-index)) run)
                        (some (lambda (i) (> (position i items) question-index)) run)))
                 runs))
      (goto-text session "First")
      (press session 'lem-acp:acp-fold-tool-calls)
      (ok (search "Risky" (text session))))))

(deftest unfold-everything-opens-tools-and-folded-items
  (with-session (session)
    (say session "tool")
    (say session "long")
    (goto-text session "line 0 of")
    (press session 'lem-acp:acp-toggle-item-fold)
    (ok (not (search "line 5 of" (text session))))
    (press session 'lem-acp:acp-unfold-everything)
    (ok (search "TWO" (text session)))
    (ok (search "line 5 of" (text session)))))

(deftest unfold-everything-opens-a-groups-own-output-at-once
  (with-session (session)
    (say session "two-tools-with-diffs")
    (goto-text session "First")
    (press session 'lem-acp:acp-fold-tool-calls)
    (ok (search "[2 tool calls]" (text session)))
    (press session 'lem-acp:acp-unfold-everything) ; one press is enough
    (ok (search "ONE" (text session)))
    (ok (search "TWO" (text session)))))

(deftest fold-and-unfold-everything-restores-text-and-buttons
  (with-session (session)
    (say session "markdown")
    (say session "long")
    (let* ((whole (text session))
           (bracket-offset (search "[link]" whole))
           (name-offset (1+ bracket-offset)) ; inside the visible text, "link"
           (bracket-attribute (attribute-at session bracket-offset))
           (name-attribute (attribute-at session name-offset)))
      (goto-text session "# Heading")
      (press session 'lem-acp:acp-toggle-item-fold)
      (goto-text session "line 0 of")
      (press session 'lem-acp:acp-toggle-item-fold)
      (ok (not (string= whole (text session)))) ; sanity: folding did change the buffer
      (press session 'lem-acp:acp-unfold-everything)
      (ok (string= whole (text session)))
      (goto-text session "[link]")
      (ok (lem/button:button-at (lem:current-point)))
      ;; The brackets stay dimmed, the visible text keeps the link's own
      ;; colour: a fold/unfold round trip must not flatten both to one.
      (ok (eq bracket-attribute (attribute-at session bracket-offset)))
      (ok (eq name-attribute (attribute-at session name-offset)))
      (ok (not (eq bracket-attribute name-attribute))))))

(deftest a-link-is-still-a-button-after-folding-and-unfolding
  (with-session (session)
    (say session "markdown")
    (goto-text session "[link]")
    (ok (lem/button:button-at (lem:current-point)))
    (press session 'lem-acp:acp-toggle-item-fold)
    (ok (not (search "[link]" (text session))))
    (press session 'lem-acp:acp-toggle-item-fold) ; unfold, from where folding left the cursor
    (goto-text session "[link]")
    (ok (lem/button:button-at (lem:current-point)))))

(deftest toggle-all-tools-and-a-late-update-do-not-corrupt-a-folded-group
  (with-session (session)
    (say session "two-tools")
    (goto-text session "First")
    (press session 'lem-acp:acp-fold-tool-calls)
    (press session 'lem-acp:acp-toggle-tools) ; C-c C-e
    (ok (search "[2 tool calls]" (text session)))
    (ok (not (search "[done] First[done]" (text session))))
    (lem-acp::on-notification
     session "session/update"
     (object "update" (object "sessionUpdate" "tool_call_update" "toolCallId" "g1"
                              "status" "completed" "content"
                              (list (object "type" "content" "content"
                                            (object "type" "text" "text" "late"))))))
    (ok (search "[2 tool calls]" (text session)))
    (ok (not (search "[done] First" (text session))))))

;;; A question never joins a tool-call group, even when it comes with its own
;;; tool call right next to others (checked white-box).

(deftest a-question-is-never-part-of-a-tool-run
  (with-session (session)
    (lem-acp::send-prompt session "tool-question-tool")
    (run-events (asked-p session))
    (answer-with session "Allow once")
    (run-events (state-p session :ready))
    (dolist (run (lem-acp::tool-runs-of-turn session (lem-acp::session-turn session)))
      (dolist (item run) (ok (eq :tool (lem-acp::ritem-kind item)))))))

;;; Still arriving: cannot fold, and the mark is not misled

(deftest an-item-still-arriving-does-not-fold
  (with-session (session)
    (lem-acp::send-prompt session "slow")
    (run-events (lambda () (shows-p session "working")))
    (let ((item (aref (lem-acp::session-items session) (1- (length (lem-acp::session-items session))))))
      (ok (null (lem-acp::ritem-end item)))
      (goto session (lem-acp::ritem-start item))
      (ok (signals (press session 'lem-acp:acp-toggle-item-fold) 'lem:editor-error)))
    (lem-acp::cancel-turn session)
    (run-events (state-p session :ready))))

(deftest late-text-after-the-turn-ends-still-belongs-to-an-item
  (with-bare-session
   (lambda (session)
     (feed-chunks session (list "first answer"))
     (lem-acp::finish-markdown-stream session) ; the turn ends: close whatever was open
     (feed-chunks session (list "late text, same key, nothing open"))
     (lem-acp::finish-markdown-stream session)
     (ok (equal '(:answer :answer) (map 'list #'lem-acp::ritem-kind (lem-acp::session-items session))))
     (goto-text session "late text")
     (ok (eq :answer (lem-acp::ritem-kind (lem-acp::item-at-point session (lem:current-point)))))
     (press session 'lem-acp:acp-copy-item)
     (ok (string= "late text, same key, nothing open" (killed-text))))))

;;; An answer that ends in a blank line, folded before a tool call after it
;;; updates, must never be lost.

(defun never-folded-answer-then-tool-text (trailing-newlines)
  "The whole buffer text after a two-line answer ending in TRAILING-NEWLINES
more newlines, a tool call, and one update to it, never folding anything."
  (with-bare-session
   (lambda (session)
     (feed-chunks session (list (format nil "I will run it~%right now~A"
                                        (make-string trailing-newlines :initial-element #\Newline))))
     (lem-acp::finish-markdown-stream session)
     (tool-notification session "r1" "Run it")
     (lem-acp::on-notification
      session "session/update"
      (object "update" (object "sessionUpdate" "tool_call_update" "toolCallId" "r1"
                               "status" "completed")))
     (text session))))

(deftest folding-an-answer-before-a-tool-call-never-loses-it
  (dolist (trailing '(0 1 2))
    (let ((canonical (never-folded-answer-then-tool-text trailing)))
      (with-bare-session
       (lambda (session)
         (feed-chunks session (list (format nil "I will run it~%right now~A"
                                            (make-string trailing :initial-element #\Newline))))
         (lem-acp::finish-markdown-stream session)
         (tool-notification session "r1" "Run it")
         (goto-text session "I will run it")
         (press session 'lem-acp:acp-toggle-item-fold) ; fold the answer
         (ok (search "I will run it" (text session)))
         ;; A late update to the tool call while the answer stays folded.
         (lem-acp::on-notification
          session "session/update"
          (object "update" (object "sessionUpdate" "tool_call_update" "toolCallId" "r1"
                                   "status" "completed")))
         (ok (search "I will run it" (text session))) ; still there, not deleted
         (press session 'lem-acp:acp-unfold-everything)
         (ok (string= canonical (text session))))))))

(deftest an-empty-chunk-does-not-hide-the-next-item
  (with-bare-session
   (lambda (session)
     (feed-chunks session (list "")) ; nothing real: the item this opens has no length
     (lem-acp::finish-markdown-stream session)
     (feed-chunks session (list "real text"))
     (lem-acp::finish-markdown-stream session)
     (ok (equal '(:answer) (map 'list #'lem-acp::ritem-kind (lem-acp::session-items session))))
     (goto-text session "real text")
     (press session 'lem-acp:acp-copy-item)
     (ok (string= "real text" (killed-text))))))

(deftest folding-an-answer-before-a-waiting-question-is-not-lost
  (with-session (session)
    (lem-acp::send-prompt session "text-then-permission")
    (run-events (asked-p session))
    (goto-text session "I will check")
    (press session 'lem-acp:acp-toggle-item-fold)
    (ok (search "Check" (text session))) ; the question's own title is intact
    (ok (search "Allow once" (text session)))
    (press session 'lem-acp:acp-toggle-item-fold) ; unfold, from where folding left the cursor
    (ok (search "I will check" (text session)))
    (answer-with session "Allow once")
    (run-events (state-p session :ready))))

;;; Copying

(deftest copying-the-item-under-the-cursor
  (with-session (session)
    (say session "hi")
    (goto-text session "> hi")
    (press session 'lem-acp:acp-copy-item)
    (ok (string= "> hi" (killed-text)))
    (goto-text session "echo: hi")
    (press session 'lem-acp:acp-copy-item)
    (ok (string= "echo: hi" (killed-text)))))

(deftest copying-a-question-includes-its-options-and-answer
  (with-session (session)
    (lem-acp::send-prompt session "permission")
    (run-events (asked-p session))
    (goto-text session "Allow this")
    (press session 'lem-acp:acp-copy-item)
    (ok (search "Allow once" (killed-text)))
    (answer-with session "Reject")
    (run-events (state-p session :ready))
    (goto-text session "Allow this")
    (press session 'lem-acp:acp-copy-item)
    (ok (search "-> Reject" (killed-text)))))

(deftest copying-a-tool-call-says-done-like-the-screen-does
  (with-session (session)
    (say session "tool")
    (goto-text session "[done] Edit a.txt")
    (press session 'lem-acp:acp-copy-item)
    (ok (search "[done]" (killed-text)))
    (ok (not (search "[completed]" (killed-text))))))

(deftest copying-a-code-block-leaves-the-fences-out
  (with-session (session)
    (say session "markdown")
    (goto-text session "return 1")
    (press session 'lem-acp:acp-copy-item)
    (ok (string= (format nil "def f():~%    return 1~%") (killed-text)))))

(deftest copying-a-later-item-after-an-unclosed-fence
  (with-bare-session
   (lambda (session)
     (feed-chunks session (list (format nil "```python~%orphan code")))
     (lem-acp::finish-markdown-stream session)
     (feed-chunks session (list "short reply"))
     (lem-acp::finish-markdown-stream session)
     (goto-text session "short reply")
     (press session 'lem-acp:acp-copy-item)
     (ok (string= "short reply" (killed-text)))
     ;; With a draft typed afterward, it is still not part of the item.
     (lem-acp::set-input session "a draft in progress")
     (goto-text session "short reply")
     (press session 'lem-acp:acp-copy-item)
     (ok (string= "short reply" (killed-text))))))

(deftest copying-a-region-gives-the-whole-text-of-a-folded-item
  (with-session (session)
    (say session "long")
    (goto-text session "line 0 of")
    (press session 'lem-acp:acp-toggle-item-fold)
    (ok (not (search "line 5 of" (text session))))
    (let ((start (lem:buffer-start-point (lem-acp::session-buffer session)))
          (end (lem-acp::session-input-point session)))
      (multiple-value-bind (region-text count) (lem-acp::region-text session start end)
        (ok (plusp count))
        (ok (search "line 5 of the long answer" region-text))))))

(deftest acp-copy-region-command-expands-a-folded-item
  (with-session (session)
    (say session "long")
    (goto-text session "line 0 of")
    (press session 'lem-acp:acp-toggle-item-fold)
    (ok (not (search "line 5 of" (text session))))
    ;; DEFINE-COMMAND's (:region) resolution only applies through Lem's own
    ;; command dispatch (M-x, a key): called directly, START and END are
    ;; ordinary arguments, which is all this is testing.
    (setf (lem:current-buffer) (lem-acp::session-buffer session))
    (lem-acp:acp-copy-region (lem:buffer-start-point (lem-acp::session-buffer session))
                             (lem-acp::session-input-point session))
    (ok (search "line 5 of the long answer" (killed-text)))))

(deftest copying-a-region-over-a-group-of-tool-calls-gives-every-call
  (with-session (session)
    (say session "two-tools")
    (goto-text session "First")
    (press session 'lem-acp:acp-fold-tool-calls)
    (ok (search "[2 tool calls]" (text session)))
    (multiple-value-bind (region-text count)
        (lem-acp::region-text session (lem:buffer-start-point (lem-acp::session-buffer session))
                              (lem-acp::session-input-point session))
      (ok (plusp count))
      (ok (search "First" region-text))
      (ok (search "Second" region-text)))))

(deftest acp-copy-region-cancels-the-mark-afterward
  (with-session (session)
    (say session "hi")
    (setf (lem:current-buffer) (lem-acp::session-buffer session))
    (setf (lem/buffer/internal::buffer-mark (lem-acp::session-buffer session))
          (lem:buffer-start-point (lem-acp::session-buffer session)))
    (ok (lem/buffer/internal::buffer-mark-p (lem-acp::session-buffer session)))
    (lem-acp:acp-copy-region (lem:buffer-start-point (lem-acp::session-buffer session))
                             (lem-acp::session-input-point session))
    (ok (not (lem/buffer/internal::buffer-mark-p (lem-acp::session-buffer session))))))

(deftest copying-an-unclosed-code-block-keeps-its-last-line
  (with-bare-session
   (lambda (session)
     (feed-chunks session (list (format nil "```python~%x1~%x2~%x3")))
     (lem-acp::finish-markdown-stream session)
     (goto-text session "x1")
     (press session 'lem-acp:acp-copy-item)
     (ok (string= (format nil "x1~%x2~%x3") (killed-text)))
     ;; With the cursor on the last line instead, and a draft typed afterward:
     ;; still every line of the block, never the draft.
     (lem-acp::set-input session "a draft in progress")
     (goto-text session "x3")
     (press session 'lem-acp:acp-copy-item)
     (ok (string= (format nil "x1~%x2~%x3") (killed-text)))
     ;; A draft that itself has a fence line must not be read as the block's
     ;; own closing one: the search for the end never leaves the item at
     ;; all, so a fence-looking line in the input area is not even seen.
     (lem-acp::set-input session (format nil "a draft~%```~%more"))
     (goto-text session "x1")
     (press session 'lem-acp:acp-copy-item)
     (ok (string= (format nil "x1~%x2~%x3") (killed-text))))))

;;; Opening a file that an answer points to

(deftest opening-a-file-reference
  (with-session (session directory)
    (write-file (format nil "~Afoo.txt" directory) (format nil "one~%two~%three~%"))
    (say session "reference foo.txt:2")
    (goto-text session "foo.txt:2")
    (press session 'lem-acp:acp-return)
    (let ((found (lem-acp::buffer-of-file (lem-acp::real-path (format nil "~Afoo.txt" directory)))))
      (ok found)
      (when found
        (ok (= 2 (lem:line-number-at-point (lem:buffer-point found))))
        (lem:delete-buffer found)))))

(deftest a-trailing-full-stop-is-not-part-of-the-reference
  (with-session (session directory)
    (write-file (format nil "~Afoo.txt" directory) (format nil "one~%two~%"))
    (say session "reference foo.txt:2.")
    (goto-text session "foo.txt:2")
    (press session 'lem-acp:acp-return)
    (let ((found (lem-acp::buffer-of-file (lem-acp::real-path (format nil "~Afoo.txt" directory)))))
      (ok found)
      (when found
        (ok (= 2 (lem:line-number-at-point (lem:buffer-point found))))
        (lem:delete-buffer found)))))

(deftest a-file-url-with-hash-line-opens-at-its-line
  (with-session (session directory)
    (write-file (format nil "~Abar.txt" directory) (format nil "one~%two~%three~%"))
    (say session (format nil "reference file://~Abar.txt#L3" directory))
    (goto-text session "#L3")
    (press session 'lem-acp:acp-return)
    (let ((found (lem-acp::buffer-of-file (lem-acp::real-path (format nil "~Abar.txt" directory)))))
      (ok found)
      (when found
        (ok (= 3 (lem:line-number-at-point (lem:buffer-point found))))
        (lem:delete-buffer found)))))

(deftest parse-reference-forms
  (ok (equal '("/a/b" . 10) (lem-acp::parse-reference "file:///a/b#L10")))
  (ok (null (lem-acp::parse-reference "file://src/a.lisp")))
  (ok (equal '("src/a.lisp" . 12) (lem-acp::parse-reference "src/a.lisp:12-20")))
  (ok (equal '("/p/my file.lisp" . 4) (lem-acp::parse-reference "file:///p/my%20file.lisp#L4"))))

(deftest reference-char-p-accepts-at-plus-and-percent
  (ok (lem-acp::reference-char-p #\@))
  (ok (lem-acp::reference-char-p #\+))
  (ok (lem-acp::reference-char-p #\%)))

(deftest a-reference-with-an-at-sign-opens
  (with-session (session directory)
    (ensure-directories-exist (format nil "~Asrc/@scope/" directory))
    (write-file (format nil "~Asrc/@scope/x.ts" directory) (format nil "one~%two~%three~%"))
    (say session "reference src/@scope/x.ts:3")
    (goto-text session "src/@scope/x.ts:3")
    (press session 'lem-acp:acp-return)
    (let ((found (lem-acp::buffer-of-file (lem-acp::real-path (format nil "~Asrc/@scope/x.ts" directory)))))
      (ok found)
      (when found
        (ok (= 3 (lem:line-number-at-point (lem:buffer-point found))))
        (lem:delete-buffer found)))))

(deftest a-reference-to-a-file-that-does-not-exist-is-plain-text
  (with-session (session directory)
    (say session "reference ghost.txt:1")
    (goto-text session "ghost.txt:1")
    (press session 'lem-acp:acp-return)
    (ok (eq (lem:current-buffer) (lem-acp::session-buffer session)))
    (ok (not (probe-file (format nil "~Aghost.txt" directory))))))

(deftest a-reference-to-a-protected-name-is-not-opened
  (with-session (session directory)
    (write-file (format nil "~A.git/config" directory) "x")
    (say session "reference .git/config:1")
    (goto-text session ".git/config:1")
    (press session 'lem-acp:acp-return)
    (ok (eq (lem:current-buffer) (lem-acp::session-buffer session)))
    (ok (null (lem-acp::buffer-of-file (lem-acp::real-path (format nil "~A.git/config" directory)))))))

(deftest a-protected-name-reached-through-a-link-with-another-name-is-still-protected
  (with-session (session directory)
    (ensure-directories-exist (format nil "~Asub2/realname/" directory))
    (write-file (format nil "~Asub2/realname/config" directory) "x")
    (sb-posix:symlink (format nil "~Asub2/realname" directory) (format nil "~Asub2/.git" directory))
    (say session "reference sub2/.git/config:1")
    (goto-text session "sub2/.git/config:1")
    (press session 'lem-acp:acp-return)
    (ok (eq (lem:current-buffer) (lem-acp::session-buffer session)))
    (ok (null (lem-acp::buffer-of-file (lem-acp::real-path (format nil "~Asub2/realname/config" directory)))))))

(deftest a-reference-to-a-fifo-returns-at-once
  (with-session (session directory)
    (sb-posix:mkfifo (format nil "~Apipe" directory) #o600)
    (say session "reference pipe:1")
    (goto-text session "pipe:1")
    (press session 'lem-acp:acp-return) ; must not hang: CHECK-REGULAR-FILE only stats it
    (ok (eq (lem:current-buffer) (lem-acp::session-buffer session)))))

(deftest a-reference-to-a-directory-is-not-opened
  (with-session (session directory)
    (ensure-directories-exist (format nil "~Asub/" directory))
    (say session "reference sub:1")
    (goto-text session "sub:1")
    (press session 'lem-acp:acp-return)
    (ok (eq (lem:current-buffer) (lem-acp::session-buffer session)))))

(deftest a-reference-outside-the-project-is-not-opened
  (with-session (session)
    (let ((outside (format nil "~Areading-test-outside.txt" (uiop:native-namestring
                                                              (uiop:temporary-directory)))))
      (write-file outside "secret\n")
      (unwind-protect
          (progn
            (say session (format nil "reference ~A:1" outside))
            (goto-text session (format nil "~A:1" outside))
            (press session 'lem-acp:acp-return)
            (ok (eq (lem:current-buffer) (lem-acp::session-buffer session))))
        (uiop:delete-file-if-exists outside)))))

(deftest a-reference-through-a-link-leaving-the-project-is-not-opened
  (with-session (session directory)
    (let ((outside (format nil "~Areading-test-outside2.txt" (uiop:native-namestring
                                                               (uiop:temporary-directory)))))
      (write-file outside "secret\n")
      (unwind-protect
          (progn
            (sb-posix:symlink outside (format nil "~Aescape" directory))
            (say session "reference escape:1")
            (goto-text session "escape:1")
            (press session 'lem-acp:acp-return)
            (ok (eq (lem:current-buffer) (lem-acp::session-buffer session))))
        (uiop:delete-file-if-exists outside)))))

;;; Help

(deftest help-shows-the-keys
  (with-session (session)
    (press session 'lem-acp:acp-help)
    (ok (search "C-c C-n" lem-acp::*reading-help*))
    (ok (search "C-c C-a" lem-acp::*reading-help*)) ; a chat key, not only the reading ones
    (ok (search "C-c C-e" lem-acp::*reading-help*))))
