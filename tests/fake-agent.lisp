;;;; A scripted agent for the tests: sbcl --script fake-agent.lisp
;;;;
;;;; It uses no libraries, so it starts at once. The prompt says what to do:
;;;;   hello       two chunks of text          unicode     text outside ASCII
;;;;   slow        waits until it is cancelled  tool        a tool call with a diff
;;;;   two-tools   two finished tool calls      thought     a thought, then a short answer
;;;;   two-tools-with-diffs  two finished tool calls, each with a diff
;;;;   tool-text-tool  tool, a short answer, tool      tool-question-tool  tool, a question, tool
;;;;   quote       an answer with a "> " line          long        a six-line answer
;;;;   text-then-permission  a short answer ending in two blank lines, then a question
;;;;   reference PATH say PATH back in a sentence
;;;;   permission  asks before running ls       die         exits in the middle
;;;;   garbage     prints lines that are not messages
;;;;   fail        answers with an error        unknown     sends things ACP does not have
;;;;   read PATH / write PATH   uses the files of the editor
;;;;   edit PATH   writes straight to disk, and reports it with a diff
;;;;   many        300 chunks               stubborn    ignores that it is cancelled
;;;;   later       asks first and says later what for
;;;;   child       news of another session     weird       wrong shapes everywhere
;;;;   usage       how full the context is
;;;;   needs login answers with an auth-required error      authenticate always succeeds
;;;;   A project directory with "needs-login" in its path fails session/new the same way,
;;;;   until authenticate is called, after which it opens normally.
;;;;   markdown    headings, marks, a link, a table and code, three characters at a time
;;;;   flood       5,000 lines, one per chunk, to measure the cost of drawing a long answer
;;;;   code-flood  3,000 lines of one fenced code block, to measure the cost of its colours
;;;;   table-then-ask     a table that never gets its last line break, then a permission question
;;;;   table-then-tool    the same, then a tool call
;;;;   held-then-hang     a dangling link, then waits until it is cancelled
;;;;   broken-tool       a tool call that fails, with its reason
;;;;   mcp         says back the mcpServers it got
;;;;   status-rich   context, cost, the tokens of the turn and of the whole conversation,
;;;;                 the rate-limit state and a title, all in one turn
;;;;   odd-status    the same facts, each in a shape that does not match what is expected
;;;;   change-mode   sends current_mode_update, to "code"
;;;;   claude-like   the exact counts and shapes a real Claude turn sends: input, output,
;;;;                 a cached read and a cached write, a context whose size grows mid-turn
;;;;   same-size-context   the context grows, but reports the same size it had already
;;;;   two-costs   the cost changes twice; the second update also carries a
;;;;               rate limit and a conversation total
;;;;   cache-in-total   a total that already counts the cache inside input: adding
;;;;                    the cache again on top would double it
;;;;   turn-count N M   ends with exactly {inputTokens: N, outputTokens: M} in the result
;;;;   edge-numbers    a context used above its size, a negative cost, a fractional
;;;;                   rate-limit reset, a negative token count, a huge one, and the
;;;;                   cache counts named apart, not summed, so a swap would be seen
;;;;   edge-reset-negative   a negative rate-limit reset (rejected, not floored)
;;;;   odd-currency    a cost whose currency is far too long and has a line break in it
;;;;   huge-number     a reply so large a number in it that the whole line fails to parse
;;;;   resend-options   the same configOptions again, unchanged
;;;;   A project directory with "models-only" in its path sends no model config option,
;;;;   only the "models" field, and refuses session/set_config_option for "model" —
;;;;   session/set_model is the one that works for it.

(setf sb-impl::*default-external-format* :utf-8)
(defvar *in* (sb-sys:make-fd-stream 0 :external-format :utf-8 :buffering :full))
(defvar *out* (sb-sys:make-fd-stream 1 :output t :input nil :external-format :utf-8 :buffering :full))
(defvar *mcp-servers* nil
  "The raw mcpServers array of the last session/new, session/load or
session/resume: \"mcp\" says it back, so a test can check what was offered.")
(defvar *current-cwd* nil
  "The cwd of the last session/new: a directory named \"refuse-mode\" makes
session/set_mode fail, so a test can check what happens when a carried-over
choice is refused by the new session.")

(defun out (control &rest arguments)
  (apply #'format *out* control arguments)
  (terpri *out*)
  (finish-output *out*))

(defun between (string start end)
  (let* ((from (search start string))
         (from (and from (+ from (length start)))))
    (and from (subseq string from (search end string :start2 from)))))

(defun id-of (line)
  "The raw id, so that numbers and strings are sent back as they came."
  (let* ((from (+ 5 (or (search "\"id\":" line) (return-from id-of nil)))))
    (string-trim " " (subseq line from (position-if (lambda (c) (find c ",}")) line :start from)))))

(defun method-of (line) (between line "\"method\":\"" "\""))

(defun escape (string)
  "STRING with its quotes and backslashes escaped, to put raw JSON inside a
JSON string of our own (as SAY does with its argument)."
  (with-output-to-string (out)
    (loop :for character :across string
          :do (when (find character "\"\\") (write-char #\\ out))
              (write-char character out))))

(defun array-after (string key)
  "The raw text of the JSON array right after \"KEY\":, brackets and all, or NIL."
  (let ((from (search (format nil "\"~A\":[" key) string)))
    (when from
      (let ((start (1+ (position #\[ string :start from))))
        (loop :with depth := 1
              :for i :from start :below (length string)
              :do (case (char string i)
                    (#\[ (incf depth))
                    (#\] (when (zerop (decf depth)) (return (subseq string start i)))))
              :finally (return nil))))))

(defun update (kind rest &rest arguments)
  (out "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s1\",\"update\":{\"sessionUpdate\":\"~A\",~?}}}"
       kind rest arguments))

(defun say (text)
  (update "agent_message_chunk" "\"content\":{\"type\":\"text\",\"text\":\"~A\"}" text))

(defun escape-json (text)
  (with-output-to-string (out)
    (loop :for char :across text
          :do (case char
                (#\" (write-string "\\\"" out))
                (#\\ (write-string "\\\\" out))
                (#\Newline (write-string "\\n" out))
                (t (write-char char out))))))

(defun say-pieces (text size)
  "Send TEXT as chunks of SIZE characters, so a mark can split across two of them."
  (loop :with i := 0
        :while (< i (length text))
        :do (say (escape-json (subseq text i (min (length text) (+ i size)))))
            (incf i size)))

(defun result (id json) (out "{\"jsonrpc\":\"2.0\",\"id\":~A,\"result\":~A}" id json))

(defun escaped (string)
  "STRING safe to put inside a JSON string literal."
  (with-output-to-string (out)
    (loop :for c :across string
          :do (case c
                (#\" (write-string "\\\"" out))
                (#\\ (write-string "\\\\" out))
                (#\Newline (write-string "\\n" out))
                (t (write-char c out))))))

(defun end-turn (id &optional (reason "end_turn") usage)
  (result id (format nil "{\"stopReason\":\"~A\"~@[,\"usage\":~A~]}" reason usage)))

(defvar *hold-before-exit* nil
  "Set by \"hold-exit\": this agent keeps its session a moment after its
input closes, as a real one locking a session file might.")

(defvar *lock-path* nil
  "Where this process's own lock file is, when its cwd asked for one (a
directory named with \"write-lock\"): removed only right before this
process really exits, so a different process, started in a sibling
directory, can tell from the file alone whether this one is still alive.")

(defun next ()
  "The next message, with \\/ written as /."
  (let ((line (or (read-line *in* nil nil)
                  (progn
                    (when *hold-before-exit* (sleep 1))
                    (when *lock-path* (ignore-errors (delete-file *lock-path*)))
                    (sb-ext:exit :code 0 :abort t)))))
    (loop :for escape := (search "\\/" line)
          :while escape
          :do (setf line (concatenate 'string
                                      (subseq line 0 escape)
                                      (subseq line (1+ escape)))))
    line))

(defun answer-to (id)
  "Wait for the answer to our request ID."
  (loop :for line := (next)
        :until (and (not (method-of line)) (equal (id-of line) id))
        :finally (return line)))

(defun count-substring (string substring)
  (loop :with start := 0 :with count := 0
        :for pos := (search substring string :start2 start)
        :while pos
        :do (incf count) (setf start (+ pos (length substring)))
        :finally (return count)))

(defun all-between (string start-marker end-marker)
  "Every ...between..., not just the first."
  (loop :with pos := 0 :with result := '()
        :for from := (search start-marker string :start2 pos)
        :while from
        :do (let* ((value-start (+ from (length start-marker)))
                   (value-end (or (search end-marker string :start2 value-start)
                                  (length string))))
              (push (subseq string value-start value-end) result)
              (setf pos value-end))
        :finally (return (nreverse result))))

(defun prompt (id text line)
  (flet ((is (word) (eql 0 (search word text))))
    (cond
      ((is "mentions")
       ;; What the whole message really carried, not just its "text": every block's
       ;; type, and every "uri" in it (a resource's is nested, a link's is not).
       (say (format nil "resource ~D resource_link ~D uris ~{~A~^,~}"
                    (count-substring line "\"type\":\"resource\"")
                    (count-substring line "\"type\":\"resource_link\"")
                    (all-between line "\"uri\":\"" "\"")))
       (end-turn id))
      ((is "hello") (say "Hello ") (say "there") (end-turn id))
      ((is "unicode") (say "niño 日本 🎉") (end-turn id))
      ((is "many")
       (dotimes (i 300) (say (format nil "~D " i)))
       (end-turn id))
      ((is "slow")
       (say "working")
       (loop :for line := (next)
             :until (equal (method-of line) "session/cancel"))
       (end-turn id "cancelled"))
      ;; Longer, more specific prefixes first: IS only checks that its word
      ;; starts the text, so "tool-text-tool" would otherwise match "tool"
      ;; and "two-tools-with-diffs" would match "two-tools".
      ((is "two-tools-with-diffs")
       (update "tool_call" "\"toolCallId\":\"d1\",\"title\":\"First\",\"kind\":\"edit\",\"status\":\"completed\",\"content\":[{\"type\":\"diff\",\"path\":\"/tmp/a.txt\",\"oldText\":\"one\",\"newText\":\"ONE\"}]")
       (update "tool_call" "\"toolCallId\":\"d2\",\"title\":\"Second\",\"kind\":\"edit\",\"status\":\"completed\",\"content\":[{\"type\":\"diff\",\"path\":\"/tmp/b.txt\",\"oldText\":\"two\",\"newText\":\"TWO\"}]")
       (end-turn id))
      ((is "tool-text-tool")
       (update "tool_call" "\"toolCallId\":\"tt1\",\"title\":\"First\",\"kind\":\"execute\",\"status\":\"completed\"")
       (say "in between")
       (update "tool_call" "\"toolCallId\":\"tt2\",\"title\":\"Second\",\"kind\":\"execute\",\"status\":\"completed\"")
       (end-turn id))
      ((is "tool-question-tool")
       (update "tool_call" "\"toolCallId\":\"qa\",\"title\":\"First\",\"kind\":\"execute\",\"status\":\"completed\"")
       (out "{\"jsonrpc\":\"2.0\",\"id\":\"ask-tqt\",\"method\":\"session/request_permission\",\"params\":{\"sessionId\":\"s1\",\"toolCall\":{\"toolCallId\":\"qb\",\"title\":\"Risky\"},\"options\":[{\"optionId\":\"yes\",\"name\":\"Allow once\",\"kind\":\"allow_once\"}]}}")
       (answer-to "\"ask-tqt\"")
       (update "tool_call_update" "\"toolCallId\":\"qb\",\"status\":\"completed\"")
       (update "tool_call" "\"toolCallId\":\"qc\",\"title\":\"Second\",\"kind\":\"execute\",\"status\":\"completed\"")
       (end-turn id))
      ((is "tool")
       (update "tool_call" "\"toolCallId\":\"t1\",\"title\":\"Edit a.txt\",\"kind\":\"edit\",\"status\":\"pending\"")
       (say "after the tool")
       (update "tool_call_update" "\"toolCallId\":\"t1\",\"status\":\"completed\",\"content\":[{\"type\":\"diff\",\"path\":\"/tmp/a.txt\",\"oldText\":\"one\\ntwo\\nthree\",\"newText\":\"one\\nTWO\\nthree\"}]")
       (end-turn id))
      ((is "two-tools")
       (update "tool_call" "\"toolCallId\":\"g1\",\"title\":\"First\",\"kind\":\"execute\",\"status\":\"completed\"")
       (update "tool_call" "\"toolCallId\":\"g2\",\"title\":\"Second\",\"kind\":\"execute\",\"status\":\"completed\"")
       (end-turn id))
      ((is "quote")
       (say "before\\n> a quote line\\nafter")
       (end-turn id))
      ((is "text-then-permission")
       (update "agent_message_chunk" "\"content\":{\"type\":\"text\",\"text\":\"I will check\\nright now\\n\\n\"}")
       (out "{\"jsonrpc\":\"2.0\",\"id\":\"ask-tp\",\"method\":\"session/request_permission\",\"params\":{\"sessionId\":\"s1\",\"toolCall\":{\"toolCallId\":\"tp1\",\"title\":\"Check\"},\"options\":[{\"optionId\":\"yes\",\"name\":\"Allow once\",\"kind\":\"allow_once\"}]}}")
       (answer-to "\"ask-tp\"")
       (end-turn id))
      ((is "thought")
       (update "agent_thought_chunk" "\"content\":{\"type\":\"text\",\"text\":\"line one\\nline two\\nline three\"}")
       (say "done thinking")
       (end-turn id))
      ((is "long")
       (dotimes (i 6) (say (format nil "line ~D of the long answer\\n" i)))
       (end-turn id))
      ((is "reference ")
       (say (format nil "See ~A for it." (subseq text (length "reference "))))
       (end-turn id))
      ((is "plan")
       (update "plan" "\"entries\":[{\"content\":\"look\",\"status\":\"in_progress\"},{\"content\":\"fix\",\"status\":\"pending\"}]")
       (say "working on it")
       (update "plan" "\"entries\":[{\"content\":\"look\",\"status\":\"completed\"},{\"content\":\"fix\",\"status\":\"in_progress\"}]")
       (end-turn id))
      ((is "permission")
       (out "{\"jsonrpc\":\"2.0\",\"id\":\"ask-1\",\"method\":\"session/request_permission\",\"params\":{\"sessionId\":\"s1\",\"toolCall\":{\"toolCallId\":\"t2\",\"title\":\"List files\",\"kind\":\"execute\",\"rawInput\":{\"command\":\"ls -la /tmp\"}},\"options\":[{\"optionId\":\"yes\",\"name\":\"Allow once\",\"kind\":\"allow_once\"},{\"optionId\":\"no\",\"name\":\"Reject\",\"kind\":\"reject_once\"}]}}")
       (let ((answer (answer-to "\"ask-1\"")))
         (cond ((search "\"cancelled\"" answer) (end-turn id "cancelled"))
               (t (say (format nil "you chose ~A" (between answer "\"optionId\":\"" "\"")))
                  (end-turn id)))))
      ((is "edit ")
       (let* ((path (subseq text (1+ (position #\Space text))))
              (old (with-open-file (in path :if-does-not-exist nil :element-type 'character)
                    (if in
                        (let ((s (make-string (file-length in))))
                          (subseq s 0 (read-sequence s in)))
                        ""))))
         (with-open-file (out path :direction :output :if-exists :supersede
                                   :if-does-not-exist :create)
           (write-string "edited straight to disk
" out))
         (update "tool_call" "\"toolCallId\":\"e1\",\"title\":\"Edit\",\"kind\":\"edit\",\"status\":\"pending\"")
         (update "tool_call_update"
                 "\"toolCallId\":\"e1\",\"status\":\"completed\",\"content\":[{\"type\":\"diff\",\"path\":\"~A\",\"oldText\":\"~A\",\"newText\":\"edited straight to disk\\n\"}]"
                 (escaped path) (escaped old))
         (end-turn id)))
      ((or (is "read ") (is "write "))
       (let ((path (subseq text (1+ (position #\Space text))))
             (writep (is "write ")))
         (out "{\"jsonrpc\":\"2.0\",\"id\":77,\"method\":\"fs/~A_text_file\",\"params\":{\"sessionId\":\"s1\",\"path\":\"~A\"~A}}"
              (if writep "write" "read") path
              (if writep ",\"content\":\"new text\\n\"" ""))
         (let ((answer (answer-to "77")))
           (say (cond ((search "\"error\"" answer) "refused")
                      (writep "written")
                      (t (between answer "\"content\":\"" "\"")))))
         (end-turn id)))
      ((is "stubborn")
       (say "not listening")
       (loop :for line := (next)
             :until (equal (method-of line) "session/prompt")
             :finally (end-turn id) ; too late
                      (prompt (id-of line) (between line "\"text\":\"" "\"") line)))
      ((is "later")
       (out "{\"jsonrpc\":\"2.0\",\"id\":80,\"method\":\"session/request_permission\",\"params\":{\"sessionId\":\"s1\",\"toolCall\":{\"toolCallId\":\"t3\",\"title\":\"bash\"},\"options\":[{\"optionId\":\"yes\",\"name\":\"Allow once\"}]}}")
       (update "tool_call_update" "\"toolCallId\":\"t3\",\"rawInput\":{\"command\":[\"rm\",\"-r\",\"build\"]}")
       (answer-to "80")
       (end-turn id))
      ((is "child")
       (out "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"other\",\"update\":{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"from the child\"}}}}")
       (say "from the parent")
       (end-turn id))
      ((is "weird")
       (update "tool_call" "\"toolCallId\":7,\"title\":12,\"status\":\"completed\",\"content\":\"text\",\"locations\":5")
       (update "tool_call" "\"toolCallId\":\"w\",\"title\":null,\"status\":\"completed\",\"content\":[null,3,{\"type\":\"new\"}]")
       (update "plan" "\"entries\":[null]")
       (update "usage_update" "\"used\":\"many\",\"size\":0")
       (out "{\"jsonrpc\":\"2.0\",\"id\":81,\"method\":\"fs/read_text_file\",\"params\":{\"path\":[1,2]}}")
       (answer-to "81")
       (out "{\"jsonrpc\":\"2.0\",\"id\":82,\"method\":\"session/request_permission\",\"params\":{\"toolCall\":{\"toolCallId\":\"x\"},\"options\":[]}}")
       (answer-to "82")
       (say "survived")
       (end-turn id))
      ((is "usage")
       (update "usage_update" "\"used\":50,\"size\":200")
       (end-turn id))
      ((is "needs login")
       (out "{\"jsonrpc\":\"2.0\",\"id\":~A,\"error\":{\"code\":-32000,\"message\":\"Please log in\"}}" id))
      ((is "markdown")
       (say-pieces
        (format nil "# Heading~%~%Some **bold**, *em*, and `code` text, and a [link](https://example.com/x).~%~%- one~%- two~%~%> a quote~%~%| A | B |~%|---|---|~%| 1 | 2 |~%~%```python~%def f():~%    return 1~%```~%~%done.")
        3)
       (end-turn id))
      ((is "multiline-code")
       (say-pieces (format nil "a `co~%de` span.") 3)
       (end-turn id))
      ((is "flood")
       (dotimes (i 5000)
         (say (format nil "line ~D of plain text\\n" i)))
       (end-turn id))
      ((is "code-flood")
       (say "```python\\n")
       (dotimes (i 3000)
         (say (format nil "x~D = ~D  # a line of code\\n" i i)))
       (say "```\\n")
       (end-turn id))
      ((is "table-then-ask")
       (say-pieces (format nil "| A | B |~%|---|---|~%| 1 | 2 |") 1000)
       (out "{\"jsonrpc\":\"2.0\",\"id\":\"ask-table\",\"method\":\"session/request_permission\",\"params\":{\"sessionId\":\"s1\",\"toolCall\":{\"toolCallId\":\"t-table\",\"title\":\"Delete files\"},\"options\":[{\"optionId\":\"yes\",\"name\":\"Allow once\",\"kind\":\"allow_once\"}]}}")
       (answer-to "\"ask-table\"")
       (end-turn id))
      ((is "table-then-tool")
       (say-pieces (format nil "| A | B |~%|---|---|~%| 1 | 2 |") 1000)
       (update "tool_call" "\"toolCallId\":\"t-table2\",\"title\":\"Run it\",\"kind\":\"execute\",\"status\":\"completed\"")
       (end-turn id))
      ((is "held-then-hang")
       (say "see [the docs")
       (loop :for line := (next)
             :until (equal (method-of line) "session/cancel"))
       (end-turn id "cancelled"))
      ((is "broken-tool")
       (update "tool_call" "\"toolCallId\":\"t-fail\",\"title\":\"Edit a.txt\",\"kind\":\"edit\",\"status\":\"pending\"")
       (update "tool_call_update" "\"toolCallId\":\"t-fail\",\"status\":\"failed\",\"content\":[{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"permission denied\"}}]")
       (end-turn id))
      ((is "mcp")
       (say (escape (or *mcp-servers* "none")))
       (end-turn id))
      ((is "status-rich")
       ;; Context, cost, the tokens of the whole conversation and the rate-limit
       ;; state, all in one usage_update, as Claude sends them; a title; and the
       ;; tokens of this turn in the result.
       (update "usage_update"
               "\"used\":24000,\"size\":200000,\"cost\":{\"amount\":0.45,\"currency\":\"USD\"},\"cumulativeUsage\":{\"inputTokens\":50000,\"outputTokens\":9000,\"totalTokens\":59000},\"_meta\":{\"_claude/rateLimit\":{\"status\":\"allowed\",\"resetsAt\":1798754400,\"rateLimitType\":\"seven_day\",\"isUsingOverage\":false}}")
       (update "session_info_update" "\"title\":\"Fix the cart\"")
       (end-turn id "end_turn" "{\"inputTokens\":1200,\"outputTokens\":350,\"totalTokens\":1550}"))
      ((is "odd-status")
       ;; The same facts, but each in a shape that does not match what is expected.
       (update "usage_update"
               "\"used\":10,\"size\":100,\"cost\":\"nope\",\"cumulativeUsage\":{\"inputTokens\":\"many\"},\"_meta\":{\"_claude/rateLimit\":{\"status\":42}}")
       (update "session_info_update" "\"title\":5")
       (end-turn id "end_turn" "\"not an object\""))
      ((is "change-mode")
       (update "current_mode_update" "\"currentModeId\":\"code\"")
       (end-turn id))
      ((is "claude-like")
       (update "usage_update"
               "\"used\":38418,\"size\":200000,\"cost\":{\"amount\":0.449146,\"currency\":\"USD\"},\"_meta\":{\"_claude/rateLimit\":{\"status\":\"allowed\",\"resetsAt\":1798754400,\"rateLimitType\":\"seven_day\",\"isUsingOverage\":false}}")
       (update "usage_update" "\"used\":38418,\"size\":1000000")
       (end-turn id "end_turn"
                 "{\"inputTokens\":2,\"outputTokens\":4,\"cachedReadTokens\":16806,\"cachedWriteTokens\":21606,\"totalTokens\":38418}"))
      ((is "same-size-context")
       ;; The context grows within its own, unchanged size: no size change
       ;; of its own to report this time.
       (update "usage_update" "\"used\":40000,\"size\":1000000")
       (end-turn id))
      ((is "two-costs")
       ;; The cost changes twice; the second update also carries a rate limit
       ;; and a conversation total. Comparing the second cost with the
       ;; first must not error, which would lose the rest of that update.
       (update "usage_update" "\"cost\":{\"amount\":0.10,\"currency\":\"USD\"}")
       (update "usage_update"
               "\"cost\":{\"amount\":0.20,\"currency\":\"USD\"},\"cumulativeUsage\":{\"inputTokens\":100,\"outputTokens\":20,\"totalTokens\":120},\"_meta\":{\"_claude/rateLimit\":{\"status\":\"allowed\",\"resetsAt\":1798754400}}")
       (end-turn id))
      ((is "cache-in-total")
       ;; An agent whose own total already counts the cache inside "input":
       ;; adding it again on top would double it.
       (end-turn id "end_turn"
                 "{\"inputTokens\":1000,\"outputTokens\":100,\"cachedReadTokens\":400,\"totalTokens\":1100}"))
      ((is "turn-count ")
       (let* ((rest (subseq text (length "turn-count ")))
              (space (position #\Space rest))
              (in (parse-integer rest :end space))
              (out (parse-integer rest :start (1+ space))))
         (end-turn id "end_turn"
                   (format nil "{\"inputTokens\":~D,\"outputTokens\":~D,\"totalTokens\":~D}" in out (+ in out)))))
      ((is "edge-numbers")
       ;; A context used above its own size; a negative cost; a fractional
       ;; rate-limit reset (accepted, floored); a negative token count (ignored);
       ;; a huge one (the 999,999-to-1M boundary); the two cache counts far
       ;; enough apart that summing them wrong, or swapping them, would show.
       (update "usage_update"
               "\"used\":300,\"size\":100,\"cost\":{\"amount\":-2,\"currency\":\"USD\"},\"_meta\":{\"_claude/rateLimit\":{\"status\":\"allowed\",\"resetsAt\":1798754400.5}}")
       (end-turn id "end_turn"
                 "{\"inputTokens\":-5,\"outputTokens\":999999,\"cachedReadTokens\":500,\"cachedWriteTokens\":700}"))
      ((is "edge-reset-negative")
       (update "usage_update" "\"used\":10,\"size\":100,\"_meta\":{\"_claude/rateLimit\":{\"status\":\"allowed\",\"resetsAt\":-5}}")
       (end-turn id))
      ((is "odd-currency")
       (update "usage_update"
               "\"used\":50,\"size\":100,\"cost\":{\"amount\":1.5,\"currency\":\"a very very very long currency code with a\\nline break\"}")
       (end-turn id))
      ((is "huge-number")
       (out "{\"jsonrpc\":\"2.0\",\"id\":~A,\"result\":{\"stopReason\":\"end_turn\",\"usage\":{\"inputTokens\":1e400}}}" id))
      ((is "resend-options")
       (update "config_option_update" (options))
       (end-turn id))
      ((is "hold-exit")
       (setf *hold-before-exit* t)
       (say "will hold")
       (end-turn id))
      ((is "order?")
       (say (format nil "~{~A~^,~}" (reverse *method-log*)))
       (end-turn id))
      ((is "missing ")
       (out "{\"jsonrpc\":\"2.0\",\"id\":83,\"method\":\"fs/read_text_file\",\"params\":{\"sessionId\":\"s1\",\"path\":\"~A\"}}"
            (subseq text (1+ (position #\Space text))))
       (say (if (search "-32002" (answer-to "83")) "no such file" "odd"))
       (end-turn id))
      ((is "garbage")
       (out "Warning: this is not JSON")
       (out "[1,2,3]")
       (out "{\"jsonrpc\":\"2.0\",\"id\":999,\"result\":{}}")
       (say "still here")
       (end-turn id))
      ((is "unknown")
       (update "from_the_future" "\"x\":1")
       (out "{\"jsonrpc\":\"2.0\",\"method\":\"_other/thing\",\"params\":{}}")
       (out "{\"jsonrpc\":\"2.0\",\"id\":78,\"method\":\"_other/question\",\"params\":{}}")
       (say (if (search "-32601" (answer-to "78")) "not found" "odd"))
       (end-turn id))
      ((is "fail")
       (out "{\"jsonrpc\":\"2.0\",\"id\":~A,\"error\":{\"code\":-32603,\"message\":\"It broke\"}}" id))
      ((is "die")
       (say "goodbye")
       (format *error-output* "fatal: out of coffee~%")
       (finish-output *error-output*)
       (sb-ext:exit :code 3 :abort t))
      (t (say (format nil "echo: ~A" text)) (end-turn id)))))

(defvar *model* "m1")
(defvar *effort* "default")

(defun options (&optional model)
  "The agent's settings, as *MODEL* and *EFFORT* currently are, after setting
*MODEL* to MODEL when one is given. \"default\"
is lem-acp's own sign to leave the effort out, so the settings test starts
with it quiet."
  (when model (setf *model* model))
  (format nil "\"configOptions\":[{\"id\":\"model\",\"name\":\"Model\",\"category\":\"model\",\"type\":\"select\",\"currentValue\":\"~A\",\"options\":[{\"group\":\"g\",\"name\":\"Group\",\"options\":[{\"value\":\"m1\",\"name\":\"Small\"},{\"value\":\"m2\",\"name\":\"Large\"}]}]},{\"id\":\"effort\",\"name\":\"Effort\",\"category\":\"thought_level\",\"type\":\"select\",\"currentValue\":\"~A\",\"options\":[{\"value\":\"default\",\"name\":\"default\"},{\"value\":\"high\",\"name\":\"High\"}]}]"
          *model* *effort*))

(defvar *models-only* nil
  "True for a session whose project asked for \"models-only\": it sends no
model config option, only the \"models\" field, and refuses
session/set_config_option for \"model\" — session/set_model is the one
that works for it.")

(defvar *logged-in* nil
  "Set by \"authenticate\": after that, a project needing a login opens normally.")

(defvar *method-log* '()
  "Every method this agent saw, oldest last (a session/prompt with its own
text, so \"order?\" can tell one from another): for a test that needs the
order things arrived in, not just the end state.")

(loop
  (let* ((line (next))
         (method (method-of line))
         (id (id-of line)))
    (push (if (equal method "session/prompt")
              (format nil "session/prompt(~A)" (between line "\"text\":\"" "\""))
              method)
          *method-log*)
    (cond
      ((equal method "initialize")
       ;; A "terminal" method only when the client says it can show that kind of command.
       (result id (format nil "{\"protocolVersion\":1,\"agentCapabilities\":{\"loadSession\":true,\"sessionCapabilities\":{\"list\":{}},\"promptCapabilities\":{\"embeddedContext\":true}},\"agentInfo\":{\"name\":\"fake\",\"title\":\"Fake\",\"version\":\"1\"},\"authMethods\":[{\"id\":\"login\",\"name\":\"Log in\"}~A]}"
                          (if (search "\"auth\":{\"terminal\":true}" line)
                              ",{\"id\":\"term\",\"name\":\"From a terminal\",\"type\":\"terminal\",\"args\":[\"--login\"]}"
                              ""))))
      ((equal method "authenticate") (setf *logged-in* t) (result id "{}"))
      ((equal method "session/new")
       (setf *mcp-servers* (array-after line "mcpServers")
             *current-cwd* (between line "\"cwd\":\"" "\""))
       (setf *model* "m1" *effort* "default")
       (when (and *current-cwd* (search "write-lock" *current-cwd*))
         (setf *lock-path* (format nil "~A/../acp-test.lock" *current-cwd*))
         (with-open-file (out *lock-path* :direction :output
                                          :if-does-not-exist :create :if-exists :supersede)
           (write-string "1" out)))
       (setf *models-only* (and *current-cwd* (search "models-only" *current-cwd*) t))
       (cond
         ;; A project whose path says so needs a login before it opens, until
         ;; one succeeds.
         ((and (not *logged-in*) (search "needs-login" *current-cwd*))
          (out "{\"jsonrpc\":\"2.0\",\"id\":~A,\"error\":{\"code\":-32000,\"message\":\"Please log in\"}}" id))
         (*models-only*
          ;; No model config option: only the \"models\" field.
          (result id "{\"sessionId\":\"s1\",\"modes\":{\"currentModeId\":\"ask\",\"availableModes\":[{\"id\":\"ask\",\"name\":\"Ask\"},{\"id\":\"code\",\"name\":\"Code\"}]},\"models\":{\"currentModelId\":\"auto\",\"availableModels\":[{\"modelId\":\"auto\",\"name\":\"Auto\"},{\"modelId\":\"big\",\"name\":\"Big\"}]}}"))
         (t
          (result id (format nil "{\"sessionId\":\"s1\",\"modes\":{\"currentModeId\":\"ask\",\"availableModes\":[{\"id\":\"ask\",\"name\":\"Ask\"},{\"id\":\"code\",\"name\":\"Code\"}]},~A}" (options)))
          (update "available_commands_update" "\"availableCommands\":[{\"name\":\"review\",\"description\":\"Review the changes\"}]"))))
      ((equal method "session/set_mode")
       (if (and *current-cwd* (search "refuse-mode" *current-cwd*))
           (out "{\"jsonrpc\":\"2.0\",\"id\":~A,\"error\":{\"code\":-32603,\"message\":\"Mode refused\"}}" id)
           (result id "{}")))
      ((equal method "session/set_model")
       ;; What a models-only agent offers instead of a model config option.
       ;; Not offered at all by one that has a real option for it, the way
       ;; the method is not in the published protocol to begin with.
       (if *models-only*
           (progn (setf *model* (between line "\"modelId\":\"" "\""))
                  (result id "{}"))
           (out "{\"jsonrpc\":\"2.0\",\"id\":~A,\"error\":{\"code\":-32601,\"message\":\"Method not found\"}}" id)))
      ((equal method "session/set_config_option")
       (let ((config-id (between line "\"configId\":\"" "\""))
             (value (between line "\"value\":\"" "\"")))
         (cond ((and *models-only* (equal config-id "model"))
                ;; Not offered this way: a real models-only agent answers so too.
                (out "{\"jsonrpc\":\"2.0\",\"id\":~A,\"error\":{\"code\":-32601,\"message\":\"Method not found\"}}" id))
               (t
                (if (equal config-id "effort") (setf *effort* value) (setf *model* value))
                (result id (format nil "{~A}" (options)))))))
      ((equal method "session/list")
       ;; Two pages, with one conversation of another directory.
       (let ((cwd (between line "\"cwd\":\"" "\"")))
         (result id (if (search "\"cursor\"" line)
                        (format nil "{\"sessions\":[{\"sessionId\":\"new\",\"cwd\":\"~A\",\"title\":\"Newest\",\"updatedAt\":\"2026-02-01T10:00:00Z\"}]}" cwd)
                        (format nil "{\"sessions\":[{\"sessionId\":\"old\",\"cwd\":\"~A\",\"title\":\"Fix the cart\",\"updatedAt\":\"2026-01-01T10:00:00Z\"},{\"sessionId\":\"x\",\"cwd\":\"/somewhere/else\",\"title\":\"Elsewhere\"}],\"nextCursor\":\"2\"}" cwd)))))
      ((equal method "session/load")
       (let ((session (between line "\"sessionId\":\"" "\""))
             (cwd (between line "\"cwd\":\"" "\"")))
         (cond
           ((equal session "old")
            (flet ((replay (kind text)
                     (out "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"old\",\"update\":{\"sessionUpdate\":\"~A\",\"content\":{\"type\":\"text\",\"text\":\"~A\"}}}}" kind text)))
              (replay "user_message_chunk" "is it ")
              (replay "user_message_chunk" "broken?")
              (replay "agent_message_chunk" "It was.")
              (replay "agent_message_chunk" " and more [here")
              (result id (format nil "{~A}" (options "m2")))))
           ;; A directory named this way plays a lenient agent, which the protocol
           ;; does not require: one that can keep a session going in a new folder.
           ;; It replays, as the protocol says a session/load must: a client that
           ;; draws this again, instead of dropping it, shows it twice.
           ;; A directory asking to check a lock refuses while a sibling directory's own
           ;; lock file (written at session/new, for a cwd named "write-lock") still
           ;; exists: a test of ACP-CD waiting for the old process to really end before
           ;; this one is even asked, not just of how long the whole move took.
           ((and cwd (search "elsewhere-ok" cwd) (search "check-lock" cwd)
                 (probe-file (format nil "~A/../acp-test.lock" cwd)))
            (out "{\"jsonrpc\":\"2.0\",\"id\":~A,\"error\":{\"code\":-32603,\"message\":\"Too old\"}}" id))
           ((and cwd (search "elsewhere-ok" cwd))
            (out "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s1\",\"update\":{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"REPLAYED: should not be drawn again\"}}}}")
            (update "available_commands_update" "\"availableCommands\":[{\"name\":\"continued\",\"description\":\"Still here\"}]")
            (result id (format nil "{\"modes\":{\"currentModeId\":\"ask\",\"availableModes\":[{\"id\":\"ask\",\"name\":\"Ask\"},{\"id\":\"code\",\"name\":\"Code\"}]},~A}"
                               (options "m2"))))
           (t
            (out "{\"jsonrpc\":\"2.0\",\"id\":~A,\"error\":{\"code\":-32603,\"message\":\"Too old\"}}" id)))))
      ((equal method "session/prompt") (prompt id (between line "\"text\":\"" "\"") line)))))
