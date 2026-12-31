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

(setf sb-impl::*default-external-format* :utf-8)
(defvar *in* (sb-sys:make-fd-stream 0 :external-format :utf-8 :buffering :full))
(defvar *out* (sb-sys:make-fd-stream 1 :output t :input nil :external-format :utf-8 :buffering :full))
(defvar *mcp-servers* nil
  "The raw mcpServers array of the last session/new, session/load or
session/resume: \"mcp\" says it back, so a test can check what was offered.")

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

(defun end-turn (id &optional (reason "end_turn"))
  (result id (format nil "{\"stopReason\":\"~A\"}" reason)))

(defun next ()
  "The next message, with \\/ written as /."
  (let ((line (or (read-line *in* nil nil)
                  (sb-ext:exit :code 0 :abort t))))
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

(defun options (model)
  (format nil "\"configOptions\":[{\"id\":\"model\",\"name\":\"Model\",\"category\":\"model\",\"type\":\"select\",\"currentValue\":\"~A\",\"options\":[{\"group\":\"g\",\"name\":\"Group\",\"options\":[{\"value\":\"m1\",\"name\":\"Small\"},{\"value\":\"m2\",\"name\":\"Large\"}]}]}]" model))

(defvar *logged-in* nil
  "Set by \"authenticate\": after that, a project needing a login opens normally.")

(loop
  (let* ((line (next))
         (method (method-of line))
         (id (id-of line)))
    (cond
      ((equal method "initialize")
       ;; A "terminal" method only when the client says it can show that kind of command.
       (result id (format nil "{\"protocolVersion\":1,\"agentCapabilities\":{\"loadSession\":true,\"sessionCapabilities\":{\"list\":{}},\"promptCapabilities\":{\"embeddedContext\":true}},\"agentInfo\":{\"name\":\"fake\",\"title\":\"Fake\",\"version\":\"1\"},\"authMethods\":[{\"id\":\"login\",\"name\":\"Log in\"}~A]}"
                          (if (search "\"auth\":{\"terminal\":true}" line)
                              ",{\"id\":\"term\",\"name\":\"From a terminal\",\"type\":\"terminal\",\"args\":[\"--login\"]}"
                              ""))))
      ((equal method "authenticate") (setf *logged-in* t) (result id "{}"))
      ((equal method "session/new")
       (setf *mcp-servers* (array-after line "mcpServers"))
       ;; A project whose path says so needs a login before it opens, until one succeeds.
       (if (and (not *logged-in*) (search "needs-login" (between line "\"cwd\":\"" "\"")))
           (out "{\"jsonrpc\":\"2.0\",\"id\":~A,\"error\":{\"code\":-32000,\"message\":\"Please log in\"}}" id)
           (progn
             (result id (format nil "{\"sessionId\":\"s1\",\"modes\":{\"currentModeId\":\"ask\",\"availableModes\":[{\"id\":\"ask\",\"name\":\"Ask\"},{\"id\":\"code\",\"name\":\"Code\"}]},~A}" (options "m1")))
             (update "available_commands_update" "\"availableCommands\":[{\"name\":\"review\",\"description\":\"Review the changes\"}]"))))
      ((equal method "session/set_mode") (result id "{}"))
      ((equal method "session/set_config_option")
       (result id (format nil "{~A}" (options (between line "\"value\":\"" "\"")))))
      ((equal method "session/list")
       ;; Two pages, with one conversation of another directory.
       (let ((cwd (between line "\"cwd\":\"" "\"")))
         (result id (if (search "\"cursor\"" line)
                        (format nil "{\"sessions\":[{\"sessionId\":\"new\",\"cwd\":\"~A\",\"title\":\"Newest\",\"updatedAt\":\"2026-02-01T10:00:00Z\"}]}" cwd)
                        (format nil "{\"sessions\":[{\"sessionId\":\"old\",\"cwd\":\"~A\",\"title\":\"Fix the cart\",\"updatedAt\":\"2026-01-01T10:00:00Z\"},{\"sessionId\":\"x\",\"cwd\":\"/somewhere/else\",\"title\":\"Elsewhere\"}],\"nextCursor\":\"2\"}" cwd)))))
      ((equal method "session/load")
       (let ((session (between line "\"sessionId\":\"" "\"")))
         (if (equal session "old")
             (flet ((replay (kind text)
                      (out "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"old\",\"update\":{\"sessionUpdate\":\"~A\",\"content\":{\"type\":\"text\",\"text\":\"~A\"}}}}" kind text)))
               (replay "user_message_chunk" "is it ")
               (replay "user_message_chunk" "broken?")
               (replay "agent_message_chunk" "It was.")
               (replay "agent_message_chunk" " and more [here")
               (result id (format nil "{~A}" (options "m2"))))
             (out "{\"jsonrpc\":\"2.0\",\"id\":~A,\"error\":{\"code\":-32603,\"message\":\"Too old\"}}" id))))
      ((equal method "session/prompt") (prompt id (between line "\"text\":\"" "\"") line)))))
