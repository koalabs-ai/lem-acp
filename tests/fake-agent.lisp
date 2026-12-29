;;;; A scripted agent for the tests: sbcl --script fake-agent.lisp
;;;;
;;;; It uses no libraries, so it starts at once. The prompt says what to do:
;;;;   hello       two chunks of text          unicode     text outside ASCII
;;;;   slow        waits until it is cancelled  tool        a tool call with a diff
;;;;   permission  asks before running ls       die         exits in the middle
;;;;   garbage     prints lines that are not messages
;;;;   fail        answers with an error        unknown     sends things ACP does not have
;;;;   read PATH / write PATH   uses the files of the editor
;;;;   many        300 chunks

(setf sb-impl::*default-external-format* :utf-8)
(defvar *in* (sb-sys:make-fd-stream 0 :external-format :utf-8 :buffering :full))
(defvar *out* (sb-sys:make-fd-stream 1 :output t :input nil :external-format :utf-8 :buffering :full))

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

(defun update (kind rest &rest arguments)
  (out "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s1\",\"update\":{\"sessionUpdate\":\"~A\",~?}}}"
       kind rest arguments))

(defun say (text)
  (update "agent_message_chunk" "\"content\":{\"type\":\"text\",\"text\":\"~A\"}" text))

(defun result (id json) (out "{\"jsonrpc\":\"2.0\",\"id\":~A,\"result\":~A}" id json))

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

(defun prompt (id text)
  (flet ((is (word) (eql 0 (search word text))))
    (cond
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
      ((is "tool")
       (update "tool_call" "\"toolCallId\":\"t1\",\"title\":\"Edit a.txt\",\"kind\":\"edit\",\"status\":\"pending\"")
       (say "after the tool")
       (update "tool_call_update" "\"toolCallId\":\"t1\",\"status\":\"completed\",\"content\":[{\"type\":\"diff\",\"path\":\"/tmp/a.txt\",\"oldText\":\"one\\ntwo\\nthree\",\"newText\":\"one\\nTWO\\nthree\"}]")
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

(loop
  (let* ((line (next))
         (method (method-of line))
         (id (id-of line)))
    (cond
      ((equal method "initialize")
       (result id "{\"protocolVersion\":1,\"agentCapabilities\":{\"promptCapabilities\":{\"embeddedContext\":true}},\"agentInfo\":{\"name\":\"fake\",\"title\":\"Fake\",\"version\":\"1\"}}"))
      ((equal method "session/new")
       (result id "{\"sessionId\":\"s1\",\"modes\":{\"currentModeId\":\"ask\",\"availableModes\":[{\"id\":\"ask\",\"name\":\"Ask\"},{\"id\":\"code\",\"name\":\"Code\"}]}}")
       (update "available_commands_update" "\"availableCommands\":[{\"name\":\"review\",\"description\":\"Review the changes\"}]"))
      ((equal method "session/set_mode") (result id "{}"))
      ((equal method "session/prompt") (prompt id (between line "\"text\":\"" "\""))))))
