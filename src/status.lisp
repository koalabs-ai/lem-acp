;;;; What each agent's own program would show: the facts it sends about the
;;;; model, the effort, the context, the cost and the tokens, kept in one
;;;; place on the session, with where each one came from and when it last
;;;; changed. The status line is built from them; M-x acp-status shows all
;;;; of them.

(in-package :lem-acp)

;;; Collecting the facts

(defstruct fact
  "A piece of information an agent sent. SOURCE says which message and key
it came from. CHANGED is the universal time it last got a value that differs
from the one before (not merely the time it was last sent again)."
  value source (changed (get-universal-time)))

(defstruct status
  "Everything SESSION's agent has sent that STATUS-TEXT and M-X ACP-STATUS
show: a table of keyword -> FACT. A key with no entry means the agent has
not sent that fact. See SET-STATUS."
  (facts (make-hash-table :test 'eq)))

(defun status-fact (session key)
  (gethash key (status-facts (session-status session))))

(defun status-value (session key)
  (let ((fact (status-fact session key)))
    (and fact (fact-value fact))))

(defun same-fact-value-p (old new)
  "Whether a new value for a fact counts as the same one OLD already was,
for CHANGED's purposes. A config option (model, mode, effort) is a fresh
object every time it is read or rebuilt, even unchanged: only its
CURRENTVALUE identifies a real change. Context carries its own previous
size for display (see NOTE-USAGE-UPDATE); that alone must not look like a
change on every later call once the size itself has settled again."
  (cond ((and (hash-table-p old) (hash-table-p new))
         (equal (ref old "currentValue") (ref new "currentValue")))
        ;; A context plist always starts with :USED; a cost or an agent's name
        ;; and version is a plain CONS, which GETF cannot read at all (it is
        ;; not a proper list) — checking the first element first, not just
        ;; LISTP, is what tells the two apart.
        ((and (consp old) (consp new) (eq :used (car old)) (eq :used (car new)))
         (and (eql (getf old :used) (getf new :used)) (eql (getf old :size) (getf new :size))))
        (t (equal old new))))

(defun set-status (session key value source)
  "Record that SESSION's agent sent VALUE for KEY, from SOURCE. Only call
this when the agent did send it: a key that is never set here is a fact the
agent never sent, and stays absent. CHANGED keeps its old time when VALUE
counts as the same as what was already there (SAME-FACT-VALUE-P), so a
resend does not look like a change."
  (let* ((table (status-facts (session-status session)))
         (old (gethash key table)))
    (setf (gethash key table)
          (make-fact :value value :source source
                     :changed (if (and old (same-fact-value-p (fact-value old) value))
                                  (fact-changed old)
                                  (get-universal-time))))))

(defun forget-status (session key)
  (remhash key (status-facts (session-status session))))

(defun tokens-from-usage (usage)
  "A plist of the token counts USAGE sends, with only the keys it has, and
only where they are real, non-negative numbers. NIL when USAGE is not an
object, or has none of them."
  (when (hash-table-p usage)
    (loop :for (key . field) :in '((:input . "inputTokens") (:output . "outputTokens")
                                   (:cached-read . "cachedReadTokens")
                                   (:cached-write . "cachedWriteTokens")
                                   (:reasoning . "reasoningTokens")
                                   (:total . "totalTokens"))
          :for value := (ref usage field)
          :when (and (realp value) (>= value 0))
          :append (list key value) :into tokens
          :finally (return (and tokens tokens)))))

(defun model-option-from-models (models)
  "MODELS is session/new's own \"models\" field (currentModelId and
availableModels), which some agents send instead of a model config option.
As a config option, so the rest of the code reads it the same way it reads
any other setting."
  (when (hash-table-p models)
    (let ((current (ref models "currentModelId"))
          (available (ref-list models "availableModels")))
      (when (or current available)
        (object "id" "model" "category" "model" "currentValue" current
                "options" (loop :for entry :in available
                                :collect (object "value" (ref entry "modelId")
                                                 "name" (ref entry "name"))))))))

(defun mode-option-from-modes (session)
  "The current mode as a config option, built from SESSION-MODE and
SESSION-MODES, for an agent that offers no \"mode\" config option (most of
them: they use session/set_mode instead, which ACP-SET-MODE already tries)."
  (let ((id (session-mode session)))
    (when id
      (object "id" "mode" "category" "mode" "currentValue" id
              "options" (loop :for entry :in (session-modes session)
                              :collect (object "value" (ref entry "id")
                                               "name" (ref entry "name")))))))

(defun note-mode (session)
  "Stamp the :MODE fact from a real config option, or else from the modes
field, whichever SESSION has. Called again after a mode change by
session/set_mode (see CHANGE-MODE-BY-ID in commands.lisp): that method's
own result confirms nothing, so nothing else would notice the change."
  (let ((option (option-of-category session "mode")))
    (cond (option (set-status session :mode option "a config option (category mode)"))
          ((session-mode session)
           (set-status session :mode (mode-option-from-modes session)
                       "the modes field of session/new")))))

(defun note-options (session)
  "Stamp the :MODEL, :EFFORT and :MODE facts that SESSION's current config
options carry. Called whenever they might have changed: the start of the
conversation, a config_option_update, and the result of changing one."
  (let ((model (option-of-category session "model"))
        (effort (option-of-category session "thought_level")))
    (when model (set-status session :model model "a config option (category model)"))
    (when effort (set-status session :effort effort "a config option (category thought_level)")))
  (note-mode session))

(defun note-models (session models)
  "MODELS is a \"models\" field (from session/new, or from the result of
changing a setting). Stamp :MODEL from it, but only when there is no real
model config option: that one always wins."
  (let ((option (model-option-from-models models)))
    (when (and option
               (not (find "model" (session-options session)
                          :key (lambda (entry) (ref entry "category")) :test #'equal)))
      (set-status session :model option "the \"models\" field of session/new"))))

(defparameter *agent-usage-kind* '(("claude" . :turn) ("opencode" . :turn))
  "Whether the \"usage\" a session/prompt result sends is for that one turn,
or a running total of the whole conversation, by a name found inside the
agent's own agentInfo.name — from what has actually been seen on the wire.
Add a row for an agent you have measured yourself, for example

  (push (cons \"my-agent\" :conversation) lem-acp:*agent-usage-kind*)

An agent that is not here is labelled plainly, \"tokens\", with no claim
either way: a total shown as a turn's own tokens would read as almost
nothing for a long conversation, which is worse than saying less.")

(defun usage-kind (session)
  (let ((name (car (status-value session :agent-info))))
    (and name
         (cdr (find-if (lambda (entry) (search (car entry) name :test #'char-equal))
                       *agent-usage-kind*)))))

(defun note-turn-usage (session turn usage)
  "USAGE is the \"usage\" field of a session/prompt result, for TURN. Not
read at all if SESSION has moved past TURN by the time the answer arrives
late (an abandoned turn): see SEND-NOW, which also forgets the last turn's
own tokens before a new one starts, so they cannot outlive it."
  (when (= turn (session-turn session))
    (let ((tokens (tokens-from-usage usage)))
      (when tokens
        (case (usage-kind session)
          (:conversation
           (set-status session :conversation-tokens tokens
                       "the result of session/prompt: usage (its own running total)"))
          (:turn
           (set-status session :turn-tokens (list* :kind :turn tokens)
                       "the result of session/prompt: usage"))
          (t
           (set-status session :turn-tokens (list* :kind :unknown tokens)
                       "the result of session/prompt: usage (not known to be per turn)")))))))

(defun note-agent-info (session info)
  "INFO is the \"agentInfo\" of an initialize result: the agent's own name
and version, which may differ from the program the user chose."
  (when (hash-table-p info)
    (let ((name (ref info "name")) (version (ref info "version")))
      (when (or (stringp name) (stringp version))
        (set-status session :agent-info
                    (cons (and (stringp name) name) (and (stringp version) version))
                    "the result of initialize: agentInfo")))))

(defun note-usage-update (session update)
  "UPDATE is a usage_update notification: context, and, when the agent sends
them there too, the cost, the tokens of the whole conversation and the
rate-limit state. Each is read on its own: one missing must not erase
another that a later update, without it, still carries."
  (let ((used (ref update "used")) (size (ref update "size")))
    (when (and (realp used) (>= used 0) (realp size) (plusp size))
      (let* ((old (status-value session :context))
             (was (cond ((null old) nil)
                        ((/= (getf old :size) size) (getf old :size))
                        (t (getf old :was)))))
        (set-status session :context (list :used used :size size :was was)
                    "usage_update (used, size)"))))
  (let ((cost (ref update "cost")))
    (when (hash-table-p cost)
      (let ((amount (ref cost "amount")) (currency (ref cost "currency")))
        (when (and (realp amount) (>= amount 0) (stringp currency))
          (set-status session :cost (cons amount currency) "usage_update.cost")))))
  (let ((tokens (tokens-from-usage (ref update "cumulativeUsage"))))
    (when tokens
      (set-status session :conversation-tokens tokens "usage_update.cumulativeUsage")))
  (let ((rate (ref update "_meta" "_claude/rateLimit")))
    (when (hash-table-p rate)
      (let ((rate-status (ref rate "status")))
        (when (stringp rate-status)
          (set-status session :rate-limit
                      (list :status (short-text rate-status)
                            :resets-at (let ((r (ref rate "resetsAt")))
                                         (and (realp r) (>= r 0) (floor r)))
                            :type (and (stringp (ref rate "rateLimitType"))
                                      (short-text (ref rate "rateLimitType")))
                            ;; Parsed JSON booleans come back as plain T or NIL.
                            :overage-p (and (ref rate "isUsingOverage") t))
                      "usage_update._meta._claude/rateLimit"))))))

(defun note-title (session update)
  (let ((title (ref update "title")))
    (when (stringp title)
      (set-status session :title title "session_info_update.title"))))

(defun note-session-update (session kind update)
  "Record any status facts that this session/update notification carries.
Independent of what ON-NOTIFICATION itself does with KIND: a shape it does
not match yet is simply not read here either, never an error."
  (handler-case
      (cond ((equal kind "usage_update") (note-usage-update session update))
            ((equal kind "config_option_update") (note-options session))
            ((equal kind "current_mode_update") (note-mode session))
            ((equal kind "session_info_update") (note-title session update)))
    (error () nil)))

(defun note-change-result (session result)
  "RESULT is the answer to changing a setting: read it the same way as the
start of the conversation, in case it confirms a new model or mode."
  (note-options session)
  (note-models session (ref result "models")))

(defun adjoin-model-option (session options)
  "OPTIONS (SESSION-OPTIONS), with the model added when it is only known from
the \"models\" field of session/new, so M-x acp-set-option can offer it too,
and M-x acp-cd carry it."
  (let ((option (status-value session :model)))
    (if (and option
             (not (find "model" options :key (lambda (entry) (ref entry "category"))
                                        :test #'equal)))
        (cons option options)
        options)))

(defun send-setting (session id value on-result on-error)
  "Ask SESSION's agent to set its setting ID to VALUE, the way it offers to:
session/set_config_option, or session/set_model for a model known only from
a \"models\" field, which nothing in the published protocol otherwise lets
one change. ON-RESULT and ON-ERROR are the request's own callbacks."
  (if (find id (session-options session) :key (lambda (o) (ref o "id")) :test #'equal)
      (set-option (session-agent session) (session-id session) id value on-result on-error)
      (let ((current (status-value session :model)))
        (if (and current (equal id (ref current "id")))
            (set-model (session-agent session) (session-id session) value
                       (lambda (result)
                         ;; It confirms nothing ({}): set the value ourselves,
                         ;; keeping the choices already known.
                         (set-status session :model
                                     (object "id" id "category" "model" "currentValue" value
                                             "options" (ref-list current "options"))
                                     (fact-source (status-fact session :model)))
                         (funcall on-result result))
                       on-error)
            (set-option (session-agent session) (session-id session) id value
                        on-result on-error)))))

(defun change-model (session model-id &optional user-chosen)
  "Change SESSION's model to MODEL-ID, through a real config option when
there is one, else through session/set_model. USER-CHOSEN as in
CHANGE-OPTION."
  (let ((real (option-of-category session "model")))
    (cond (real (change-option session (ref real "id") model-id user-chosen))
          (t (incf (session-settings-pending session))
             (send-setting session "model" model-id
                           (lambda (result)
                             (declare (ignore result))
                             (decf (session-settings-pending session))
                             (when user-chosen
                               (setf (session-chosen-options session)
                                     (cons (cons "model" model-id)
                                           (remove "model" (session-chosen-options session)
                                                   :key #'car :test #'equal)))))
                           (lambda (code message data)
                             (decf (session-settings-pending session))
                             (funcall (on-error session "The change of settings")
                                      code message data)))))))

;;; Numbers, money and time, as the status line shows them

(defun tenths (n unit)
  "N/UNIT with one decimal, rounded half up — not CL's ROUND, which rounds
a half to the nearest even digit and would show 1050 and 1150 by two
different rules — or none when it is a whole number. N and UNIT are exact
(an integer or a ratio), so this never drifts from float error either."
  (let ((tenths (floor (+ (/ (* 10 n) unit) 1/2))))
    (if (zerop (mod tenths 10))
        (format nil "~D" (truncate tenths 10))
        (format nil "~D.~D" (truncate tenths 10) (mod tenths 10)))))

(defun short-number (n)
  "N as a short count: 980, 24k, 1.2M. The boundary for each unit is where
rounding to one decimal would already reach 1000 of it (999950, not
1000000): 999,999 reads 1M, never \"1000k\"."
  (let ((n (round n)))
    (cond ((< n 1000) (format nil "~D" n))
          ((< n 999950) (format nil "~Ak" (tenths n 1000)))
          (t (format nil "~AM" (tenths n 1000000))))))

(defun short-text (string &optional (width 24))
  "STRING, read defensively: one line, and no wider than WIDTH, in case an
agent ever sends something far stranger than the short code or word
expected here (a rate limit's status, a cost's currency)."
  (let ((one (one-line string)))
    (subseq one 0 (min width (length one)))))

(defun money (amount currency)
  "AMOUNT in CURRENCY, as the status line shows a cost: $0.45, <$0.01, 0.45
EUR. CURRENCY is read defensively (SHORT-TEXT), in case an agent ever sends
something stranger than a code."
  (let* ((currency (and (stringp currency) (plusp (length currency)) (short-text currency 8)))
         (usd-p (or (null currency) (string-equal currency "USD"))))
    (cond ((zerop amount) (if usd-p "$0" (format nil "0 ~A" currency)))
          ((< 0 amount 0.01) (if usd-p "<$0.01" (format nil "<0.01 ~A" currency)))
          (usd-p (format nil "$~,2F" amount))
          (t (format nil "~,2F ~A" amount currency)))))

(defun format-duration (seconds)
  "SECONDS as minutes:seconds, such as 0:12 or 1:05."
  (multiple-value-bind (minutes rest) (floor (max 0 (round seconds)) 60)
    (format nil "~D:~2,'0D" minutes rest)))

(defun clock-text (universal-time)
  (multiple-value-bind (s m h) (decode-universal-time universal-time)
    (format nil "~2,'0D:~2,'0D:~2,'0D" h m s)))

(defconstant +unix-epoch+ (encode-universal-time 0 0 0 1 1 1970 0)
  "ACP sends times as seconds since 1970; Lisp counts from 1900.")

(defun clock-text-unix (unix-time)
  "UNIX-TIME (already a non-negative integer: NOTE-USAGE-UPDATE floors and
rejects anything else before this is ever called), with its date: a
seven-day limit can reset days from now, not merely at a time of day."
  (multiple-value-bind (s m h date month year)
      (decode-universal-time (+ unix-time +unix-epoch+))
    (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D" year month date h m s)))

;;; The status line

(defparameter *status-parts*
  '(:state :mode :model :effort :context :meter :turn-tokens :cost :plan)
  "The parts of the status line, in the order they are shown. The plan is
last, being the longest; :METER, right after :CONTEXT, is drawn next to it
with no separator.")

(defparameter *status-priority-order*
  '(:context :turn-tokens :effort :mode :cost :plan :meter)
  "The order the parts are tried once the line must be built up to fit a
width, most important first: how much room is left, and of what, matters
more than the agent's own settings for this turn, which matter more than
what it cost, then the plan, and last the meter, which only draws the
context again. Each is added in its own longest form if that fits; else,
for the context, the tokens and the plan, its shorter form, if that fits;
else left out — trying the next, less important one regardless, since
leaving one out can still make room for it. The state and the model are
not on this list: they are always shown. When they do not fit together the
working animation leaves first, and then the model is cut in the middle,
progressively narrower (see STATUS-LINE).")

(defparameter *status-short-model-chars* '(12 8 5)
  "Widths tried, in order, when the model's own name must be cut in the
middle (see SHORTEN-MIDDLE) to fit a narrow line: not one fixed width,
since a very narrow window needs it smaller still.")

(defun shorten-middle (text width)
  "TEXT, cut in the middle with an ellipsis, to about WIDTH columns — not
characters: a wide character (for example, in Japanese) counts for two."
  (if (<= (string-width text) width)
      text
      (let* ((keep (max 0 (1- width)))
             (head-width (ceiling keep 2))
             (tail-width (- keep head-width))
             (head-end (or (wide-index text head-width) (length text)))
             (tail-start (loop :for i :from 0 :to (length text)
                               :when (<= (string-width text :start i) tail-width)
                               :return i
                               :finally (return (length text)))))
        (format nil "~A…~A" (subseq text 0 head-end) (subseq text tail-start)))))

(defun state-fragment (session &optional plain)
  "The state, with the messages and hunks that wait. PLAIN leaves the
working animation out, for a narrow line."
  (format nil "~A~@[, ~D waiting~]~@[, ~D hunk~:P waiting~]"
          (cond ((session-questions session) "needs an answer")
                ((session-cancelled-p session) "stopping")
                (t (working-text session plain)))
          (and (session-waiting session) (length (session-waiting session)))
          (let ((n (pending-hunk-count))) (and (plusp n) n))))

(defun option-fragment (session key)
  (let ((fact (status-fact session key)))
    (and fact (short-name (option-value-name (fact-value fact))))))

(defun mode-fragment (session) (option-fragment session :mode))

(defun model-fragment (session &optional width)
  "The model's name, its provider and its comment stripped
(STRIP-PROVIDER-AND-COMMENT) — always, never SHORT-NAME's own looser cut
to 24, which would shorten a long name even with room on the line to
spare. With WIDTH (a column count), also cut in the middle
(SHORTEN-MIDDLE) to that many columns: the narrow-window case, once the
state and the model together do not already fit."
  (let ((fact (status-fact session :model)))
    (and fact
         (let ((name (strip-provider-and-comment (option-value-name (fact-value fact)))))
           (if width (shorten-middle name width) name)))))

(defun effort-fragment (session)
  "Like OPTION-FRAGMENT, but \"default\" is left out: it says nothing a user
does not already assume."
  (let ((fact (status-fact session :effort)))
    (when fact
      (let ((name (option-value-name (fact-value fact))))
        (unless (string-equal name "default")
          (short-name name))))))

(defun context-words (context)
  "CONTEXT (a plist :USED :SIZE :WAS), in the short words the line and
M-x acp-status both use: \"24k/200k 12%\"."
  (format nil "~A/~A ~D%" (short-number (getf context :used)) (short-number (getf context :size))
          (min 100 (round (* 100 (getf context :used)) (getf context :size)))))

(defun context-words-exact (context)
  "CONTEXT, with its own exact figures, and whether the size itself just
changed (an agent can report a bigger context mid-conversation): the
screen for checking us against the agent, not the line."
  (format nil "~A (~D of ~D)~@[, was ~A~]"
          (context-words context) (getf context :used) (getf context :size)
          (and (getf context :was) (short-number (getf context :was)))))

(defun context-percent (context)
  (min 100 (round (* 100 (getf context :used)) (getf context :size))))

(defun meter-fragment (session)
  (let ((context (status-value session :context)))
    (and context (usage-bar-text (context-percent context)))))

(defun plan-fragment (session &optional short)
  "The plan with its step in progress, or with SHORT only how far it is."
  (let ((entries (session-plan-entries session)))
    (and entries (if short (plan-title entries) (style-plan-summary session)))))

(defun context-fragment (session &optional percent-only)
  (let ((context (status-value session :context)))
    (and context
         (if percent-only
             (format nil "~D%" (min 100 (round (* 100 (getf context :used)) (getf context :size))))
             (context-words context)))))

(defun cost-fragment (session)
  (let ((cost (status-value session :cost)))
    (when cost (money (car cost) (cdr cost)))))

(defun raw-tokens-text (tokens)
  "Every count TOKENS has, exactly as the agent sent it, under its own key
in the protocol: the screen for checking us against the agent, not the
line, which rounds and folds the cache into the input."
  (format nil "~{~A~^, ~}"
          (loop :for (key . field) :in '((:input . "inputTokens") (:output . "outputTokens")
                                         (:cached-read . "cachedReadTokens")
                                         (:cached-write . "cachedWriteTokens")
                                         (:reasoning . "reasoningTokens")
                                         (:total . "totalTokens"))
                :for value := (getf tokens key)
                :when value
                :collect (format nil "~A: ~D" field value))))

(defun tokens-line-text (tokens label &optional short)
  "TOKENS (a plist with :INPUT, :OUTPUT and so on, exactly what
TOKENS-FROM-USAGE keeps), worded the way the line shows them: LABEL, the
input with any cached part folded in and named, and the output; or, with
SHORT, the total alone. The cache is only added into \"in\" when doing so
still agrees with the agent's own total — an agent whose totalTokens
already counts the cache must not have it counted twice."
  (let* ((input (or (getf tokens :input) 0))
         (out (getf tokens :output))
         (cached (+ (or (getf tokens :cached-read) 0) (or (getf tokens :cached-write) 0)))
         (total (getf tokens :total))
         (cache-already-in-total (and total out (= total (+ input out))))
         (in-total (if cache-already-in-total input (+ input cached))))
    (cond (short (let ((shown (or total (and out (+ in-total out)))))
                   (and shown (format nil "~A ~A" label (short-number shown)))))
          ((and (plusp in-total) out)
           (format nil "~A ~A in~@[ (~A cached)~] · ~A out"
                   label (short-number in-total)
                   (and (not cache-already-in-total) (plusp cached) (short-number cached))
                   (short-number out)))
          (total (format nil "~A ~A" label (short-number total))))))

(defun turn-tokens-fragment (session &optional short)
  "The tokens for the line: the turn's own, if the agent sent them,
labelled \"turn\" only when it is known to send them that way
(*AGENT-USAGE-KIND*), or \"tokens\" with no claim either way; or, when
there are none (an agent, such as a models-only one, that only ever sends
a running total), the conversation's own total instead, labelled plainly
\"conversation\": some figure of tokens matters more than showing nothing,
even one that is not for this turn alone.
With SHORT, the total alone (the narrow-window case). M-x acp-status lists
every count on its own, with the agent's own key (RAW-TOKENS-TEXT)."
  (let ((tokens (status-value session :turn-tokens)))
    (if tokens
        (tokens-line-text tokens (if (eq :turn (getf tokens :kind)) "turn" "tokens") short)
        (let ((conversation (status-value session :conversation-tokens)))
          (when conversation (tokens-line-text conversation "conversation" short))))))

(defun join-status-parts (chosen)
  "The line for CHOSEN, a plist of part to text, in *STATUS-PARTS*' order."
  (let ((line "")
        (previous nil))
    (dolist (part *status-parts*)
      (let ((text (getf chosen part)))
        (when (and text (string/= "" text))
          (setf line (cond ((null previous) text)
                           ((and (eq part :meter) (eq previous :context))
                            (format nil "~A ~A" line text))
                           (t (format nil "~A · ~A" line text)))
                previous part))))
    (format nil " ~A " line)))

(defun status-line (session &optional width)
  "SESSION's status line: the state and the model always, then the parts of
*STATUS-PRIORITY-ORDER* — each is added in its own longest form if that
fits WIDTH; else its shorter form, if it has one and that fits; else left
out, trying the next one regardless (leaving a part out can still make room
for a less important one). When the state and the model alone do not fit,
the working animation is left out; when that is not enough either, the
model is cut in the middle (SHORTEN-MIDDLE), progressively narrower
(*STATUS-SHORT-MODEL-CHARS*); it is never left out. Built up, not down:
nothing already added is ever taken away once a later, less important part
has its own turn. Counted in columns, not characters (STRING-WIDTH), since
a wide one (for example, in Japanese) counts for two. With no WIDTH, every
part shows in full."
  (let* ((state (state-fragment session))
         (model-full (model-fragment session))
         (chosen (list :state state :model model-full)))
    (flet ((fits-p (parts)
             (or (null width) (<= (string-width (join-status-parts parts)) width))))
      (unless (fits-p chosen)
        (setf (getf chosen :state) (state-fragment session t))
        (when (and model-full (not (fits-p chosen)))
          (loop :for chars :in *status-short-model-chars*
                :do (setf (getf chosen :model) (model-fragment session chars))
                :until (fits-p chosen))))
      (dolist (key *status-priority-order*)
        (multiple-value-bind (full short)
            (ecase key
              (:context (values (context-fragment session) (context-fragment session t)))
              (:turn-tokens (values (turn-tokens-fragment session) (turn-tokens-fragment session t)))
              (:effort (effort-fragment session))
              (:mode (mode-fragment session))
              (:cost (cost-fragment session))
              (:plan (values (plan-fragment session) (plan-fragment session t)))
              ;; Only ever next to the number it draws.
              (:meter (and (getf chosen :context) (meter-fragment session))))
          (dolist (text (list full short))
            (when (and text (fits-p (list* key text chosen)))
              (setf chosen (list* key text chosen))
              (return))))))
    (join-status-parts chosen)))

(defun status-summary (session width)
  "SESSION's status, as plain text that fits in WIDTH columns: the model and
the tokens lem-acp knows, for M-x acp-list and the grid to show beside each
conversation. Drops parts the same way the modeline does; if the state and
the model alone are still wider than WIDTH, it is cut, the way a row of
M-x acp-list is (also in columns, not characters)."
  (let ((text (string-trim " " (status-line session width))))
    (if (< width (string-width text))
        (subseq text 0 (or (wide-index text width) (length text)))
        text)))

;;; M-x acp-status: everything known, and what the agent's own program adds

(defparameter *agent-own-facts*
  '(("claude" . ("limit percentages, from /usage" "tokens of the whole conversation, from /usage"
                 "a breakdown of the context, from /context"))
    ("opencode" . ("speed, in tokens per second" "tokens of the whole conversation, from opencode stats"
                   "the status of its MCP servers"))
    ("goose" . ("nothing beyond the model and the mode: its own context meter does not move either"))
    ("gemini" . ("quota, from /stats" "the context, hidden by default"))
    ("kimi" . ("quota, from /usage")))
  "What each agent's own program shows beyond what ACP carries, keyed by the
name in *AGENTS*. Add your own row for an agent of your own, for example

  (push (cons \"my-agent\" (list \"its own context size, shown nowhere else\")) lem-acp:*agent-own-facts*)

An agent with no row here reads \"nothing is known\", not a guess.")

(defun agent-own-lines (session)
  "What SESSION's agent's own program shows beyond ACP, or NIL when there is
no entry for it in *AGENT-OWN-FACTS*."
  (cdr (assoc (session-name session) *agent-own-facts* :test #'string-equal)))

(defun rate-limit-text (rate)
  (format nil "~A~@[, resets ~A~]~@[ (~A)~]~:[~;, using overage~]"
          (getf rate :status) (and (getf rate :resets-at) (clock-text-unix (getf rate :resets-at)))
          (getf rate :type) (getf rate :overage-p)))

(defun turn-tokens-screen-label (session)
  "What to call SESSION's :turn-tokens fact on M-x acp-status: \"Turn\" only
when the agent is known to send them that way (*AGENT-USAGE-KIND*);
otherwise the same neutral wording the line itself already uses, so the
screen never claims more than the line does for the very same fact."
  (let ((tokens (status-value session :turn-tokens)))
    (if (and tokens (eq :turn (getf tokens :kind)))
        "Turn"
        "Tokens (the agent does not say of what)")))

(defun describe-fact (session key label formatter &optional working-note)
  "One line of M-x acp-status, always written as two: LABEL and its value
(through FORMATTER), where it came from and when it last changed; or, when
the agent has not sent it, that it was not sent, still as two lines — a
fact arriving or leaving must only ever replace its own two lines, never
grow or shrink the whole screen by one, which would otherwise move every
line below it and leave the cursor on the wrong one of a live redraw.
WORKING-NOTE, given, replaces the \"not sent\" wording while SESSION is
still working on the turn this fact would come from: not sent yet is not
the same claim as never sent."
  (let ((fact (status-fact session key)))
    (cond (fact
           (format nil "~A: ~A~%    (~A, changed ~A)"
                   label (funcall formatter (fact-value fact))
                   (fact-source fact) (clock-text (fact-changed fact))))
          ((and working-note (eq :working (session-state session)))
           (format nil "~A: ~A~%    (not sent yet)" label working-note))
          (t (format nil "~A: not sent by ~A over ACP~%    (not sent)"
                    label (session-name session))))))

(defun status-note (session frozen-p)
  "A note for M-x acp-status's own first line: that the conversation has
ended, or, failing that, that the screen is frozen (ACP-STATUS-FREEZE) —
in that order, since a frozen screen of an ended conversation should still
say so. NIL when neither applies."
  (cond ((not (session-open-p session)) "the conversation has ended")
        (frozen-p "frozen: press f, or M-x acp-status again, to update it once more")))

(defun acp-status-text (session &optional note)
  "EVERYTHING known about SESSION: the facts that matter most — the
model, the tokens of the turn and of the conversation, the context — first,
then the rest, then what the agent's own program shows that ACP does not.
Its first lines say plainly what this can carry: the title an agent sends
can be the user's own first message, word for word, and the session id and
the project's folder (in the buffer's own name) are both in here too. NOTE,
given (STATUS-NOTE), is shown there too."
  (with-output-to-string (out)
    (format out "~A, conversation ~A~@[ (~A)~]~%" (session-name session)
            (or (session-id session) "(not opened yet)") note)
    (format out "This may show the user's first message as the title, and the project's~%")
    (format out "folder name in the buffer above: read before pasting it anywhere.~%~%")
    (write-line (describe-fact session :model "Model" #'option-value-name) out)
    (write-line (describe-fact session :turn-tokens (turn-tokens-screen-label session)
                               #'raw-tokens-text "not known yet, the turn is not over")
                out)
    (write-line (describe-fact session :conversation-tokens "Conversation" #'raw-tokens-text) out)
    (write-line (describe-fact session :context "Context" #'context-words-exact) out)
    (write-line (describe-fact session :agent-info "Agent"
                               (lambda (info) (format nil "~A~@[, version ~A~]"
                                                      (or (car info) (session-name session))
                                                      (cdr info))))
                out)
    (write-line (describe-fact session :title "Title" #'identity) out)
    (write-line (describe-fact session :mode "Mode" #'option-value-name) out)
    (write-line (describe-fact session :effort "Effort" #'option-value-name) out)
    (write-line (describe-fact session :cost "Cost" (lambda (cost) (money (car cost) (cdr cost))))
                out)
    (write-line (describe-fact session :rate-limit "Rate limit" #'rate-limit-text) out)
    (let ((lines (agent-own-lines session)))
      (if lines
          (progn
            (format out "~%~A's own program also shows, and does not send over ACP:~%"
                    (session-name session))
            (dolist (line lines) (format out "- ~A~%" line)))
          (format out "~%Nothing is known about what ~A's own program shows.~%"
                  (session-name session))))))

(defparameter *status-redraw-interval* 500
  "Milliseconds between redraws of M-x acp-status, while it is shown.")

(define-major-mode acp-status-mode () (:name "ACP Status" :keymap *acp-status-mode-keymap*)
  (setf (variable-value 'highlight-line :buffer (current-buffer)) nil))

(define-key *acp-status-mode-keymap* "f" 'acp-status-freeze)

(defun status-buffer-name (session)
  (format nil "*acp status: ~A*" (buffer-name (session-buffer session))))

(defun redraw-status-buffer (buffer session)
  "Redraw BUFFER only when SESSION's facts actually produced different
text: a key press or a copy, mid-read, is not interrupted by a tick that
changed nothing. When it does redraw, every point showing BUFFER (its own,
and every window's) stays on the same line and column, not at the top —
only the command itself, opening it, does that."
  (let ((text (acp-status-text session (status-note session (buffer-value buffer 'status-frozen)))))
    (unless (equal text (buffer-value buffer 'status-text))
      (let ((marks (mapcar (lambda (point)
                             (list point (line-number-at-point point) (point-column point)))
                           (list-points buffer)))
            (*inhibit-read-only* t))
        (erase-buffer buffer)
        (insert-string (buffer-point buffer) text)
        (setf (buffer-value buffer 'status-text) text)
        (setf (buffer-read-only-p buffer) t)
        (buffer-unmark buffer)
        (dolist (mark marks)
          (destructuring-bind (point line column) mark
            (move-to-line point (min line (buffer-nlines buffer)))
            (move-to-column point column)))))))

(defun stop-status-timer (buffer)
  (let ((timer (buffer-value buffer 'status-timer)))
    (when timer
      (stop-timer timer)
      (setf (buffer-value buffer 'status-timer) nil))))

(define-command acp-status-freeze () ()
  "Stop this screen updating itself, so its text can be selected and copied
without changing underneath. M-x acp-status, again, starts it over."
  (let* ((buffer (current-buffer))
         (session (buffer-value buffer 'status-session)))
    (setf (buffer-value buffer 'status-frozen) t)
    (stop-status-timer buffer)
    (when session (redraw-status-buffer buffer session))))

(define-command acp-status () ()
  "Show everything lem-acp knows about this conversation: each fact, its
value, where it came from and when it last changed, and under that, what
this agent's own program shows that the protocol does not carry. Sends
nothing to the agent. Updates on its own while it is shown; f stops that,
to select or copy the text without it changing underneath. Also works from
within the status screen itself, for the same conversation."
  (let* ((session (or (buffer-session (current-buffer))
                      (buffer-value (current-buffer) 'status-session)
                      (editor-error "This is not a conversation with an agent")))
         (name (status-buffer-name session))
         (buffer (or (get-buffer name) (make-buffer name :enable-undo-p nil))))
    (setf (buffer-value buffer 'status-session) session)
    (setf (buffer-value buffer 'status-frozen) nil)
    (redraw-status-buffer buffer session)
    ;; Only after switching: ACP-STATUS-MODE sets the major mode of
    ;; (CURRENT-BUFFER), which must be this new buffer, never the chat's.
    (switch-to-window (pop-to-buffer buffer))
    (acp-status-mode)
    (add-hook (variable-value 'kill-buffer-hook :buffer buffer) 'stop-status-timer)
    (unless (buffer-value buffer 'status-timer)
      (setf (buffer-value buffer 'status-timer)
            (start-timer (make-timer (lambda ()
                                       (cond ((not (get-buffer-windows buffer))
                                              (stop-status-timer buffer))
                                             (t (redraw-status-buffer buffer session)
                                                (unless (session-open-p session)
                                                  (stop-status-timer buffer)))))
                                     :name "acp-status")
                         *status-redraw-interval* :repeat t)))
    ;; A fresh look always starts at the top; a live update, above, never moves it.
    (buffer-start (current-point))))
