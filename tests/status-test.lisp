(uiop:define-package :lem-acp/tests/status-test
  (:use :cl :rove :lem-acp :lem-acp/client :lem-acp/tests/chat-test)
  (:import-from :lem-acp/tests/client-test
                :*fake-agent*))
(in-package :lem-acp/tests/status-test)

;;; A session whose project asks the fake agent for the "models-only" shape:
;;; no model config option, only the "models" field of session/new, and a
;;; refusal of session/set_config_option for "model" (session/set_model is
;;; the one that works for it).

(defun call-with-models-only-session (function)
  (lem-fake-interface:with-fake-interface ()
    (lem/common/timer:with-timer-manager (make-instance 'lem-core::lem-timer-manager)
      (uiop:with-temporary-file (:pathname marker)
        (let* ((directory (uiop:ensure-directory-pathname
                           (format nil "~A-models-only-project" (uiop:native-namestring marker))))
               (session nil))
          (ensure-directories-exist directory)
          (unwind-protect
               (progn
                 (setf session (lem-acp::open-session "fake" *fake-agent*
                                                       (uiop:native-namestring directory)
                                                       #'lem-acp::start-new))
                 (run-events (state-p session :ready))
                 (funcall function session))
            (when session
              (lem-acp::close-session session)
              (lem:delete-buffer (lem-acp::session-buffer session)))
            (uiop:delete-directory-tree directory :validate t)))))))

(defmacro with-models-only-session ((session) &body body)
  `(call-with-models-only-session (lambda (,session) ,@body)))

(defmacro with-turn-session ((session) &body body)
  "WITH-SESSION, but *AGENT-USAGE-KIND* calls \"fake\" a normal, per-turn
agent for the duration — most tests here are not about telling that apart
from a running total, which has its own tests below."
  `(let ((lem-acp:*agent-usage-kind* (acons "fake" :turn lem-acp:*agent-usage-kind*)))
     (with-session (,session) ,@body)))

;;; Numbers, money and time

(deftest short-numbers
  (ok (equal "980" (lem-acp::short-number 980)))
  (ok (equal "24k" (lem-acp::short-number 24000)))
  (ok (equal "1.2k" (lem-acp::short-number 1200)))
  (ok (equal "1.2M" (lem-acp::short-number 1200000)))
  (ok (equal "200k" (lem-acp::short-number 200000)))
  (testing "the boundary where rounding would reach 1000 of a unit uses the next one"
    (ok (equal "1M" (lem-acp::short-number 999999)))
    (ok (equal "1M" (lem-acp::short-number 999950)))
    (ok (equal "999.9k" (lem-acp::short-number 999949))))
  (testing "a half rounds the same way either side, not to the nearest even digit"
    (ok (equal "1.1k" (lem-acp::short-number 1050)))
    (ok (equal "1.2k" (lem-acp::short-number 1150)))))

(deftest money-text
  (ok (equal "$0.45" (lem-acp::money 0.449146 "USD")))
  (ok (equal "$0" (lem-acp::money 0 "USD")))
  (ok (equal "<$0.01" (lem-acp::money 0.0001 "USD")))
  (ok (equal "0.45 EUR" (lem-acp::money 0.45 "EUR")))
  (testing "a currency with a line break in it is read defensively"
    (let ((text (lem-acp::money 1.5 (format nil "a very long currency~%code"))))
      (ok (not (find #\Newline text)))
      (ok (< (length text) 20)))))

(deftest duration-text
  (ok (equal "0:12" (lem-acp::format-duration 12)))
  (ok (equal "1:05" (lem-acp::format-duration 65))))

(deftest model-fragment-shows-the-full-name-with-room-cuts-it-in-the-middle-without
  (with-session (session)
    ;; Long enough that SHORT-NAME's own, looser cut to 24 characters would
    ;; already shorten it, with "...", even though the line has room to spare.
    (setf (lem-acp::session-options session)
          (list (object "id" "model" "category" "model" "currentValue" "x"
                        "options" (list (object "value" "x"
                                                "name" "This Is A Very Long Model Name Indeed")))))
    (lem-acp::note-options session)
    (ok (equal "This Is A Very Long Model Name Indeed" (lem-acp::model-fragment session)))
    (let ((short (lem-acp::model-fragment session 12)))
      ;; Cut from the full name: its own first letters survive, not what
      ;; SHORT-NAME alone would have left ("This Is A Very Long Mod...").
      (ok (uiop:string-prefix-p "This" short))
      (ok (not (search "..." short))))))

(deftest shortening-a-model-s-name-in-the-middle
  (ok (equal "Small" (lem-acp::shorten-middle "Small" 12)) "short enough already: unchanged")
  (let ((short (lem-acp::shorten-middle "GLM-5.3 Flash" 10)))
    (ok (= 10 (length short)))
    (ok (search "…" short))
    (ok (uiop:string-prefix-p "GLM" short))
    (ok (uiop:string-suffix-p short "ash"))))

;;; A width is columns, not characters — a wide one (Japanese, here) counts
;;; for two, both in SHORTEN-MIDDLE and in the line's own fit check.

(deftest wide-characters-count-double-when-fitting-the-line
  (with-session (session)
    (setf (lem-acp::session-options session)
          (list (object "id" "model" "category" "model" "currentValue" "x"
                        "options" (list (object "value" "x" "name" "日本語のモデル名")))))
    (lem-acp::note-options session)
    (let ((line (lem-acp::status-text session 40)))
      (ok (<= (lem:string-width line) 40))
      ;; A character count instead would have let a line this wide through.
      (ok (< (length line) (lem:string-width line))))))

;;; The status line: each fact only when it was sent

(deftest nothing-sent-yet-shows-only-the-plain-facts
  (with-session (session)
    (let ((line (lem-acp::status-text session)))
      (ok (search "ready" line))
      (ok (search "Ask" line))
      (ok (search "Small" line))
      ;; Not sent yet: no context, cost or tokens to show.
      (ok (not (search "%" line)))
      (ok (not (search "$" line))))))

(deftest rich-facts-reach-the-status-line-and-acp-status
  (with-turn-session (session)
    (say session "status-rich")
    (let ((line (lem-acp::status-text session)))
      (ok (search "24k/200k 12%" line))
      (ok (search "turn 1.2k in · 350 out" line))
      (ok (search "$0.45" line)))
    (let ((full (lem-acp::acp-status-text session)))
      (ok (search "Fix the cart" full))
      (ok (search "Context: 24k/200k 12%" full))
      (ok (search "Conversation: inputTokens: 50000, outputTokens: 9000, totalTokens: 59000" full))
      (ok (search "Turn: inputTokens: 1200, outputTokens: 350, totalTokens: 1550" full))
      (ok (search "$0.45" full))
      (ok (search "allowed" full))
      (ok (search "seven_day" full))
      (ok (search "fake" full))
      (ok (search "version 1" full))
      (testing "privacy: the first lines say what this screen can carry"
        (ok (search "first message as the title" full))
        (ok (search "folder name in the buffer" full))))))

(deftest a-fact-not-sent-is-absent-not-zero
  (with-session (session)
    (let ((full (lem-acp::acp-status-text session)))
      (ok (search "Cost: not sent by fake over ACP" full))
      (ok (search "Context: not sent by fake over ACP" full))
      (ok (search "Rate limit: not sent by fake over ACP" full))
      (ok (search "Title: not sent by fake over ACP" full)))))

(deftest odd-shapes-are-ignored
  (with-session (session)
    (say session "odd-status")
    (let ((line (lem-acp::status-text session))
          (full (lem-acp::acp-status-text session)))
      ;; used/size were real numbers: context still lands.
      (ok (search "10/100 10%" line))
      ;; cost, the conversation's tokens, the rate limit and the title were not
      ;; in the shape expected: none of them is shown as a value.
      (ok (not (search "$" line)))
      (ok (search "Cost: not sent by fake over ACP" full))
      (ok (search "Conversation: not sent by fake over ACP" full))
      (ok (search "Rate limit: not sent by fake over ACP" full))
      (ok (search "Title: not sent by fake over ACP" full))
      ;; the turn's own usage was not an object either.
      (ok (search "Tokens (the agent does not say of what): not sent by fake over ACP" full)))))

;;; The cache is folded into "in" and named, never hidden behind a tiny
;;; input count; the line and the buffer use the same counts, the buffer
;;; with the agent's own keys.

(deftest claude-like-counts-are-not-hidden-behind-a-tiny-input
  (with-turn-session (session)
    (say session "claude-like")
    (let ((line (lem-acp::status-text session))
          (full (lem-acp::acp-status-text session)))
      (ok (search "turn 38.4k in (38.4k cached) · 4 out" line))
      (ok (not (search "turn 2 in" line)))
      (ok (search "Turn: inputTokens: 2, outputTokens: 4, cachedReadTokens: 16806, cachedWriteTokens: 21606, totalTokens: 38418"
                 full))
      (testing "the context's size itself changed mid-conversation"
        (ok (search "Context: 38.4k/1M 4% (38418 of 1000000), was 200k" full)))
      (testing "the rate limit's reset has a date, not only a time"
        (ok (search "resets 20" full))))))

;;; A second cost, changed from the first, must not silently lose the rest
;;; of the same update: comparing it against the first cost once signalled
;;; an error (a cost is a dotted pair, not a proper list, and treating any
;;; CONS as a candidate context plist read GETF on it) that aborted the
;;; whole usage_update, including a rate limit and a conversation total
;;; carried in the same message.

(deftest a-second-different-cost-does-not-swallow-the-rest-of-its-own-update
  (with-turn-session (session)
    (say session "two-costs")
    (let ((full (lem-acp::acp-status-text session)))
      (ok (search "$0.20" full))
      (ok (not (search "$0.10" full)))
      (ok (search "Conversation: inputTokens: 100, outputTokens: 20, totalTokens: 120" full))
      (ok (search "Rate limit: allowed" full)))))

;;; The context's own "was" note, once set, survives a later update that
;;; reports the same (new) size again — not reset to nothing on each one.

(deftest the-context-s-was-note-survives-a-same-size-update
  (with-turn-session (session)
    (say session "claude-like")
    (ok (search "was 200k" (lem-acp::acp-status-text session)))
    (say session "same-size-context")
    (ok (search "was 200k" (lem-acp::acp-status-text session))
        "the note must not be lost just because this update's own size did not change")))

;;; An agent whose own total already counts the cache inside "input" must
;;; not have it added a second time.

(deftest a-total-that-already-counts-the-cache-is-not-doubled
  (with-turn-session (session)
    (say session "cache-in-total")
    (let ((line (lem-acp::status-text session)))
      (ok (search "turn 1k in · 100 out" line))
      (ok (not (search "cached" line)))
      (ok (not (search "1.4k" line))))))

;;; A figure the agent sends as a running total of the conversation is
;;; labelled "conversation", never "turn"; an agent not measured either
;;; way says "tokens", with no claim.

(deftest cumulative-usage-is-labelled-conversation-not-turn
  (let ((lem-acp:*agent-usage-kind* (acons "fake" :conversation lem-acp:*agent-usage-kind*)))
    (with-session (session)
      (say session "turn-count 9482 3")
      (ok (search "Conversation: inputTokens: 9482, outputTokens: 3, totalTokens: 9485"
                 (lem-acp::acp-status-text session)))
      (ok (not (lem-acp::status-fact session :turn-tokens)))
      (testing "a second, larger total overwrites it; nothing is summed"
        (say session "turn-count 19000 3")
        (let ((full (lem-acp::acp-status-text session)))
          (ok (search "Conversation: inputTokens: 19000, outputTokens: 3, totalTokens: 19003" full))
          (ok (not (search "28482" full))))))))

(deftest an-unmeasured-agent-s-tokens-make-no-claim
  (with-session (session)
    (say session "turn-count 9482 3")
    (let ((line (lem-acp::status-text session))
          (full (lem-acp::acp-status-text session)))
      (ok (search "tokens 9.5k in · 3 out" line))
      (ok (not (search "turn " line)))
      ;; The screen must not claim more than the line does for the same
      ;; fact — never "Turn" for a figure that is, for all this knows, a
      ;; running total.
      (ok (search "Tokens (the agent does not say of what): inputTokens: 9482" full))
      (ok (not (search "Turn: inputTokens: 9482" full))))))

;;; Once there are no turn tokens at all, but there is a conversation
;;; total, the line shows that instead of nothing.

(deftest conversation-tokens-fill-the-line-when-there-are-no-turn-tokens
  (let ((lem-acp:*agent-usage-kind* (acons "fake" :conversation lem-acp:*agent-usage-kind*)))
    (with-session (session)
      (say session "turn-count 19000 8")
      (let ((line (lem-acp::status-text session)))
        (ok (search "conversation 19k in · 8 out" line))
        (ok (not (lem-acp::status-fact session :turn-tokens)))))))

;;; The last turn's tokens do not survive into the next one, or a turn
;;; that sent none, and a late answer to an abandoned turn is not read.

(deftest turn-tokens-do-not-outlive-their-own-turn
  (with-turn-session (session)
    (say session "status-rich")
    (ok (search "turn" (lem-acp::status-text session)))
    (say session "hello")
    (ok (not (search "turn" (lem-acp::status-text session))))))

(deftest a-late-answer-to-an-abandoned-turn-is-not-read
  (with-turn-session (session)
    (say session "status-rich")
    (ok (search "turn" (lem-acp::status-text session)))
    ;; The session has moved on to a later turn by the time this answer, for
    ;; the old one, arrives — NOTE-TURN-USAGE must not read it.
    (incf (lem-acp::session-turn session))
    (lem-acp::note-turn-usage session 1 (object "inputTokens" 999 "outputTokens" 999))
    (ok (not (search "999" (lem-acp::status-text session))))))

;;; "Changed" follows a config option's own CURRENTVALUE, not the fresh
;;; object it arrives in every time (the context's own "changed when its
;;; size changes" is covered above, with the CLAUDE-LIKE shape).

(deftest changed-does-not-move-when-the-same-options-arrive-again
  (with-session (session)
    (let ((before (lem-acp::fact-changed (lem-acp::status-fact session :model))))
      (sleep 1)
      (say session "resend-options")
      (ok (= before (lem-acp::fact-changed (lem-acp::status-fact session :model)))))))

;;; The rate limit's reset is a non-negative integer, or absent — never a
;;; type error from a fraction, and never a negative time.

(deftest rate-limit-reset-accepts-a-fraction-and-rejects-a-negative
  (with-session (session)
    (say session "edge-numbers")
    (ok (lem-acp::status-fact session :rate-limit))
    (ok (search "resets 20" (lem-acp::acp-status-text session))))
  (with-session (session)
    (say session "edge-reset-negative")
    (ok (not (search "resets" (lem-acp::acp-status-text session))))))

;;; A percentage never shows above 100; negative counts and a negative cost
;;; are ignored, not shown; a huge turn total still reads as a short
;;; number; the two cache counts are never confused with one another
;;; (EDGE-NUMBERS sends them far enough apart to show a swap).

(deftest edge-numbers-are-handled-plainly
  (with-session (session)
    (say session "edge-numbers")
    (let ((line (lem-acp::status-text session))
          (full (lem-acp::acp-status-text session)))
      (testing "used above size: 100%, not 300%"
        (ok (search "100%" line))
        (ok (not (search "300%" line))))
      (testing "a negative cost is ignored"
        (ok (not (search "$" line)))
        (ok (search "Cost: not sent by fake over ACP" full)))
      (testing "a negative token count is ignored; the huge one still reads short"
        (ok (search "1M out" line))
        (ok (not (search "-5" line))))
      (testing "the two cache counts are kept apart, not summed into one one wrong figure"
        (ok (search "cachedReadTokens: 500" full))
        (ok (search "cachedWriteTokens: 700" full))))))

;;; A width too narrow for the whole line: parts leave least-important
;;; first, each one only once nothing it could still fit in free does
;;; — the line is built up to the width given, never cut down from the
;;; full line, so nothing already added is ever taken away for a later,
;;; less important part to fit instead.

(deftest the-line-drops-nothing-that-would-still-fit-at-any-width
  (with-turn-session (session)
    (say session "status-rich")
    (lem-acp::change-option session "effort" "high")
    (run-events (lambda () (search "High" (lem-acp::status-text session))))
    (let* ((full (lem-acp::status-text session))
           (full-width (lem:string-width full))
           ;; EFFORT and MODE are tried in that order (*STATUS-PRIORITY-
           ;; ORDER*), but which of the two actually survives a given width
           ;; depends on their own lengths, not a fixed rule of "EFFORT
           ;; always wins" — so this checks the contract itself (nothing
           ;; missing would still have fit), not one hand-picked sequence.
           ;; CONTEXT and the TOKENS have a shorter form of their own: either
           ;; one counts as present, since the full form, where it fits, is
           ;; never missing either.
           (solo (list (lem-acp::cost-fragment session)
                      (lem-acp::mode-fragment session)
                      (lem-acp::effort-fragment session)))
           (context-full (lem-acp::context-fragment session))
           (context-short (lem-acp::context-fragment session t))
           (tokens-full (lem-acp::turn-tokens-fragment session))
           (tokens-short (lem-acp::turn-tokens-fragment session t))
           ;; The state and the model, cut to the narrowest width tried, are
           ;; never left out even if that is itself too wide: below this
           ;; floor, the line stops narrowing any further at all.
           (floor (format nil " ~A · ~A "
                          (lem-acp::state-fragment session)
                          (lem-acp::model-fragment
                           session (car (last lem-acp::*status-short-model-chars*)))))
           (floor-width (lem:string-width floor)))
      (flet ((would-still-fit-p (text width piece)
               (<= (+ (lem:string-width text) 3 (lem:string-width piece)) width)))
        (testing "fits fully when there is room"
          (ok (search "Ask" full))
          (ok (search "High" full))
          (ok (search "$0.45" full))
          (ok (search "turn" full))
          (ok (search "Small" full)))
        (testing "below the floor, the line always reads the same — the state and the model, as narrow as they go"
          (ok (equal floor (lem-acp::status-text session (1- floor-width))))
          (ok (equal floor (lem-acp::status-text session 1))))
        (testing "at every width from the floor up to the full line: never wider than asked, the state always shows, and nothing left out would have fit in what was free"
          (loop :for width :from full-width :downto floor-width
                :for text := (lem-acp::status-text session width)
                :do (ok (<= (lem:string-width text) width))
                    (ok (search "ready" text))
                    (dolist (piece solo)
                      (when (and piece (not (search piece text)))
                        (ok (not (would-still-fit-p text width piece)))))
                    (unless (or (search context-full text) (search context-short text))
                      (ok (not (would-still-fit-p text width context-short))))
                    (unless (or (search tokens-full text) (search tokens-short text))
                      (ok (not (would-still-fit-p text width tokens-short))))))))))

;;; Dropping the tokens outright can by itself free enough room that
;;; shortening the context or the model was never really needed: the
;;; build-up order (CONTEXT, then the TOKENS, before EFFORT, MODE, COST)
;;; means that once the TOKENS do not fit even shortened, CONTEXT and the
;;; MODEL have already had their own full-width turn tried first.

(deftest the-context-and-the-model-need-not-shorten-just-because-the-tokens-do-not-fit
  (with-turn-session (session)
    (say session "status-rich")
    (let* ((lem-acp::*status-short-model-chars* '(3))
           ;; The state, the model and the context in full, with no mode, no
           ;; effort, no cost and no tokens at all: exactly wide enough for
           ;; that, too narrow for any form of the tokens at all.
           (minimal (format nil " ~A · ~A · ~A "
                            (lem-acp::state-fragment session)
                            (lem-acp::model-fragment session)
                            (lem-acp::context-fragment session))))
      (let ((line (lem-acp::status-text session (lem:string-width minimal))))
        (ok (not (search "turn" line)))
        (ok (search "Small" line))
        (ok (search "24k/200k 12%" line))
        (ok (equal line minimal)
            "the context and the model must both show in full, not shortened for room the tokens never got to use")))))

(deftest modeline-budget-accounts-for-the-buffer-s-own-name-and-mode
  (with-session (session)
    (lem:switch-to-window (lem:pop-to-buffer (lem-acp::session-buffer session)))
    (acp-mode)
    (let* ((window (lem:current-window))
           (buffer (lem:window-buffer window))
           (budget (lem-acp::modeline-budget window)))
      (ok (<= 0 budget (lem:window-width window)))
      (ok (= budget (max 0 (- (lem:window-width window)
                             (lem:string-width (lem:buffer-name buffer))
                             (lem:string-width (lem:mode-name (lem:buffer-major-mode buffer)))
                             (lem:string-width (lem-acp::waiting-status window))
                             lem-acp::*modeline-other-columns*)))))
    ;; A minor mode (here ACP-Review) takes columns of its own in Lem's own
    ;; modeline too, not counted by the fixed *MODELINE-OTHER-COLUMNS* guess.
    (lem:enable-minor-mode 'lem-acp::acp-review-mode)
    (unwind-protect
         (let* ((window (lem:current-window))
                (without-minor-modes
                  (max 0 (- (lem:window-width window)
                           (lem:string-width (lem:buffer-name (lem:window-buffer window)))
                           (lem:string-width (lem:mode-name (lem:buffer-major-mode (lem:window-buffer window))))
                           (lem:string-width (lem-acp::waiting-status window))
                           lem-acp::*modeline-other-columns*))))
           (ok (< (lem-acp::modeline-budget window) without-minor-modes)))
      (lem:disable-minor-mode 'lem-acp::acp-review-mode))))

;;; The model is changed the way the agent actually offers to —
;;; session/set_model where there is no config option for it; the generic
;;; method is refused, so a regression to it would be seen.

(deftest model-from-the-models-field-is-shown-and-can-be-changed
  (with-models-only-session (session)
    (ok (search "Auto" (lem-acp::status-text session)))
    (lem-acp::change-model session "big")
    (run-events (lambda () (search "Big" (lem-acp::status-text session))))
    (ok (search "the \"models\" field of session/new"
               (lem-acp::fact-source (lem-acp::status-fact session :model))))))

(deftest a-models-only-agent-refuses-the-generic-method-for-its-model
  (with-models-only-session (session)
    (lem-acp::change-option session "model" "big")
    (run-events (lambda () (shows-p session "The change of settings failed")))
    (ok (shows-p session "Method not found"))
    (ok (not (search "Big" (lem-acp::status-text session))))))

(deftest configured-model-for-a-models-only-agent-at-the-start
  (let ((lem-acp:*options* '(("fake" ("model" . "big")))))
    (with-models-only-session (session)
      (run-events (lambda () (search "Big" (lem-acp::status-text session))))
      (ok t))))

;;; The mode shown after changing it through session/set_mode (an agent
;;; with only MODES, no "mode" config option) is fresh.

(deftest mode-is-fresh-after-session-set-mode
  (with-session (session)
    (ok (search "Ask" (lem-acp::status-text session)))
    (lem-acp::change-mode-by-id session "code")
    (run-events (lambda () (search "Code" (lem-acp::status-text session))))
    (ok (not (search "Ask" (lem-acp::status-text session))))))

;;; The mode, changed through CURRENT_MODE_UPDATE (an agent that reports a
;;; mode change on its own, unprompted)

(deftest mode-changes-live
  (with-session (session)
    (ok (search "Ask" (lem-acp::status-text session)))
    (say session "change-mode")
    (ok (search "Code" (lem-acp::status-text session)))))

(deftest one-context-figure-with-its-meter-beside-it-and-the-plan-last
  (with-session (session)
    (say session "usage")
    (say session "plan")
    (let ((line (lem-acp::status-text session)))
      (testing "the percentage is said once, and the meter follows it"
        (ok (search "50/200 25% [##........]" line))
        (ok (= 1 (count #\% line))))
      (testing "the model is said once"
        (ok (eql (search "Small" line) (search "Small" line :from-end t))))
      (testing "the plan is the last part"
        (ok (< (search "[##" line) (search "Plan " line)))))))

(deftest a-narrow-line-drops-the-meter-before-the-figure-it-draws
  (with-session (session)
    (say session "usage")
    (let* ((full (lem-acp::status-text session))
           (width (lem:string-width full)))
      (ok (search "[##" (lem-acp::status-text session width)))
      (let ((narrow (lem-acp::status-text session (1- width))))
        (ok (not (search "[##" narrow)))
        (ok (search "25%" narrow))))))

(deftest a-narrow-line-leaves-the-animation-out-before-cutting-the-model
  (let ((lem-acp:*working-animation* (list "<====>")))
    (with-session (session)
      (lem-acp::send-prompt session "slow")
      (run-events (lambda () (eq :working (lem-acp::session-state session))))
      (ok (search "<====>" (lem-acp::status-text session)))
      (let ((line (lem-acp::status-text session (lem:string-width " working 0:00 · Small "))))
        (ok (search "working 0:" line))
        (ok (search "Small" line))
        (ok (not (search "<====>" line))))
      (lem-acp::cancel-turn session)
      (run-events (state-p session :ready)))))

;;; STATUS-SUMMARY, for M-x acp-list and the grid

(deftest status-summary-fits-its-width
  (with-turn-session (session)
    (say session "status-rich")
    (let ((summary (lem-acp:status-summary session 20)))
      (ok (<= (length summary) 20))
      (ok (search "Small" summary)))))

;;; The facts the user most needs to check first come first in ACP-STATUS,
;;; ahead of the agent's own table.

(deftest model-tokens-and-context-come-first-in-acp-status
  (with-turn-session (session)
    (say session "status-rich")
    (let* ((full (lem-acp::acp-status-text session))
           (model (search "Model:" full))
           (turn (search "Turn:" full))
           (conversation (search "Conversation:" full))
           (context (search "Context:" full))
           (agent (search "Agent:" full)))
      (ok (< model turn conversation context agent)))))

(deftest agent-own-table-wording
  (with-session (session)
    (let ((full (lem-acp::acp-status-text session)))
      (ok (search "Nothing is known about what fake's own program shows." full))))
  (testing "a known, public agent gets the table instead, worded with \"its\""
    (let ((lines (cdr (assoc "opencode" lem-acp:*agent-own-facts* :test #'string-equal))))
      (ok lines)
      (ok (notany (lambda (line) (search "his" line)) lines))))
  (testing "the shipped table names only publicly available agents"
    (let ((public-agents '("claude" "opencode" "goose" "gemini" "kimi")))
      (dolist (entry lem-acp:*agent-own-facts*)
        (ok (member (car entry) public-agents :test #'string-equal))))))

(deftest acp-status-does-not-rename-the-chat-s-own-mode
  (with-session (session)
    (setf (lem:current-buffer) (lem-acp::session-buffer session))
    (let ((before (lem:buffer-major-mode (lem-acp::session-buffer session))))
      (lem-acp:acp-status)
      (unwind-protect
           (progn
             ;; Whatever the chat buffer's major mode was, ACP-STATUS must not
             ;; have changed it to its own, which calling ACP-STATUS-MODE
             ;; before switching windows would do.
             (ok (eq before (lem:buffer-major-mode (lem-acp::session-buffer session))))
             (ok (eq 'lem-acp::acp-status-mode
                    (lem:buffer-major-mode (lem:get-buffer (lem-acp::status-buffer-name session))))))
        (lem:delete-buffer (lem:get-buffer (lem-acp::status-buffer-name session)))))))

(deftest acp-status-does-not-rename-the-chat-s-own-mode-from-acp-mode
  (with-session (session)
    (lem:switch-to-window (lem:pop-to-buffer (lem-acp::session-buffer session)))
    (acp-mode)
    (let ((hooks-before (lem:variable-value 'lem:kill-buffer-hook :buffer (lem-acp::session-buffer session))))
      (lem-acp:acp-status)
      (unwind-protect
           (progn
             (ok (eq 'lem-acp::acp-mode (lem:buffer-major-mode (lem-acp::session-buffer session))))
             (ok (equal hooks-before
                       (lem:variable-value 'lem:kill-buffer-hook
                                           :buffer (lem-acp::session-buffer session)))))
        (lem:delete-buffer (lem:get-buffer (lem-acp::status-buffer-name session)))))))

;;; M-x acp-status never moves the user's own cursor or view while it
;;; updates; only opening it, fresh, goes to the top.

(deftest acp-status-shows-from-the-top-when-opened
  (with-session (session)
    (setf (lem:current-buffer) (lem-acp::session-buffer session))
    (lem-acp:acp-status)
    (let ((buffer (lem:get-buffer (lem-acp::status-buffer-name session))))
      (unwind-protect
           (ok (lem:point= (lem:buffer-point buffer) (lem:buffer-start-point buffer)))
        (lem:delete-buffer buffer)))))

(deftest acp-status-does-not-redraw-when-nothing-changed
  (with-session (session)
    (setf (lem:current-buffer) (lem-acp::session-buffer session))
    (lem-acp:acp-status)
    (let* ((buffer (lem:get-buffer (lem-acp::status-buffer-name session)))
           (point (lem:buffer-point buffer)))
      (unwind-protect
           (progn
             (lem:move-to-line point 1)
             (lem:line-offset point 1)
             ;; A tick that changes nothing must not move this point at all.
             (lem-acp::redraw-status-buffer buffer session)
             (ok (= 2 (lem:line-number-at-point point))))
        (lem:delete-buffer buffer)))))

(deftest acp-status-keeps-the-point-s-own-line-and-column-across-a-real-change
  (with-turn-session (session)
    (setf (lem:current-buffer) (lem-acp::session-buffer session))
    (lem-acp:acp-status)
    (let* ((buffer (lem:get-buffer (lem-acp::status-buffer-name session)))
           (point (lem:buffer-point buffer)))
      (unwind-protect
           (progn
             (lem:move-to-line point 2)
             (lem:move-to-column point 1)
             ;; A real change (a fact arrives): the point stays on its own
             ;; line and column, not reset to the top.
             (say session "status-rich")
             (lem-acp::redraw-status-buffer buffer session)
             (ok (= 2 (lem:line-number-at-point point)))
             (ok (= 1 (lem:point-column point))))
        (lem:delete-buffer buffer)))))

(deftest acp-status-freeze-stops-it-updating
  (with-session (session)
    (setf (lem:current-buffer) (lem-acp::session-buffer session))
    (lem-acp:acp-status)
    (let ((buffer (lem:get-buffer (lem-acp::status-buffer-name session))))
      (unwind-protect
           (progn
             (ok (lem:buffer-value buffer 'lem-acp::status-timer))
             (setf (lem:current-buffer) buffer)
             (lem-acp:acp-status-freeze)
             (ok (not (lem:buffer-value buffer 'lem-acp::status-timer))))
        (lem:delete-buffer buffer)))))
