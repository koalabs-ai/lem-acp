;;;; Text helpers: attributes and line diffs.

(uiop:define-package :lem-acp
  (:use :cl :lem :lem-acp/client)
  (:export
   ;; settings
   :*agents*
   :*tool-lines*
   :*diff-context*
   :*protected-names*
   :*options*
   :*doctor-timeout*
   :*remembered-projects*
   :*list-redraw-interval*
   :*render-markdown*
   :*image-tools*
   :*evaluation-timeout*
   :*test-timeout*
   :*status-parts*
   :*agent-own-facts*
   :*agent-usage-kind*
   :*global-status*
   :status-summary
   :*chat-look*
   :*ascii-frame*
   :*working-animation*
   ;; modes
   :acp-mode
   :*acp-mode-keymap*
   :acp-list-mode
   :*acp-list-mode-keymap*
   :*review-edits*
   ;; modes
   :acp-review-mode
   :*acp-review-mode-keymap*
   :acp-status-mode
   :*acp-status-mode-keymap*
   ;; commands
   :acp
   :acp-new
   :acp-resume
   :acp-return
   :acp-newline
   :acp-beginning-of-line
   :acp-cancel
   :acp-answer
   :acp-set-mode
   :acp-set-option
   :acp-insert-command
   :acp-previous-input
   :acp-next-input
   :acp-send-region
   :acp-send-buffer
   :acp-send-defun
   :acp-send-error
   :acp-at-sign
   :acp-show-log
   :acp-quit
   :acp-doctor
   :acp-list
   :acp-list-go
   :acp-list-answer
   :acp-list-cancel
   :acp-list-end
   :acp-list-new
   :acp-list-refresh
   :acp-next-waiting
   :acp-toggle-tool
   :acp-toggle-tools
   :acp-review
   :acp-review-next-hunk
   :acp-review-previous-hunk
   :acp-review-accept
   :acp-review-accept-all
   :acp-review-show-old
   :acp-status
   :acp-status-freeze
   :acp-toggle-plan
   :acp-next-item
   :acp-previous-item
   :acp-next-user-message
   :acp-previous-user-message
   :acp-next-waiting-question
   :acp-previous-waiting-question
   :acp-first-item
   :acp-last-item
   :acp-toggle-item-fold
   :acp-fold-thoughts
   :acp-fold-tool-calls
   :acp-unfold-everything
   :acp-copy-item
   :acp-copy-region
   :acp-help))
(in-package :lem-acp)

(define-attribute prompt-attribute
  (t :foreground :base0D :bold t))

(define-attribute dim-attribute
  (:light :foreground "gray45")
  (:dark :foreground "gray60"))

(define-attribute title-attribute
  (t :bold t))

(define-attribute question-attribute
  (:light :foreground "dark orange" :bold t)
  (:dark :foreground "orange" :bold t))

(define-attribute error-attribute
  (:light :foreground "red3")
  (:dark :foreground "tomato"))

(define-attribute added-attribute
  (:light :foreground "dark green")
  (:dark :foreground "pale green"))

(define-attribute removed-attribute
  (:light :foreground "red3")
  (:dark :foreground "light coral"))

(defun text-of (value)
  "VALUE as a string. Agents sometimes send a number or a list where text goes."
  (cond ((null value) "")
        ((stringp value) value)
        ((or (hash-table-p value) (consp value))
         (or (ignore-errors (to-json value)) "?"))
        (t (princ-to-string value))))

(defun deceptive-p (character)
  "True for characters that are not seen, or that change the order of the others."
  (let ((code (char-code character)))
    (or (= code #x200B) (= code #xFEFF)
        (<= #x202A code #x202E)
        (<= #x2060 code #x2069)
        (<= #xE0000 code #xE007F)
        (mark-p character))))

(defun mark-p (character)
  "True for characters that are not seen either, but that some languages and emoji need."
  (member (char-code character) '(#xAD #x61C #x200C #x200D #x200E #x200F)))

(defun visible (value &key messagep)
  "VALUE as a string, with the code of its deceptive characters in their place.
In a message, the marks that languages need stay."
  (let ((string (text-of value)))
    (flet ((hiddenp (character)
             (and (< 127 (char-code character))
                  (deceptive-p character)
                  (not (and messagep (mark-p character))))))
      (if (find-if #'hiddenp string)
          (with-output-to-string (out)
            (loop :for character :across string
                  :do (if (hiddenp character)
                          (format out "<U+~4,'0X>" (char-code character))
                          (write-char character out))))
          string))))

(defun blank-p (character)
  "True for every character that looks like a space."
  (let ((code (char-code character)))
    (or (member code '(9 13 32 #xA0 #x115F #x1160 #x1680 #x202F #x205F #x2800 #x3000
                       #x3164 #xFFA0))
        (<= #x2000 code #x200A))))

(defun lines (string)
  "STRING as a list of lines, without the empty one after a final newline."
  (let ((lines (uiop:split-string (visible string) :separator '(#\Newline))))
    (if (equal (first (last lines)) "")
        (butlast lines)
        lines)))

(defun one-line (string)
  (substitute #\Space #\Newline (string-trim '(#\Space #\Newline #\Return #\Tab)
                                             (visible string))))

;;; Diff

(defvar *diff-context* 2
  "Unchanged lines shown around a change.")

(defparameter *diff-limit* 1000000
  "Above this many comparisons a change is shown as all removed, then all added.")

(defun diff (old new)
  "Compare two lists of lines. Return a list of (kind . line).
KIND is :SAME, :REMOVED or :ADDED."
  (let* ((head (or (mismatch old new :test #'string=) (length old)))
         (tail (let ((from-end (mismatch old new :test #'string= :from-end t)))
                 (if from-end
                     (min (- (length old) from-end)
                          (- (length old) head)
                          (- (length new) head))
                     0)))
         (old-middle (coerce (subseq old head (- (length old) tail)) 'vector))
         (new-middle (coerce (subseq new head (- (length new) tail)) 'vector)))
    (flet ((same (lines) (mapcar (lambda (line) (cons :same line)) lines)))
      (append (same (subseq old 0 head))
              (diff-middle old-middle new-middle)
              (same (last old tail))))))

(defun diff-middle (old new)
  (let ((n (length old))
        (m (length new)))
    (if (< *diff-limit* (* n m))
        (append (map 'list (lambda (line) (cons :removed line)) old)
                (map 'list (lambda (line) (cons :added line)) new))
        ;; common[i,j]: length of the longest common subsequence of old[i..] and new[j..]
        (let ((common (make-array (list (1+ n) (1+ m)) :initial-element 0)))
          (loop :for i :from (1- n) :downto 0
                :do (loop :for j :from (1- m) :downto 0
                          :do (setf (aref common i j)
                                    (if (string= (aref old i) (aref new j))
                                        (1+ (aref common (1+ i) (1+ j)))
                                        (max (aref common (1+ i) j)
                                             (aref common i (1+ j)))))))
          (loop :with i := 0 :and j := 0
                :while (or (< i n) (< j m))
                :collect (cond ((and (< i n) (< j m)
                                     (string= (aref old i) (aref new j)))
                                (prog1 (cons :same (aref old i))
                                  (incf i)
                                  (incf j)))
                               ((and (< i n)
                                     (or (= j m)
                                         (<= (aref common i (1+ j))
                                             (aref common (1+ i) j))))
                                (prog1 (cons :removed (aref old i))
                                  (incf i)))
                               (t
                                (prog1 (cons :added (aref new j))
                                  (incf j)))))))))

(defun shorten-diff (diff &optional (context *diff-context*))
  "Replace long runs of unchanged lines in DIFF with (:skipped . count)."
  (let* ((diff (coerce diff 'vector))
         (keep (make-array (length diff) :initial-element nil)))
    (loop :for (kind) :across diff
          :for i :from 0
          :unless (eq kind :same)
          :do (loop :for k :from (max 0 (- i context))
                    :to (min (1- (length diff)) (+ i context))
                    :do (setf (aref keep k) t)))
    (loop :with i := 0
          :while (< i (length diff))
          :collect (if (aref keep i)
                       (prog1 (aref diff i) (incf i))
                       (let ((end (or (position t keep :start i) (length diff))))
                         (prog1 (cons :skipped (- end i))
                           (setf i end)))))))

(defun diff-lines (old new)
  "The change from OLD to NEW as a list of (text . attribute)."
  (loop :for (kind . value) :in (shorten-diff (diff (lines old) (lines new)))
        :collect (ecase kind
                   (:same (cons (format nil "  ~A" value) nil))
                   (:removed (cons (format nil "- ~A" value) 'removed-attribute))
                   (:added (cons (format nil "+ ~A" value) 'added-attribute))
                   (:skipped (cons (format nil "  ... ~D unchanged line~:P" value)
                                   'dim-attribute)))))
