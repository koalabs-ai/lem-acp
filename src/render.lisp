;;;; Markdown, and what a working agent looks like.
;;;;
;;;; A message chunk is fed into a small state machine, one character at a time.
;;;; Most marks (bold, italic, code) are drawn live: as soon as "**" arrives, the
;;;; attribute starts, without waiting to see the closing marks, because a real
;;;; answer almost always closes them, and a dangling mark is a small price for
;;;; never having to take back what was already shown. A link is different: its
;;;; whole "[text](address)" is held until the closing ")" is seen, then put in the
;;;; buffer whole, as one button, with its brackets and address dimmed; if it never
;;;; closes, the characters held are shown exactly as the agent sent them.
;;;;
;;;; Every mark stays in the buffer, only dimmed: what you copy is exactly what the
;;;; agent sent, in order, once, whatever *RENDER-MARKDOWN* is. Nothing is ever
;;;; dropped at the end of a message either: FINISH-MARKDOWN prints whatever a line,
;;;; a table or a code block was still holding.
;;;;
;;;; Text is flushed in runs, one PUT per change of attribute, not one PUT per
;;;; character: a fast or a long answer must not cost more than a short one, and a
;;;; line with no end must not grow the cost of showing the next word in it. A line
;;;; with many marks is capped, for the same reason.
;;;;
;;;; Fenced code uses the syntax table of a Lem mode that is already loaded, found
;;;; by its name (the same way Lem's own markdown preview does it); with no such
;;;; mode, the code is shown as plain text. Highlighting runs once per finished
;;;; line, and once more, over the whole block, when the fence closes: multi-line
;;;; strings and comments are only ever right after that second pass.

(in-package :lem-acp)

(defvar *render-markdown* t
  "Draw the agent's answers as markdown. NIL shows them as plain text.")

;;; Attributes. Marks are shown with DIM-ATTRIBUTE, from text.lisp.

(define-attribute strong-attribute (t :bold t))
(define-attribute emphasis-attribute (t :underline t)) ; no :italic in Lem 2.3.0
(define-attribute code-span-attribute
  (:light :foreground "dark magenta")
  (:dark :foreground "plum"))
(define-attribute link-text-attribute (t :underline t))

(defparameter *dim-key* '(dim-attribute nil nil nil))

;;; A string that grows at the end without copying what is already in it.

(defun make-growing (&optional (text ""))
  (let ((growing (make-array (max 16 (length text))
                             :element-type 'character :adjustable t :fill-pointer 0)))
    (growing-push growing text)
    growing))

(defun growing-push (growing more)
  (etypecase more
    (character (vector-push-extend more growing))
    (string (loop :for char :across more :do (vector-push-extend char growing))))
  growing)

(defun growing-clear (growing) (setf (fill-pointer growing) 0))
(defun growing-string (growing) (coerce growing 'simple-string))

;;; The state of one streamed message

(defstruct (markdown-state (:conc-name md-))
  (mode :start)        ; :start :text :code :table-first :table :link-text :link-paren :link-url
  (line (make-growing)) ; held text at the start of a line, or the current code line
  baseline              ; attribute for the whole line: NIL, 'title-attribute, or 'dim-attribute
  (strong nil) (emphasis nil) (code-span 0)
  (tick-run 0) (star-run 0) star-char star-left-word
  (last-char #\Newline) ; the character before the one being fed, for intraword "_"
  (line-marks 0)        ; marks already drawn on the current line: a long line with many is capped
  escape-pending
  (out (make-growing)) out-key
  link-text link-url (link-depth 0)
  fence-ticks fence-table fence-start fence-line-start fence-maybe-close
  table-rows table-separator)

;;; Output: runs of the same attribute, flushed as one PUT

(defun flush-out (session md)
  (when (plusp (length (md-out md)))
    (put (session-output-point session) (growing-string (md-out md)) (key-attribute (md-out-key md)))
    (growing-clear (md-out md))))

(defun emit-key (session md char key)
  (unless (equal key (md-out-key md))
    (flush-out session md)
    (setf (md-out-key md) key))
  (growing-push (md-out md) char))

(defun current-key (md)
  (list (md-baseline md) (md-strong md) (md-emphasis md) (plusp (md-code-span md))))

(defun emit (session md char) (emit-key session md char (current-key md)))

(defun emit-text (session md text key)
  (loop :for char :across text :do (emit-key session md char key)))

(defun key-attribute (key)
  (destructuring-bind (baseline strong emphasis code) key
    (let ((symbols (append (and code '(code-span-attribute))
                           (and baseline (list baseline))
                           (and strong '(strong-attribute))
                           (and emphasis '(emphasis-attribute)))))
      (when symbols
        (reduce (lambda (under over) (merge-attribute under (ensure-attribute over)))
                (rest symbols) :initial-value (ensure-attribute (first symbols)))))))

;;; Entry points, called from CHAT.LISP

(defun render-message-chunk (session text)
  (let* ((buffer (session-buffer session))
         (md (or (buffer-value buffer 'markdown)
                (setf (buffer-value buffer 'markdown) (make-markdown-state)))))
    (feed-markdown session md text)))

(defun finish-markdown-stream (session)
  "Show whatever a message held back, because what comes next may never resolve it."
  (let* ((buffer (session-buffer session)) (md (buffer-value buffer 'markdown)))
    (when md
      (finish-markdown session md)
      (setf (buffer-value buffer 'markdown) nil)))
  (close-open-item session))

(defun finish-markdown (session md)
  "Resolve everything MD was holding: nothing the agent sent is ever lost."
  (dotimes (i 5) ; each pass moves toward a mode with nothing more to resolve
    (case (md-mode md)
      (:start
       (if (zerop (length (md-line md)))
           (return)
           (let ((text (growing-string (md-line md))))
             (growing-clear (md-line md))
             (classify-line session md text))))
      (:code (finish-code session md) (return))
      (:table-first (finish-table-first session md) (return))
      (:table (finish-table session md) (return))
      (t (return))))
  ;; What the mode-specific finish above may itself have left pending.
  (when (plusp (md-tick-run md))
    (dotimes (i (md-tick-run md)) (emit session md #\`))
    (setf (md-tick-run md) 0))
  (when (plusp (md-star-run md))
    (dotimes (i (md-star-run md)) (emit session md (md-star-char md)))
    (setf (md-star-run md) 0))
  (when (md-escape-pending md)
    (setf (md-escape-pending md) nil)
    (emit session md #\\))
  (case (md-mode md)
    ((:link-text :link-paren :link-url) (flush-link-as-text session md)))
  (flush-out session md))

(defun finish-code (session md)
  (cond
    ((and (md-fence-maybe-close md)
          (closing-fence-line-p (growing-string (md-line md)) (md-fence-ticks md)))
     (close-fence session md))
    (t
     (when (md-fence-maybe-close md)
       (loop :for i :below (length (md-line md)) :do (emit session md (char (md-line md) i))))
     (growing-clear (md-line md))
     (when (md-fence-start md) (close-fence session md)))))

(defun finish-table-first (session md)
  (flush-as-text session md (first (md-table-rows md)))
  (setf (md-table-rows md) '())
  (when (plusp (length (md-line md)))
    (let ((text (growing-string (md-line md))))
      (growing-clear (md-line md))
      (flush-as-text session md text))))

(defun finish-table (session md)
  (let ((text (growing-string (md-line md))))
    (growing-clear (md-line md))
    (cond
      ((zerop (length text)) (render-table session md))
      ((table-row-p text)
       (alexandria:appendf (md-table-rows md) (list text))
       (render-table session md))
      (t
       (render-table session md)
       (flush-as-text session md text)))))

;;; The character-by-character engine

(defun feed-markdown (session md text)
  (loop :for char :across text :do (feed-char session md char))
  (flush-out session md))

(defun feed-char (session md char)
  (case (md-mode md)
    (:start (feed-start-char session md char))
    (:code (feed-code-char session md char))
    (:table-first (feed-table-candidate-char session md char))
    (:table (feed-table-char session md char))
    (:link-text (feed-link-text-char session md char))
    (:link-paren (feed-link-paren-char session md char))
    (:link-url (feed-link-url-char session md char))
    (t (feed-text-char session md char))))

(defun replay (session md text)
  (loop :for char :across text :do (feed-char session md char)))

;;; Deciding what a line is

(defun still-ambiguous-p (line)
  "True while LINE could still become something other than a paragraph."
  (let ((n (length line)) (first (char line 0)))
    (cond
      ((char= first #\#) (and (<= n 6) (every (lambda (c) (char= c #\#)) line)))
      ((char= first #\>) nil)
      ((member first '(#\- #\* #\+)) (= n 1))
      ((digit-char-p first)
       (or (and (<= n 9) (every #'digit-char-p line))
           (and (<= n 10) (member (char line (1- n)) '(#\. #\))))))
      ((char= first #\`)
       (let ((ticks (or (position-if-not (lambda (c) (char= c #\`)) line) n)))
         (or (= ticks n) (and (<= 3 ticks) (not (find #\Newline line))))))
      ((char= first #\|) t)
      (t nil))))

(defun feed-start-char (session md char)
  (cond
    ((and (zerop (length (md-line md))) (char= char #\Newline))
     (emit session md char)
     (setf (md-strong md) nil (md-emphasis md) nil (md-code-span md) 0 (md-line-marks md) 0))
    (t
     (growing-push (md-line md) char)
     (let ((line (md-line md)))
       (cond
         ((char= char #\Newline) (resolve-start session md))
         ((< 2000 (length line)) (resolve-start session md))
         ((still-ambiguous-p line) nil)
         (t (resolve-start session md)))))))

(defun resolve-start (session md)
  (classify-line session md (growing-string (md-line md)))
  (growing-clear (md-line md)))

(defun classify-line (session md text)
  (cond
    ((heading-line-p text) (start-heading session md text))
    ((fence-line-p text) (start-fence session md text))
    ((quote-line-p text) (start-quote session md text))
    ((list-line-p text) (start-list session md text))
    ((table-row-p text) (start-table-first session md text))
    (t (flush-as-text session md text))))

(defun flush-as-text (session md text)
  (setf (md-mode md) :text (md-baseline md) nil)
  (replay session md text))

(defun start-new-block (md)
  "A heading, quote, list item or fence never carries over a mark from before it:
emphasis does not cross a block boundary, only a soft line break inside one block."
  (setf (md-strong md) nil (md-emphasis md) nil (md-code-span md) 0))

;;; Headings, quotes, lists

(defun heading-line-p (text)
  (let ((hashes (or (position-if-not (lambda (c) (char= c #\#)) text) (length text))))
    (and (plusp hashes) (<= hashes 6) (< hashes (length text)) (char= (char text hashes) #\Space))))

(defun start-heading (session md text)
  (let* ((hashes (position-if-not (lambda (c) (char= c #\#)) text))
         (rest (subseq text (1+ hashes))))
    (start-new-block md)
    (emit-text session md (subseq text 0 (1+ hashes)) *dim-key*)
    (setf (md-baseline md) 'title-attribute (md-mode md) :text)
    (replay session md rest)))

(defun quote-line-p (text) (and (plusp (length text)) (char= (char text 0) #\>)))

(defun start-quote (session md text)
  (start-new-block md)
  (emit-text session md (subseq text 0 1) *dim-key*)
  (setf (md-baseline md) 'dim-attribute (md-mode md) :text)
  (replay session md (subseq text 1)))

(defun list-marker-length (text)
  "The length of a bullet or a numbered marker at the start of TEXT, or NIL."
  (cond
    ((and (plusp (length text)) (member (char text 0) '(#\- #\* #\+))
          (< 1 (length text)) (char= (char text 1) #\Space))
     2)
    ((and (plusp (length text)) (digit-char-p (char text 0)))
     (let ((digits (or (position-if-not #'digit-char-p text) (length text))))
       (when (and (<= digits 9) (< (1+ digits) (length text))
                  (member (char text digits) '(#\. #\)))
                  (char= (char text (1+ digits)) #\Space))
         (+ digits 2))))))

(defun list-line-p (text) (list-marker-length text))

(defun start-list (session md text)
  (let* ((n (list-marker-length text)) (marker (subseq text 0 n)))
    (start-new-block md)
    ;; The character the agent sent stays: "+" and "-" do not mean the same thing.
    (emit-text session md marker *dim-key*)
    (setf (md-baseline md) nil (md-mode md) :text)
    (replay session md (subseq text n))))

;;; Fenced code: the syntax of a mode Lem already has, found by the fence's language

(defparameter *language-aliases*
  '(("py" . "Python") ("js" . "JavaScript") ("jsx" . "JavaScript") ("ts" . "TypeScript")
    ("tsx" . "TypeScript") ("sh" . "posix-shell") ("bash" . "posix-shell") ("zsh" . "posix-shell")
    ("shell" . "posix-shell") ("yml" . "Yaml") ("rb" . "Ruby") ("rs" . "Rust")
    ("el" . "Emacs Lisp") ("elisp" . "Emacs Lisp") ("emacs-lisp" . "Emacs Lisp")
    ("common-lisp" . "Lisp") ("cl" . "Lisp"))
  "Names of a fenced code block that are not the name Lem gives its own mode.")

(defparameter *uncoloured-languages* '("markdown")
  "Names of a fenced code block that are shown without colours. Lem's Markdown
mode colours the code blocks inside its own text by scanning them again, and on a
block that is itself Markdown that scan does not end.")

(defun code-syntax-table (language)
  "The syntax table of the Lem major mode for LANGUAGE, or NIL if none is loaded
or LANGUAGE is one of *UNCOLOURED-LANGUAGES*."
  (and language (plusp (length language))
       (let ((name (or (cdr (assoc language *language-aliases* :test #'string-equal))
                       language)))
         (and (not (member name *uncoloured-languages* :test #'string-equal))
              (ignore-errors (get-syntax-table-by-mode-name name))))))

(defmacro with-syntax-highlight ((buffer) &body body)
  "Run BODY with ENABLE-SYNTAX-HIGHLIGHT true on BUFFER, then put back what it was:
SYNTAX-SCAN-REGION does nothing at all while it is false, which is the usual case
for a chat buffer."
  (let ((buffer-var (gensym)) (old (gensym)))
    `(let* ((,buffer-var ,buffer)
            (,old (variable-value 'enable-syntax-highlight :buffer ,buffer-var)))
       (setf (variable-value 'enable-syntax-highlight :buffer ,buffer-var) t)
       (unwind-protect (progn ,@body)
         (setf (variable-value 'enable-syntax-highlight :buffer ,buffer-var) ,old)))))

(defun fence-line-p (text)
  "A line of three or more backticks, whose text after them has no backtick in it:
one with a backtick there is not a fence (Markdown does not allow it), but a
paragraph whose backtick runs are inline code spans."
  (let ((ticks (or (position-if-not (lambda (c) (char= c #\`)) text) (length text))))
    (and (<= 3 ticks) (not (find #\` text :start ticks)))))

(defun start-fence (session md text)
  (flush-out session md) ; prose from the same chunk must land before FENCE-START is taken
  (let* ((ticks (position-if-not (lambda (c) (char= c #\`)) text))
         (lang (first (uiop:split-string
                       (string-trim '(#\Space #\Tab #\Return #\Newline) (subseq text ticks))
                       :separator " "))))
    (start-new-block md)
    (emit-text session md text *dim-key*) ; the fence line itself: shown, not hidden
    (flush-out session md)
    (setf (md-mode md) :code
          (md-fence-ticks md) ticks
          (md-fence-table md) (code-syntax-table lang)
          (md-fence-start md) (copy-point (session-output-point session) :right-inserting)
          (md-fence-line-start md) (copy-point (session-output-point session) :right-inserting)
          (md-fence-maybe-close md) t)))

(defun closing-fence-line-p (text ticks)
  (let ((trimmed (string-right-trim '(#\Space #\Tab #\Return #\Newline) text)))
    (and (plusp (length trimmed)) (<= ticks (length trimmed))
         (every (lambda (c) (char= c #\`)) trimmed))))

(defun flush-held-code (session md)
  (when (md-fence-maybe-close md)
    (setf (md-fence-maybe-close md) nil)
    (loop :for i :below (1- (length (md-line md))) :do (emit session md (char (md-line md) i)))))

(defun feed-code-char (session md char)
  (growing-push (md-line md) char)
  (cond
    ((char= char #\Newline)
     (cond
       ((and (md-fence-maybe-close md)
             (closing-fence-line-p (growing-string (md-line md)) (md-fence-ticks md)))
        (close-fence session md))
       (t
        (flush-held-code session md)
        (emit session md char)
        (flush-out session md)
        (highlight-code-line session md)
        (when (md-fence-line-start md) (delete-point (md-fence-line-start md)))
        (setf (md-fence-line-start md) (copy-point (session-output-point session) :right-inserting)
              (md-fence-maybe-close md) t)
        (growing-clear (md-line md)))))
    ((and (md-fence-maybe-close md) (member char '(#\` #\Space #\Tab #\Return)))
     nil)
    (t
     (flush-held-code session md)
     (emit session md char))))

(defun highlight-code-line (session md)
  (when (md-fence-table md)
    (with-point ((end (session-output-point session) :temporary))
      (character-offset end -1)
      (ignore-errors
       (with-syntax-highlight ((session-buffer session))
         (syntax-scan-region (md-fence-line-start md) end
                             :syntax-table (md-fence-table md) :recursive-check nil))))))

(defun close-fence (session md)
  (flush-out session md)
  (let ((table (md-fence-table md)) (start (md-fence-start md)))
    (when table
      (ignore-errors
       (with-syntax-highlight ((session-buffer session))
         (syntax-scan-region start (session-output-point session)
                             :syntax-table table :recursive-check nil)))
      ;; An attribute put on text already drawn does not always repaint on its
      ;; own; once per block, not once per line, is cheap enough to force it.
      (redraw-display :force t))
    (when start (delete-point start)))
  (when (md-fence-line-start md) (delete-point (md-fence-line-start md)))
  (setf (md-mode md) :start (md-fence-table md) nil (md-fence-start md) nil
        (md-fence-line-start md) nil (md-fence-maybe-close md) nil)
  ;; The closing fence line (empty here if the message just ended without one): shown, dimmed.
  (emit-text session md (growing-string (md-line md)) *dim-key*)
  (growing-clear (md-line md)))

;;; Tables: held whole, because their columns are not aligned until every row is in

(defun table-row-p (text) (and (find #\| text) t))

(defun split-row (text)
  "TEXT split at its unescaped '|', none of them inside a backtick span."
  (let* ((text (string-trim '(#\Space #\Tab #\Return #\Newline) text))
         (text (if (and (plusp (length text)) (char= (char text 0) #\|)) (subseq text 1) text))
         (text (if (and (plusp (length text)) (char= (char text (1- (length text))) #\|))
                  (subseq text 0 (1- (length text))) text))
         (n (length text)) (cells '()) (cell (make-growing)) (i 0))
    (loop :while (< i n)
          :do (let ((char (char text i)))
                (cond
                  ((and (char= char #\\) (< (1+ i) n) (char= (char text (1+ i)) #\|))
                   (growing-push cell #\|) (incf i 2))
                  ((char= char #\`)
                   (let* ((start i)
                          (ticks (progn (loop :while (and (< i n) (char= (char text i) #\`)) :do (incf i))
                                        (- i start)))
                          (close (search (make-string ticks :initial-element #\`) text :start2 i)))
                     (if close
                         (progn (growing-push cell (subseq text start (+ close ticks)))
                                (setf i (+ close ticks)))
                         (progn (growing-push cell (subseq text start)) (setf i n)))))
                  ((char= char #\|)
                   (push (growing-string cell) cells) (growing-clear cell) (incf i))
                  (t (growing-push cell char) (incf i)))))
    (push (growing-string cell) cells)
    (mapcar (lambda (c) (string-trim '(#\Space #\Tab) c)) (nreverse cells))))

(defun separator-cell-p (cell)
  (let* ((cell (string-trim '(#\Space #\Tab) cell))
         (start (if (and (plusp (length cell)) (char= (char cell 0) #\:)) 1 0))
         (end (if (and (< start (length cell)) (char= (char cell (1- (length cell))) #\:))
                  (1- (length cell)) (length cell))))
    (and (< start end) (every (lambda (c) (char= c #\-)) (subseq cell start end)))))

(defun separator-row-p (text)
  (let ((cells (split-row text))) (and cells (every #'separator-cell-p cells))))

(defun start-table-first (session md text)
  (declare (ignore session))
  (setf (md-mode md) :table-first (md-table-rows md) (list text)))

(defun feed-table-candidate-char (session md char)
  (growing-push (md-line md) char)
  (when (char= char #\Newline)
    (let ((line2 (growing-string (md-line md))))
      (growing-clear (md-line md))
      (if (separator-row-p line2)
          (setf (md-mode md) :table (md-table-separator md) line2)
          (let ((line1 (first (md-table-rows md))))
            (setf (md-table-rows md) '() (md-mode md) :text (md-baseline md) nil)
            (replay session md line1)
            (setf (md-mode md) :start)
            (replay session md line2))))))

(defun feed-table-char (session md char)
  (growing-push (md-line md) char)
  (when (char= char #\Newline)
    (let ((text (growing-string (md-line md))))
      (growing-clear (md-line md))
      (if (table-row-p text)
          (alexandria:appendf (md-table-rows md) (list text))
          (progn (render-table session md)
                 (setf (md-mode md) :start)
                 (replay session md text))))))

(defun emit-cell (session md text headerp)
  (emit-text session md text (list (and headerp 'title-attribute) nil nil nil)))

(defun emit-row (session md row headerp widths columns)
  (loop :for c :below columns :for width :in widths
        :do (emit-text session md "| " *dim-key*)
            (let* ((cell (or (nth c row) ""))
                   (pad (max 0 (- width (string-width cell)))))
              (emit-cell session md cell headerp)
              (emit-cell session md (make-string pad :initial-element #\Space) headerp))
            (emit-text session md " " *dim-key*))
  (emit-text session md "|" *dim-key*))

(defun render-table (session md)
  (let* ((rows (mapcar #'split-row (md-table-rows md)))
         (columns (reduce #'max rows :key #'length :initial-value 0))
         (widths (loop :for c :below columns
                       :collect (reduce #'max rows
                                        :key (lambda (row) (string-width (or (nth c row) "")))
                                        :initial-value 0))))
    (emit session md #\Newline)
    (emit-row session md (first rows) t widths columns)
    ;; The separator row is not realigned (it means nothing once aligned): shown as sent.
    (when (md-table-separator md)
      (emit session md #\Newline)
      (emit-text session md (string-right-trim '(#\Newline #\Return) (md-table-separator md))
                *dim-key*))
    (loop :for row :in (rest rows)
          :do (emit session md #\Newline)
              (emit-row session md row nil widths columns))
    (emit session md #\Newline) ; so whatever follows does not run into the last row
    (setf (md-table-rows md) '() (md-table-separator md) nil)))

;;; Paragraph text: inline code, bold, italic, links

(defun blank-char-p (char) (member char '(#\Space #\Tab #\Newline #\Return)))
(defun word-char-p (char) (alphanumericp char))

(defparameter *escapable* "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~"
  "Punctuation that a backslash before it can escape, as Markdown defines it.")

(defparameter *marks-per-line* 200
  "Marks drawn on one line before the rest of it is shown plain: a line with many
of them must not cost more to draw than one ordinary long line.")

(defun resolve-tick-run (session md)
  (let ((n (md-tick-run md)))
    (setf (md-tick-run md) 0)
    (incf (md-line-marks md))
    (cond
      ((and (plusp (md-code-span md)) (= n (md-code-span md)))
       (emit-text session md (make-string n :initial-element #\`) *dim-key*)
       (setf (md-code-span md) 0))
      ((plusp (md-code-span md))
       (dotimes (i n) (emit session md #\`)))
      (t
       (setf (md-code-span md) n)
       (emit-text session md (make-string n :initial-element #\`) *dim-key*)))))

(defun resolve-star-run (session md next)
  "NEXT is the character that is not part of the run, to tell an opening mark from a literal one."
  (let ((n (md-star-run md)) (char (md-star-char md)) (left-word (md-star-left-word md)))
    (setf (md-star-run md) 0)
    (incf (md-line-marks md))
    (cond
      ((and (char= char #\_) left-word (word-char-p next))
       ;; Between two letters or digits, "_" never was a mark.
       (dotimes (i n) (emit session md char)))
      ((and (= n 1) (md-emphasis md))
       (emit-text session md (string char) *dim-key*) (setf (md-emphasis md) nil))
      ((and (<= 2 n) (md-strong md))
       (emit-text session md (make-string 2 :initial-element char) *dim-key*)
       (setf (md-strong md) nil)
       (dotimes (i (- n 2)) (emit session md char)))
      ((blank-char-p next)
       (dotimes (i n) (emit session md char)))
      ((<= 2 n)
       (emit-text session md (make-string 2 :initial-element char) *dim-key*)
       (setf (md-strong md) t)
       (dotimes (i (- n 2)) (emit session md char)))
      (t
       (emit-text session md (string char) *dim-key*)
       (setf (md-emphasis md) t)))))

(defun feed-text-char (session md char)
  (prog1
      (cond
        ((plusp (md-tick-run md))
         (if (char= char #\`)
             (incf (md-tick-run md))
             (progn (resolve-tick-run session md) (feed-text-char session md char))))
        ((plusp (md-star-run md))
         (if (char= char (md-star-char md))
             (incf (md-star-run md))
             (progn (resolve-star-run session md char) (feed-text-char session md char))))
        ((plusp (md-code-span md))
         (cond
           ((char= char #\`) (setf (md-tick-run md) 1))
           ;; A code span with no closing mark by the next blank line is abandoned:
           ;; one lost backtick must not turn the rest of the answer into code.
           ((and (char= char #\Newline) (char= (md-last-char md) #\Newline))
            (setf (md-code-span md) 0)
            (emit session md char)
            (setf (md-mode md) :start (md-line-marks md) 0))
           (t (emit session md char))))
        ((md-escape-pending md)
         (setf (md-escape-pending md) nil)
         (if (find char *escapable*)
             (progn (emit-text session md "\\" *dim-key*) (emit session md char))
             (progn (emit session md #\\) (feed-text-char session md char))))
        ((char= char #\\) (setf (md-escape-pending md) t))
        ((char= char #\Newline)
         (emit session md char) (setf (md-mode md) :start (md-line-marks md) 0))
        ((< *marks-per-line* (md-line-marks md)) (emit session md char))
        ((char= char #\[) (setf (md-mode md) :link-text (md-link-text md) (make-growing)))
        ((member char '(#\* #\_))
         (setf (md-star-run md) 1 (md-star-char md) char
               (md-star-left-word md) (word-char-p (md-last-char md))))
        (t (emit session md char)))
    (setf (md-last-char md) char)))

;;; Links: held until "[text](address)" is confirmed, then put in whole, as one button

(defun feed-link-text-char (session md char)
  (cond
    ((char= char #\]) (setf (md-mode md) :link-paren))
    ((or (char= char #\Newline) (< 300 (length (md-link-text md))))
     (abandon-link session md char))
    (t (growing-push (md-link-text md) char))))

(defun feed-link-paren-char (session md char)
  (if (char= char #\()
      (setf (md-mode md) :link-url (md-link-url md) (make-growing) (md-link-depth md) 0)
      (abandon-link session md char)))

(defun feed-link-url-char (session md char)
  (cond
    ((and (char= char #\)) (zerop (md-link-depth md)))
     (finish-link session md))
    ((char= char #\() (incf (md-link-depth md)) (growing-push (md-link-url md) char))
    ((char= char #\)) (decf (md-link-depth md)) (growing-push (md-link-url md) char))
    ((or (blank-char-p char) (< 500 (length (md-link-url md))))
     (abandon-link session md char))
    (t (growing-push (md-link-url md) char))))

(defun finish-link (session md)
  "[TEXT](ADDRESS) is confirmed: put it in whole, as one button, brackets and
address dimmed, text kept in its own attribute."
  (flush-out session md)
  (let* ((text (growing-string (md-link-text md)))
         (address (growing-string (md-link-url md)))
         (whole (format nil "[~A](~A)" text address)))
    (with-point ((start (session-output-point session) :right-inserting))
      (put-button (session-output-point session) whole 'link-text-attribute
                 (open-link-callback session address))
      (with-point ((mark (copy-point start :temporary)))
        (character-offset mark 1)
        (put-text-property start mark :attribute 'dim-attribute)
        (character-offset mark (length text))
        (put-text-property mark (session-output-point session) :attribute 'dim-attribute))))
  (setf (md-mode md) :text (md-link-text md) nil (md-link-url md) nil))

(defun flush-link-as-text (session md)
  (let ((mode (md-mode md)))
    (emit session md #\[)
    (loop :for char :across (growing-string (md-link-text md)) :do (emit session md char))
    (when (member mode '(:link-paren :link-url)) (emit session md #\]))
    (when (eq mode :link-url)
      (emit session md #\()
      (loop :for char :across (growing-string (md-link-url md)) :do (emit session md char))))
  (setf (md-mode md) :text (md-link-text md) nil (md-link-url md) nil))

(defun abandon-link (session md char)
  "Not a link after all: show the brackets and text as the agent sent them."
  (flush-link-as-text session md)
  (feed-text-char session md char))

(defun web-address-p (address)
  (flet ((has-prefix (prefix)
           (and (<= (length prefix) (length address))
                (string-equal prefix address :end2 (length prefix)))))
    (or (has-prefix "http://") (has-prefix "https://"))))

(defun open-command (address)
  "The program and argument that open ADDRESS, per system. Does not go through
NAMESTRING (as OPEN-EXTERNAL-FILE does), which would collapse a URL's \"//\"."
  #+linux (list "xdg-open" address)
  #+darwin (list "open" address)
  #+(and windows (not (or linux darwin))) (list "explorer" address))

(defun open-url (address)
  (ignore-errors (uiop:launch-program (open-command address))))

(defun open-link-callback (session address)
  "Return opens only http(s), and only after asking, with the real address shown:
the text of a link can say anything, so only the address can be trusted."
  (lambda ()
    (if (web-address-p address)
        (ask session
             "Open this link?"
             (list (cons (visible address) 'title-attribute))
             (list (make-option :label "Open" :value t) (make-option :label "Cancel" :value nil))
             (lambda (value) (when value (open-url address))))
        (message "~A" (visible address)))))

;;; While the agent works: a moving indicator and the seconds, in the modeline

(defparameter *spinner-frames* #("⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"))
(defparameter *spinner-interval* 1000 "Milliseconds between frames of the working indicator.")

(defstruct indicator timer (frame 0) start)

(defun tick-indicator (buffer)
  "Advance the spinner, or stop it once the session is no longer working or shown."
  (let* ((indicator (buffer-value buffer 'indicator))
         (session (and indicator (buffer-session buffer))))
    (when indicator
      (if (and session (eq :working (session-state session)) (get-buffer-windows buffer))
          (setf (indicator-frame indicator)
                (mod (1+ (indicator-frame indicator)) (length *spinner-frames*)))
          (progn (stop-timer (indicator-timer indicator))
                 (setf (buffer-value buffer 'indicator) nil))))))

(defun start-indicator (buffer)
  (let ((indicator (make-indicator :start (or (buffer-value buffer 'working-since)
                                              (get-internal-real-time)))))
    (setf (indicator-timer indicator)
          (start-timer (make-timer (lambda () (tick-indicator buffer))) *spinner-interval* :repeat t)
          (buffer-value buffer 'indicator) indicator)
    indicator))

(defun reset-indicator (buffer)
  "A new turn begins: count the seconds from here, not from the turn before."
  (let ((now (get-internal-real-time)))
    (setf (buffer-value buffer 'working-since) now)
    (let ((indicator (buffer-value buffer 'indicator)))
      (when indicator (setf (indicator-start indicator) now)))))

(defun working-text (session)
  "\"working\", with a moving indicator and the seconds, while SESSION works.
Otherwise the plain name of the state."
  (if (not (eq :working (session-state session)))
      (string-downcase (session-state session))
      (let* ((buffer (session-buffer session))
             (indicator (or (buffer-value buffer 'indicator) (start-indicator buffer))))
        (format nil "working ~A ~Ds"
                (aref *spinner-frames* (indicator-frame indicator))
                (round (/ (- (get-internal-real-time) (indicator-start indicator))
                          internal-time-units-per-second))))))

;;; Tool calls: open and close one, or all of them

(defun toggle-tool-at-point (point)
  (let ((tool (text-property-at point 'acp-tool)))
    (unless tool (editor-error "There is no tool call here"))
    (setf (tool-open-p tool) (not (tool-open-p tool)))
    (redraw-area (tool-area tool))))

(defun toggle-all-tools (session)
  (let* ((tools (loop :for tool :being :each :hash-value :of (session-tools session)
                      :collect tool))
         (closed (remove-if #'tool-open-p tools)))
    (unless tools (editor-error "There is no tool call yet"))
    (dolist (tool (or closed tools))
      (setf (tool-open-p tool) (not (tool-open-p tool)))
      (redraw-area (tool-area tool)))))
