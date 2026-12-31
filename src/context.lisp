;;;; Context without copy-paste: completing @ in the message, and sending code
;;;; straight from a buffer.
;;;;
;;;; Typing @ in the message offers the files of the project, the open buffers and
;;;; (cheaply) the symbols of the buffer the user came from. What a file or a buffer
;;;; completes to is sent as the protocol wants: a resource link, or the text itself
;;;; when the agent accepts embedded context, taken from the open buffer when there
;;;; is one, unsaved text and all. A file outside the project, or a protected name,
;;;; asks first: leaving the editor cannot be undone.

(in-package :lem-acp)

;;; What '@' can complete to

(defstruct (mention (:constructor make-mention (label kind &optional detail)))
  "A thing that '@' can complete to: a file, an open buffer, or (cheaply) a symbol."
  label kind detail)

(defun mention-needs-quoting-p (name)
  "True when NAME could not be read back as a plain '@token': it has a blank or an
'@' of its own."
  (some (lambda (character) (or (blank-p character) (char= character #\@))) name))

(defun mention-text (mention)
  "What gets inserted in the message when MENTION is chosen."
  (cond ((eq :symbol (mention-kind mention)) (mention-label mention))
        ((mention-needs-quoting-p (mention-label mention))
         (format nil "@\"~A\"" (mention-label mention)))
        (t (format nil "@~A" (mention-label mention)))))

(defun mention-char-p (character)
  "True for a character that can be part of an '@' query: anything but a blank or
another '@'."
  (and (characterp character) (not (blank-p character)) (char/= character #\@)))

(defun mention-boundary-p (character)
  "True for a character that may come right before a mention: a blank, or a mark
that opens something (a sentence may read \"(@file.lisp)\" or '@file.lisp'')."
  (and (characterp character) (or (blank-p character) (find character "([{\"'"))))

(defun filter-mentions (query mentions)
  "The MENTIONS whose label has QUERY in it, in any case; those that start with it first."
  (if (string= "" query)
      mentions
      (stable-sort (remove-if-not (lambda (mention)
                                    (search query (mention-label mention) :test #'char-equal))
                                  (copy-list mentions))
                   #'<
                   :key (lambda (mention)
                          (if (eql 0 (search query (mention-label mention) :test #'char-equal))
                              0 1)))))

(defparameter *most-files* 20000
  "A safety limit on the files offered after '@' when the project is not a Git one (a
deep tree with no .gitignore to narrow it down); past this the walk stops. Files
listed by Git itself are not capped here: completion already shows at most 100 at a
time, and cutting the list before that only hides files whose name is typed in full.")

(defun git-files (directory)
  "Relative paths of the files of the Git project at DIRECTORY, tracked or not but not
ignored. The second value is true when DIRECTORY is a Git project, whether or not it
has any such file; the first is NIL and the second NIL too when it is not one, or git
is not installed, so the caller knows to fall back to a plain walk."
  (when (exist-program-p "git")
    (multiple-value-bind (output error code)
        (uiop:run-program (list "git" "-c" "core.fsmonitor=false" "-C" directory "ls-files" "-z"
                                "--cached" "--others" "--exclude-standard")
                          :output '(:string :stripped nil) :error-output nil
                          :ignore-error-status t :external-format '(:utf-8 :replacement #\?))
      (declare (ignore error))
      (when (zerop code)
        (values (remove "" (uiop:split-string output :separator '(#\Nul)) :test #'string=) t)))))

(defun hidden-directory-p (directory)
  (let ((name (first (last (pathname-directory directory)))))
    (and name (plusp (length name)) (char= #\. (char name 0)))))

(defun walk-files (directory)
  "Relative paths of the files below DIRECTORY, skipping hidden folders and folders
that are links (which could cycle back on themselves), up to *MOST-FILES*. Used only
when DIRECTORY is not a Git project, or git is not installed."
  (let ((root (string-right-trim "/" (uiop:native-namestring directory)))
        (found '()))
    (labels ((relative (pathname)
               (let ((native (uiop:native-namestring pathname)))
                 (if (and (< (length root) (length native))
                         (uiop:string-prefix-p root native))
                     (string-left-trim "/" (subseq native (length root)))
                     native)))
             (walk (here)
               (when (<= (length found) *most-files*)
                 (dolist (file (ignore-errors (uiop:directory-files here)))
                   (push (relative file) found))
                 (dolist (sub (ignore-errors (uiop:subdirectories here)))
                   (unless (or (hidden-directory-p sub)
                               (link-target (string-right-trim "/" (uiop:native-namestring sub))))
                     (walk sub))))))
      (walk (uiop:ensure-directory-pathname directory)))
    (nreverse found)))

(defun project-files (directory)
  "Relative paths of the files of the project at DIRECTORY, or NIL when it has no
folder that makes sense, or is a Git project with nothing to offer (every file
ignored): falling back to a plain walk there would stop respecting .gitignore."
  (unless (too-wide-p directory)
    (multiple-value-bind (files git-p) (git-files directory)
      (if git-p files (walk-files directory)))))

(defun display-path (real directory)
  "REAL made relative to DIRECTORY, when it is inside; REAL itself otherwise."
  (if (inside-p real directory)
      (string-left-trim "/" (subseq real (length (string-right-trim "/" directory))))
      real))

(defun buffer-mentions (session)
  "The open buffers, as mentions: by their path in the project when they have a file,
their name otherwise. Conversations with an agent do not count."
  (let ((directory (session-directory session)))
    (loop :for buffer :in (buffer-list)
          :unless (or (buffer-temporary-p buffer) (buffer-session buffer))
          :collect (let* ((filename (buffer-filename buffer))
                         (real (and filename (real-path (uiop:native-namestring filename)))))
                    (make-mention (if real
                                      (visible (display-path real directory))
                                      (visible (buffer-name buffer)))
                                  :buffer "open")))))

(defun current-code-buffer ()
  "The most recently used buffer with a file, that is not a conversation with an agent."
  (find-if (lambda (buffer) (and (buffer-filename buffer) (not (buffer-session buffer))))
          (buffer-list)))

(defparameter *most-symbols* 300
  "Symbols offered after '@'; past this many the rest are left out.")

(defparameter *symbol-scan-limit* 1000000
  "Characters of a buffer scanned for symbols. Past this it would not be cheap.")

(defun cheap-symbols (buffer)
  "Distinct names of BUFFER made of symbol characters, four or more and starting with
a letter, in the order they first appear, up to *MOST-SYMBOLS*. A plain scan of the
text that is already in memory: cheap, not a real parse of the language."
  (let ((text (buffer-text buffer)))
    (when (<= (length text) *symbol-scan-limit*)
      (let ((seen (make-hash-table :test 'equal))
            (names '()))
        (with-current-syntax (buffer-syntax-table buffer)
          (let ((start nil))
            (dotimes (i (1+ (length text)))
              (let ((character (and (< i (length text)) (char text i))))
                (cond ((and character (syntax-symbol-char-p character))
                       (unless start (setf start i)))
                      (start
                       (let ((name (subseq text start i)))
                         (setf start nil)
                         (when (and (<= 4 (length name))
                                   (alpha-char-p (char name 0))
                                   (not (gethash name seen)))
                           (setf (gethash name seen) t)
                           (push name names)
                           (when (<= *most-symbols* (length names))
                             (return))))))))))
        (nreverse names)))))

(defun symbol-mentions ()
  "The symbols of the buffer the user came from, as mentions. NIL when there is none,
or scanning it would not be cheap."
  (let ((buffer (current-code-buffer)))
    (when buffer
      (loop :for name :in (cheap-symbols buffer)
            :collect (make-mention name :symbol (visible (buffer-name buffer)))))))

(defvar *mention-cache* nil
  "(directory . mentions) computed earlier in the '@' being completed right now; NIL
between one completion and the next, so a file made or a buffer opened since is seen.")

(defun session-mentions (session)
  "Every file, open buffer and symbol that '@' can complete to, in SESSION's project."
  (let ((directory (session-directory session)))
    (if (and *mention-cache* (equal (car *mention-cache*) directory))
        (cdr *mention-cache*)
        (let* ((buffers (buffer-mentions session))
               (open (mapcar #'mention-label buffers))
               (files (loop :for relative :in (project-files directory)
                           :for label := (visible relative)
                           :unless (member label open :test #'string=)
                           :collect (make-mention label :file "project"))))
          (let ((mentions (append buffers files (symbol-mentions))))
            (setf *mention-cache* (cons directory mentions))
            mentions)))))

;;; Completing '@' in the message

(defun at-query-start (point)
  "The position of the '@' that starts the mention ending at POINT, inside the
message being written, coming at the start of the message, after a blank or after an
opening mark (never inside a word, such as an e-mail address); NIL otherwise."
  (let ((session (buffer-session (point-buffer point))))
    (when session
      (with-point ((at point))
        (skip-chars-backward at #'mention-char-p)
        (when (and (point<= (session-input-point session) at)
                  (eql #\@ (character-at at -1)))
          (character-offset at -1)
          (when (or (point= at (session-input-point session))
                    (mention-boundary-p (character-at at -1)))
            at))))))

(defun mention-completion-items (session at point)
  "Completion items for the '@' at AT, with the query typed up to POINT."
  (with-point ((query-start at))
    (character-offset query-start 1)
    (let ((query (points-to-string query-start point)))
      (loop :for mention :in (filter-mentions query (session-mentions session))
            :collect (lem/completion-mode:make-completion-item
                      :label (mention-text mention)
                      :detail (string-downcase (symbol-name (mention-kind mention)))
                      :start at
                      :end point)))))

(defun mention-items (point)
  "The completion-mode spec function for '@': items for the mention ending at POINT,
or NIL when POINT is not after one."
  (let ((at (at-query-start point)))
    (when at
      (mention-completion-items (buffer-session (point-buffer point)) at point))))

(defun mention-items-async (point then)
  "The same items as MENTION-ITEMS, given to THEN. Registered as an async spec (even
though this calls THEN at once) so that RUN-COMPLETION always shows the popup instead
of its usual shortcut of inserting the only candidate by itself: right after '@', with
nothing typed yet, a project of one file must not complete itself with no key pressed."
  (funcall then (mention-items point)))

(define-command acp-at-sign () ()
  "Insert '@' and offer to complete a file, an open buffer, or (cheaply) a symbol."
  (insert-character (current-point) #\@)
  ;; Started fresh every time: a file made, or a buffer opened, since the last '@'
  ;; must be seen, and this keeps the list no older than one completion.
  (setf *mention-cache* nil)
  (lem/completion-mode:run-completion
   (lem/completion-mode:make-completion-spec #'mention-items-async :async t)))

(define-key *acp-mode-keymap* "@" 'acp-at-sign)

;;; Resolving '@' mentions of a message into content blocks

(defparameter *mention-trailing* ".,;:!?)]}'\""
  "Marks that ordinary prose puts right after a name, tried off when the name does
not resolve as written: \"ask @hello.lisp.\" or \"(@hello.lisp)\" still find the file.")

(defun quoted-mention-p (token)
  "True when TOKEN is of the form @\"...\", naming its text exactly."
  (and (< 1 (length token)) (char= #\" (char token 1))))

(defun mention-name (token)
  "The name that the '@...' TOKEN refers to, unquoted."
  (let ((rest (subseq token 1)))
    (if (quoted-mention-p token)
        (if (and (< 1 (length rest)) (char= #\" (char rest (1- (length rest)))))
            (subseq rest 1 (1- (length rest)))
            (subseq rest 1))
        rest)))

(defun resolve-mention-name (session rest)
  "What REST (a name, already unquoted) names: (:FILE real-path), (:BUFFER buffer),
or NIL when it names neither a real file nor an open buffer without one."
  (let ((real (real-path (if (uiop:string-prefix-p "/" rest)
                             rest
                             (format nil "~A/~A"
                                    (string-right-trim "/" (session-directory session))
                                    rest)))))
    (cond ((and real (or (buffer-of-file real) (ignore-errors (check-regular-file real))))
           (list :file real))
          (t
           (let ((buffer (find rest (buffer-list) :key #'buffer-name :test #'string=)))
             (when (and buffer (not (buffer-filename buffer)))
               (list :buffer buffer)))))))

(defun resolve-mention (session token)
  "What the '@...' TOKEN of a message names. A quoted name is tried exactly as
written; an ordinary one is tried as written and then, if that finds nothing, with
the marks of *MENTION-TRAILING* taken off the end, so a mention still works at the
end of a sentence."
  (let ((name (mention-name token)))
    (when (plusp (length name))
      (or (resolve-mention-name session name)
          (unless (quoted-mention-p token)
            (let ((trimmed (string-right-trim *mention-trailing* name)))
              (unless (or (string= trimmed name) (string= "" trimmed))
                (resolve-mention-name session trimmed))))))))

(defun read-mention-token (text at)
  "The '@...' token of TEXT starting at AT (the '@'), quoted with \" or not; NIL when
there is nothing after the '@', or a quote closes right away."
  (if (and (< (1+ at) (length text)) (char= #\" (char text (1+ at))))
      (let ((close (position #\" text :start (+ at 2))))
        (when (< (+ at 2) (or close (length text)))
          (subseq text at (if close (1+ close) (length text)))))
      (let ((end (or (position-if (lambda (c) (or (blank-p c) (char= c #\@)))
                                  text :start (1+ at))
                     (length text))))
        (when (< (1+ at) end)
          (subseq text at end)))))

(defun mention-tokens (text)
  "The distinct '@token's of TEXT that look like a mention: at the start of TEXT, or
after a blank or an opening mark, and with at least one character after the '@'."
  (let ((tokens '()))
    (loop :for i :from 0 :below (length text)
          :when (and (char= #\@ (char text i))
                     (or (zerop i) (mention-boundary-p (char text (1- i)))))
          :do (let ((token (read-mention-token text i)))
                (when token (push token tokens))))
    (nreverse (remove-duplicates tokens :test #'string= :from-end t))))

(defun ask-to-share (session real)
  "True when SESSION may send REAL to the agent: inside the project and not one of
*PROTECTED-NAMES* (or under .git/), or the user agrees when asked. Reading a file
through the editor only guards protected names for writing (files.lisp), but once a
mention sends one it cannot be taken back, so this asks for those too."
  (let ((protectedp (protected-p real (session-directory session)))
        (insidep (allowed-p session :read real)))
    (or (and insidep (not protectedp))
        (prompt-for-y-or-n-p
         (format nil "Let ~A read ~A? ~A"
                 (session-name session) (visible real)
                 (if protectedp
                     "It can run commands or change permissions"
                     "It is outside the project"))))))

(defparameter *largest-embedded* 200000
  "Characters of a file embedded as text; past this, or anything that looks binary,
goes as a resource link instead, which every agent accepts.")

(defun binary-p (real)
  "True when the start of REAL has a NUL byte: a plain, common test for binary
content, not a perfect one."
  (ignore-errors
   (with-open-file (in real :element-type '(unsigned-byte 8))
     (let* ((size (min 8000 (file-length in)))
            (buffer (make-array size :element-type '(unsigned-byte 8))))
       (read-sequence buffer in :end size)
       (and (find 0 buffer) t)))))

(defun embeddable-p (real)
  "True when REAL is short enough, and not binary, to embed as text."
  (let ((buffer (buffer-of-file real)))
    (if buffer
        (<= (length (buffer-text buffer)) *largest-embedded*)
        (and (ignore-errors (check-regular-file real *largest-embedded*))
             (not (binary-p real))))))

(defun unreserved-byte-p (byte)
  (or (<= 48 byte 57) (<= 65 byte 90) (<= 97 byte 122) (member byte '(45 46 95 126))))

(defun uri-encode-path (path)
  "PATH with every byte of its UTF-8 encoding percent-encoded, except the unreserved
ones and '/': what goes in a URI, where a raw '#', '%' or space would be misread."
  (with-output-to-string (out)
    (loop :for byte :across (sb-ext:string-to-octets path :external-format :utf-8)
          :do (cond ((= byte (char-code #\/)) (write-char #\/ out))
                    ((unreserved-byte-p byte) (write-char (code-char byte) out))
                    (t (format out "%~2,'0X" byte))))))

(defun resource-link-block (real directory)
  (object "type" "resource_link" "uri" (format nil "file://~A" (uri-encode-path real))
         "name" (visible (display-path real directory))))

(defun file-mention-blocks (session real)
  "A content block for REAL, after asking when it is outside the project or a
protected name. Too large, binary, or unreadable for any other reason goes as a
resource link instead of being left out silently: every agent accepts one."
  (when (ask-to-share session real)
    (list (if (and (session-embedded-context-p session)
                   (handler-case (embeddable-p real) (error () nil)))
             (handler-case
                 (object "type" "resource" "resource"
                        (object "uri" (format nil "file://~A" (uri-encode-path real))
                                "text" (read-text real)))
               (error () (resource-link-block real (session-directory session))))
             (resource-link-block real (session-directory session))))))

(defun buffer-mention-blocks (session buffer)
  "A content block for BUFFER, which has no file of its own."
  (let ((text (buffer-text buffer))
        (uri (format nil "buffer:~A" (buffer-name buffer))))
    (list (if (session-embedded-context-p session)
             (object "type" "resource" "resource" (object "uri" uri "text" text))
             (object "type" "text" "text" (format nil "~A~%```~%~A~%```" uri text))))))

(defun mention-blocks (session text)
  "Content blocks for the '@' mentions of TEXT that name a real file or an open
buffer, oldest first. An '@' that names neither is left as plain text, unchanged.
Computed again from TEXT every time a message is actually sent (chat.lisp's
SEND-NOW), not kept around: a message that waited its turn, or came back after the
user cancelled, must reflect whatever TEXT reads when it finally goes, not what it
read when first typed."
  (loop :for token :in (mention-tokens text)
        :for resolved := (resolve-mention session token)
        :when resolved
        :append (destructuring-bind (kind value) resolved
                 (ecase kind
                   (:file (file-mention-blocks session value))
                   (:buffer (buffer-mention-blocks session value))))))

;;; Sending code from a buffer, without going through the message

(defun send-ask (buffer start end &optional note)
  "Put a block for the text between START and END of BUFFER with the next message to
the chosen conversation, the way the selected text of acp-send-region already does,
and leave the cursor there so the user can add a question. Asks first when BUFFER's
own file is outside the project or a protected name. NOTE, when given, goes as its
own block, so it is sent even if the user never types a question of their own."
  (let* ((session (choose-session))
         (filename (buffer-filename buffer))
         (real (and filename (real-path (uiop:native-namestring filename)))))
    (when (and real (not (ask-to-share session real)))
      (editor-error "Not sent"))
    (let ((blocks (if note
                      (list (object "type" "text" "text" note) (region-block session buffer start end))
                      (list (region-block session buffer start end)))))
      (alexandria:appendf (session-draft-blocks session) blocks)
      (add-note session "This goes with your next message. C-c C-c drops it."))
    (switch-to-window (pop-to-buffer (session-buffer session)))
    (buffer-end (current-point))))

(define-command acp-send-buffer () ()
  "Put the whole current buffer with your next message to the agent."
  (send-ask (current-buffer) (buffer-start-point (current-buffer)) (buffer-end-point (current-buffer))))

(defun defun-region (point)
  "The start and end of the top-level form at POINT, or two equal points when the
mode has none, or POINT is not really inside one (for example, a blank line between
two functions)."
  (let ((begin (variable-value 'lem/language-mode:beginning-of-defun-function
                               :buffer (point-buffer point))))
    (if (not begin)
        (values (copy-point point :temporary) (copy-point point :temporary))
        (with-point ((start point))
          ;; A cursor already at the very start of a function would otherwise step
          ;; back to the previous one (that is what "beginning of defun" does, one
          ;; character before it would make no difference): nudge forward first, so
          ;; it lands on this one.
          (character-offset start 1)
          (funcall begin start 1)
          (with-point ((stop start))
            (let ((end (variable-value 'lem/language-mode:end-of-defun-function
                                       :buffer (point-buffer point))))
              (if end
                  (funcall end stop 1)
                  (funcall begin stop -1)))
            (if (point<= start point stop)
                (values start stop)
                (values (copy-point point :temporary) (copy-point point :temporary))))))))

(define-command acp-send-defun () ()
  "Put the function or top-level form at the cursor with your next message."
  (multiple-value-bind (start end) (defun-region (current-point))
    (when (point= start end)
      (editor-error "This mode has no functions to send"))
    (send-ask (current-buffer) start end)))

(defun soft-symbol (name package-name)
  "The symbol NAME interned in PACKAGE-NAME, when that package is loaded; NIL
otherwise. For the extensions below, which lem-acp does not depend on."
  (let ((package (find-package package-name)))
    (and package (find-symbol name package))))

(defun soft-funcall (name package-name &rest arguments)
  "Call the function NAME of PACKAGE-NAME with ARGUMENTS, when it is loaded and bound."
  (let ((symbol (soft-symbol name package-name)))
    (and symbol (fboundp symbol) (apply symbol arguments))))

(defparameter *note-sources*
  '(("LEM-LISP-MODE/INTERNAL" "BUFFER-COMPILATION-NOTES-OVERLAYS" "MESSAGE" nil)
    ("LEM-LSP-MODE/LSP-MODE" "BUFFER-DIAGNOSTIC-OVERLAYS" "DIAGNOSTIC" "DIAGNOSTIC-MESSAGE"))
  "Where the compiler and LSP notes of a buffer are kept, when their extension is
loaded: (package overlays-function plist-key message-function). MESSAGE-FUNCTION is
NIL when the plist value is already the text. Best effort: these are not a part of
Lem that every language is required to offer. Tests may bind this to their own, so
that the suite does not need either extension loaded.")

(defun note-at (buffer point)
  "The overlay and message of the compiler or LSP note at POINT, or NIL."
  (loop :for (package overlays-name key-name message-name) :in *note-sources*
        :do (dolist (overlay (soft-funcall overlays-name package buffer))
             (when (point<= (overlay-start overlay) point (overlay-end overlay))
               (let* ((key (soft-symbol key-name package))
                      (value (overlay-get overlay key)))
                 (return-from note-at
                   (list overlay (if message-name (soft-funcall message-name package value) value))))))))

(defparameter *error-context* 3
  "Lines shown around a compiler or LSP note.")

(defun lines-around (start end)
  "START and END widened by *ERROR-CONTEXT* whole lines."
  (with-point ((from start) (to end))
    (line-start from)
    (line-offset from (- *error-context*))
    (line-end to)
    (line-offset to *error-context*)
    (values from to)))

(define-command acp-send-error () ()
  "Put the compiler or LSP note at the cursor, with the lines around it, with your
next message. Needs lem-lisp-mode or lem-lsp-mode to be loaded."
  (destructuring-bind (&optional overlay message) (note-at (current-buffer) (current-point))
    (unless overlay
      (editor-error "There is no compiler or LSP note at the cursor"))
    (multiple-value-bind (start end) (lines-around (overlay-start overlay) (overlay-end overlay))
      (send-ask (current-buffer) start end (visible (text-of message))))))
