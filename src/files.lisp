;;;; Files that the agent reads and writes through the editor.
;;;;
;;;; The agent sees the text of open buffers, saved or not. This file decides
;;;; which paths need a question first; chat.lisp asks it.

(in-package :lem-acp)

(defvar *protected-names*
  '(".git" ".claude" ".claude.json" ".codex" ".cursor" ".gemini" ".opencode" "opencode.json"
    "opencode.jsonc" ".vscode" ".zed" ".lem" ".mcp.json" "mcp.json" ".envrc"
    ".github" ".githooks" ".husky" ".devcontainer" ".gitconfig" ".gitmodules" ".ssh"
    ".profile" ".bashrc" ".bash_profile" ".bash_login" ".bash_logout" ".bash_aliases"
    ".zshrc" ".zshenv" ".zprofile" ".zlogin" ".zlogout" ".xprofile" ".xinitrc"
    ".config" ".gitlab-ci.yml" ".circleci" ".dir-locals.el")
  "Writing to a path with one of these names always asks first.
These files can run commands or change what an agent may do.")

(defparameter *largest-file* 20000000
  "Bytes of a file that an agent can read through the editor.")

(defun parent-of (path)
  (let ((slash (position #\/ path :from-end t)))
    (if (or (null slash) (zerop slash))
        "/"
        (subseq path 0 slash))))

(defun link-target (path)
  "Where the symbolic link PATH points, or NIL if it is not one.
Any other problem is an error: a link that cannot be read is not an ordinary file."
  (handler-case (sb-posix:readlink path)
    (sb-posix:syscall-error (condition)
      (unless (member (sb-posix:syscall-errno condition)
                      (list sb-posix:einval sb-posix:enoent sb-posix:enotdir))
        (error condition)))))

(defun real-path (path)
  "The absolute PATH without symbolic links. The file does not need to exist, and
neither does what a link points to. NIL when PATH is not acceptable: relative, going
up with '..', with control characters, which the system reads in another way, or with
a link that cannot be read.
The second value is every name on the way, those of the links too."
  (handler-case (resolve-path path)
    (error () nil)))

(defun resolve-path (path)
  (when (and (stringp path)
             (plusp (length path))
             (char= #\/ (char path 0))
             (notany (lambda (character) (or (< (char-code character) 32)
                                             (= (char-code character) 127)))
                     path))
    (let ((todo (uiop:split-string path :separator "/"))
          (done '())
          (names '())
          (links 0))
      (unless (member ".." todo :test #'string=)
        (loop :while todo
              :do (let ((name (pop todo)))
                    (cond ((or (string= name "") (string= name ".")))
                          ((string= name "..") ; inside a link
                           (pop done))
                          (t
                           (push name names)
                           (let ((target (link-target
                                          (format nil "~{/~A~}" (reverse (cons name done))))))
                             (cond ((null target)
                                    (push name done))
                                   ((< 40 (incf links)) ; they go around
                                    (return-from resolve-path nil))
                                   (t
                                    (when (uiop:string-prefix-p "/" target)
                                      (setf done '()))
                                    (setf todo (append (uiop:split-string target :separator "/")
                                                       todo)))))))))
        (values (if done (format nil "~{/~A~}" (reverse done)) "/")
                names)))))

(defun below-p (path directory)
  "True when PATH is DIRECTORY or is below it. Both are real."
  (let ((directory (string-right-trim "/" directory)))
    (or (string= path directory)
        (alexandria:starts-with-subseq (concatenate 'string directory "/") path))))

(defun inside-p (path directory)
  "True when the real PATH is DIRECTORY or is below it."
  (below-p path (or (real-path directory) directory)))

(defun protected-p (path &optional project)
  "True when PATH, or a link on its way, has a protected name.
The names of the folders where PROJECT is do not count for what is inside it."
  (multiple-value-bind (real names) (real-path path)
    (when (and real project (inside-p real project))
      (dolist (name (uiop:split-string (real-path project) :separator "/"))
        (unless (string-equal name ".git")
          (setf names (remove name names :test #'string= :count 1)))))
    (intersection names *protected-names* :test #'string-equal)))

(defun too-wide-p (directory)
  "True when DIRECTORY contains the home of the user: it is not one project."
  (inside-p (real-path (uiop:native-namestring (user-homedir-pathname)))
            directory))

(defparameter *too-wide-legend*
  (format nil "This is your home folder or above it, not one project: every file asks first.~%M-x acp-cd moves the conversation to a project.")
  "Shown under the first line of a conversation whose folder is too wide,
and again after M-x acp-cd to one that still is.")

(defun real-directory-p (path)
  "True when PATH is a real, existing directory. Checked with SB-POSIX:STAT
on the string itself, never by reading it as a CL pathname (where '[', '*'
or '?' are wild, not plain characters): the same care CHECK-REGULAR-FILE
already takes for a file."
  (let ((status (ignore-errors (sb-posix:stat path))))
    (and status (= sb-posix:s-ifdir (logand sb-posix:s-ifmt (sb-posix:stat-mode status))))))

(defun buffer-of-file (path)
  "The open buffer that visits the real PATH, or NIL."
  (find-if (lambda (buffer)
             (let ((filename (buffer-filename buffer)))
               (and filename
                    (equal path (real-path (uiop:native-namestring filename))))))
           (buffer-list)))

(defun slice-lines (text line limit)
  "LIMIT lines of TEXT from LINE, counted from 1. Either one can be NIL."
  (if (and (null line) (null limit))
      text
      (let* ((first (1- (max 1 (or line 1))))
             (start (loop :with start := 0
                          :repeat first
                          :for newline := (position #\Newline text :start start)
                          :do (if newline
                                  (setf start (1+ newline))
                                  (return (length text)))
                          :finally (return start)))
             (end (if limit
                      (loop :with end := start
                            :repeat (max 0 limit)
                            :for newline := (position #\Newline text :start end)
                            :do (if newline
                                    (setf end (1+ newline))
                                    (return (length text)))
                            :finally (return end))
                      (length text))))
        (subseq text start end))))

(define-condition file-does-not-exist (error) ())

(defun check-regular-file (path &optional largest)
  "Signal an error if PATH is there and is not a file with text, such as a pipe."
  (let ((status (ignore-errors (sb-posix:stat path))))
    (when status
      (unless (= sb-posix:s-ifreg (logand sb-posix:s-ifmt (sb-posix:stat-mode status)))
        (error "Not a regular file: ~A" path))
      (when (and largest (< largest (sb-posix:stat-size status)))
        (error "Too large to read through the editor: ~A" path)))
    status))

(defun read-text (path &optional line limit)
  (let ((buffer (buffer-of-file path)))
    ;; Agents read before they create a file, and need to know that it is not there.
    (unless (or buffer (check-regular-file path *largest-file*))
      (error 'file-does-not-exist))
    (slice-lines (if buffer
                     (buffer-text buffer)
                     (uiop:read-file-string (uiop:parse-native-namestring path)
                                            :external-format '(:utf-8 :replacement #\?)))
                 (and (integerp line) line)
                 (and (integerp limit) limit))))

(defun write-text (path text)
  (let ((buffer (buffer-of-file path))
        (pathname (uiop:parse-native-namestring path)))
    (check-type text string)
    (check-regular-file path)
    (ensure-directories-exist pathname)
    (if buffer
        (write-buffer buffer text)
        (with-open-file (out pathname :direction :output
                                      :if-exists :supersede
                                      :if-does-not-exist :create
                                      :external-format :utf-8)
          (write-string text out)))
    (values)))

(defun remove-returns (text)
  "TEXT with its lines ended only by #\\Newline."
  (with-output-to-string (out)
    (loop :for (character next) :on (coerce text 'list)
          :unless (and (eql character #\Return) (eql next #\Newline))
            :do (write-char character out))))

(defun write-buffer (buffer text)
  "Replace the text of BUFFER and save it. It can be undone like any edit."
  (when (eq :crlf (ignore-errors (encoding-end-of-line (buffer-encoding buffer))))
    ;; Saving adds the #\Return to every line.
    (setf text (remove-returns text)))
  (let ((line (line-number-at-point (buffer-point buffer)))
        (column (point-charpos (buffer-point buffer)))
        (*inhibit-read-only* t))
    (delete-between-points (buffer-start-point buffer) (buffer-end-point buffer))
    (insert-string (buffer-start-point buffer) text)
    (move-to-line (buffer-point buffer) (min line (buffer-nlines buffer)))
    (line-offset (buffer-point buffer) 0 column)
    (write-to-file-without-write-hook buffer (buffer-filename buffer))
    (buffer-unmark buffer)
    (update-changed-disk-date buffer)))
