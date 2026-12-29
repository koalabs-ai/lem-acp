;;;; Files that the agent reads and writes through the editor.
;;;;
;;;; The agent sees the text of open buffers, saved or not. This file decides
;;;; which paths need a question first; chat.lisp asks it.

(in-package :lem-acp)

(defparameter *protected-names*
  '(".git" ".claude" ".codex" ".cursor" ".gemini" ".opencode" ".vscode" ".zed" ".lem"
    ".mcp.json" "mcp.json" ".envrc")
  "Writing to a path with one of these names always asks first.
These files can run commands or change what an agent may do.")

(defun parent-of (path)
  (let ((slash (position #\/ path :from-end t)))
    (if (or (null slash) (zerop slash))
        "/"
        (subseq path 0 slash))))

(defun real-path (path)
  "The absolute PATH without symbolic links. The file does not need to exist.
NIL when PATH is relative or goes up with '..'."
  (when (and (plusp (length path))
             (char= #\/ (char path 0))
             (not (member ".." (uiop:split-string path :separator "/") :test #'string=)))
    (labels ((resolve (path)
               (let ((found (ignore-errors
                             (probe-file (uiop:parse-native-namestring path)))))
                 (cond (found
                        (string-right-trim "/" (uiop:native-namestring found)))
                       ((string= path "/")
                        "")
                       (t
                        (format nil "~A/~A"
                                (resolve (parent-of path))
                                (subseq path (1+ (position #\/ path :from-end t)))))))))
      (let* ((trimmed (string-right-trim "/" path))
             (resolved (if (string= trimmed "") "" (resolve trimmed))))
        (if (string= resolved "") "/" resolved)))))

(defun inside-p (path directory)
  "True when the real PATH is DIRECTORY or is below it."
  (let ((directory (string-right-trim "/" (or (real-path directory) directory))))
    (or (string= path directory)
        (alexandria:starts-with-subseq (concatenate 'string directory "/") path))))

(defun protected-p (path)
  (intersection (uiop:split-string path :separator "/") *protected-names*
                :test #'string-equal))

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

(defun read-text (path &optional line limit)
  (let ((buffer (buffer-of-file path)))
    ;; Agents read before they create a file, and need to know that it is not there.
    (unless (or buffer (probe-file (uiop:parse-native-namestring path)))
      (error 'file-does-not-exist))
    (slice-lines (if buffer
                     (buffer-text buffer)
                     (uiop:read-file-string (uiop:parse-native-namestring path)
                                            :external-format :utf-8))
                 line limit)))

(defun write-text (path text)
  (let ((buffer (buffer-of-file path))
        (pathname (uiop:parse-native-namestring path)))
    (ensure-directories-exist pathname)
    (if buffer
        (write-buffer buffer text)
        (with-open-file (out pathname :direction :output
                                      :if-exists :supersede
                                      :if-does-not-exist :create
                                      :external-format :utf-8)
          (write-string text out)))
    (values)))

(defun write-buffer (buffer text)
  "Replace the text of BUFFER and save it. It can be undone like any edit."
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
