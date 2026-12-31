;;;; Connects an agent's tool calls (its standard input and output) to the Unix
;;;; socket of one lem-acp conversation. No libraries, so it starts at once.
;;;;
;;;;   sbcl --script image-bridge.lisp AUTH-FILE
;;;;
;;;; AUTH-FILE (mode 600, written by Lem) has the socket's path on its first
;;;; line and the conversation's token on its second. Not an environment
;;;; variable (many MCP clients do not pass the parent's own environment to
;;;; the servers they start) and not the token itself on the command line
;;;; (where `ps` shows it to every user). Lem checks the token itself: this
;;;; program only moves bytes. It does not delete AUTH-FILE: an agent that
;;;; starts a tool server more than once for the same conversation (to list
;;;; its tools, then again to call one, say) must still find it there. Lem
;;;; removes it itself when the conversation ends.
;;;;
;;;; Ends itself, promptly, every way an MCP client can let go of a tool
;;;; server: standard input reaching its end, the socket closing, SIGTERM,
;;;; SIGHUP, and its own parent process ending (polled, since there is no
;;;; portable signal for that). END below is the only way any of these
;;;; stops it, and it never waits on anything: an earlier version called
;;;; (SB-EXT:EXIT :CODE 0) with no :ABORT, which unwinds cleanly and so can
;;;; wait for another thread to finish first — and the other thread here is
;;;; always one blocked reading something that, in exactly the cases this
;;;; must end for, is never going to arrive.

(require :sb-bsd-sockets)
(require :sb-posix)

(defun end (&optional (code 0))
  "Ends the whole process at once, from whichever thread calls it: no
unwinding, no cleanup forms, no waiting for any other thread — one of them
is always blocked reading something that may never come."
  (sb-ext:exit :code code :abort t))

(defun fail (control &rest arguments)
  (apply #'format *error-output* control arguments)
  (terpri *error-output*)
  (end 1))

(let ((auth-file (second sb-ext:*posix-argv*)))
  (unless auth-file
    (fail "image-bridge: an auth file is required"))
  (let (path token)
    (handler-case
        (with-open-file (in auth-file)
          (setf path (read-line in)
                token (read-line in)))
      (error (condition) (fail "image-bridge: cannot read ~A: ~A" auth-file condition)))
    (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
      (handler-case (sb-bsd-sockets:socket-connect socket path)
        (error (condition) (fail "image-bridge: cannot reach Lem: ~A" condition)))
      (let ((stream (sb-bsd-sockets:socket-make-stream
                     socket :input t :output t :element-type '(unsigned-byte 8) :buffering :none))
            (stdin (sb-sys:make-fd-stream 0 :input t :element-type '(unsigned-byte 8) :buffering :none))
            (stdout (sb-sys:make-fd-stream 1 :output t :element-type '(unsigned-byte 8) :buffering :none))
            (parent (sb-posix:getppid)))
        (flet ((copy (from to)
                 ;; Byte by byte, not READ-SEQUENCE: on a pipe, SBCL fills the
                 ;; whole buffer before returning, so it would wait for EOF
                 ;; instead of relaying what already arrived. Any error here
                 ;; (the socket reset, a closed pipe on a write) ends this
                 ;; copy the same way a clean EOF does: the caller always
                 ;; follows with END.
                 (handler-case
                     (loop :for byte := (read-byte from nil nil)
                           :while byte
                           :do (write-byte byte to)
                               (unless (listen from) (force-output to)))
                   (serious-condition () nil))))
          ;; SIGTERM and SIGHUP: end at once, the same as the other three ways.
          ;; ENABLE-INTERRUPT applies process-wide, not to one thread, so it
          ;; does not matter which thread actually receives the signal.
          (sb-sys:enable-interrupt sb-posix:sigterm (lambda (&rest args) (declare (ignore args)) (end)))
          (sb-sys:enable-interrupt sb-posix:sighup (lambda (&rest args) (declare (ignore args)) (end)))
          (write-sequence (sb-ext:string-to-octets (format nil "~A~%" token)) stream)
          (force-output stream)
          ;; The socket closing (Lem ending the conversation): read from it
          ;; returns, this thread ends, and so does the process.
          (sb-thread:make-thread (lambda () (copy stream stdout) (end)))
          ;; The parent process ending without closing this one's standard
          ;; input itself (some MCP clients do not): GETPPID changes once
          ;; this is reparented, which the kernel always does when a
          ;; process's parent exits. Checked twice a second, which is well
          ;; inside the two seconds an MCP client should ever need to wait.
          (sb-thread:make-thread (lambda ()
                                   (loop
                                     (sleep 0.5)
                                     (unless (= parent (sb-posix:getppid)) (end)))))
          ;; Standard input reaching its end (the ordinary way an MCP client
          ;; lets go of a tool server it started): this, the main thread,
          ;; returns, and the process ends.
          (copy stdin stream)
          (end))))))
