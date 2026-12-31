(uiop:define-package :lem-acp/tests/context-test
  (:use :cl :rove :lem-acp :lem-acp/client)
  (:import-from :lem-acp/tests/client-test :*fake-agent*)
  (:import-from :lem-acp/tests/chat-test
                :with-session :write-file :shows-p :run-events :state-p :press))
(in-package :lem-acp/tests/context-test)

;;; A prompt that would otherwise open a real window, answered without one.

(defmacro with-answer ((function value) &body body)
  (let ((old (gensym)))
    `(sb-ext:with-unlocked-packages (:lem-core)
       (let ((,old (symbol-function ,function)))
         (setf (symbol-function ,function)
               (lambda (&rest arguments) (declare (ignore arguments)) ,value))
         (unwind-protect (progn ,@body)
           (setf (symbol-function ,function) ,old))))))

(defun count-occurrences (string substring)
  (loop :with start := 0 :with count := 0
        :for pos := (search substring string :start2 start)
        :while pos
        :do (incf count) (setf start (+ pos (length substring)))
        :finally (return count)))

;;; Pure helpers

(deftest mention-tokens-test
  (ok (equal (lem-acp::mention-tokens "look at @a.txt and @b.txt@c")
             '("@a.txt" "@b.txt")))
  (ok (equal (lem-acp::mention-tokens "@a.txt again, @a.txt") '("@a.txt")))
  (ok (equal (lem-acp::mention-tokens "user@example.com is not one") '()))
  (ok (equal (lem-acp::mention-tokens "@") '()))
  (testing "ordinary punctuation right after a name"
    (ok (equal (lem-acp::mention-tokens "ask @hello.lisp.") '("@hello.lisp.")))
    (ok (equal (lem-acp::mention-tokens "ask @hello.lisp,") '("@hello.lisp,"))))
  (testing "an opening mark right before the '@'"
    (ok (equal (lem-acp::mention-tokens "(@hello.lisp)") '("@hello.lisp)")))
    (ok (equal (lem-acp::mention-tokens "'@hello.lisp'") '("@hello.lisp'"))))
  (testing "a quoted name, with a blank or an '@' of its own"
    (ok (equal (lem-acp::mention-tokens "look at @\"my file.txt\" now")
               '("@\"my file.txt\"")))
    (ok (equal (lem-acp::mention-tokens "look at @\"a@b.txt\" now")
               '("@\"a@b.txt\"")))))

(deftest mention-name-and-quoting-test
  (ok (equal (lem-acp::mention-name "@hello.lisp") "hello.lisp"))
  (ok (equal (lem-acp::mention-name "@\"my file.txt\"") "my file.txt"))
  (ok (not (lem-acp::quoted-mention-p "@hello.lisp")))
  (ok (lem-acp::quoted-mention-p "@\"my file.txt\""))
  (testing "mention-text quotes a name with a blank or an '@', for completion to insert"
    (ok (equal "@hello.lisp" (lem-acp::mention-text (lem-acp::make-mention "hello.lisp" :file nil))))
    (ok (equal "@\"my file.txt\"" (lem-acp::mention-text (lem-acp::make-mention "my file.txt" :file nil))))
    (ok (equal "@\"a@b.txt\"" (lem-acp::mention-text (lem-acp::make-mention "a@b.txt" :file nil))))
    (ok (equal "plain" (lem-acp::mention-text (lem-acp::make-mention "plain" :symbol nil))))))

(deftest filter-mentions-test
  (let ((mentions (list (lem-acp::make-mention "cart.py" :file nil)
                        (lem-acp::make-mention "cart.lisp" :file nil)
                        (lem-acp::make-mention "test_cart.py" :file nil))))
    (ok (equal (mapcar #'lem-acp::mention-label (lem-acp::filter-mentions "cart" mentions))
              '("cart.py" "cart.lisp" "test_cart.py")))
    (ok (equal (mapcar #'lem-acp::mention-label (lem-acp::filter-mentions "" mentions))
              '("cart.py" "cart.lisp" "test_cart.py")))
    (ok (equal (lem-acp::filter-mentions "zzz" mentions) '()))))

(deftest display-path-test
  (ok (equal (lem-acp::display-path "/a/b/c.txt" "/a/b") "c.txt"))
  (ok (equal (lem-acp::display-path "/x/c.txt" "/a/b") "/x/c.txt")))

(deftest uri-encode-path-test
  (ok (equal (lem-acp::uri-encode-path "/a/b c.txt") "/a/b%20c.txt"))
  (ok (equal (lem-acp::uri-encode-path "/a/100%.txt") "/a/100%25.txt"))
  (ok (equal (lem-acp::uri-encode-path "/a/b#c.txt") "/a/b%23c.txt"))
  (ok (equal (lem-acp::uri-encode-path "/a/b/c-d_e.ext") "/a/b/c-d_e.ext")))

(deftest cheap-symbols-test
  (let ((buffer (lem:make-buffer "*cheap-symbols*" :temporary t)))
    (unwind-protect
         (progn
           ;; Fundamental mode (no language loaded in the tests) does not treat '-'
           ;; as part of a symbol, so this uses plain words instead of a Lisp name.
           (lem:insert-string (lem:buffer-point buffer)
                              "(defun compute (session call) (list session call 12 ab))")
           (let ((names (lem-acp::cheap-symbols buffer)))
             (ok (member "compute" names :test #'string=))
             (ok (member "session" names :test #'string=))
             (testing "shorter than four characters, or starting with a digit, do not count"
               (ok (not (member "ab" names :test #'string=)))
               (ok (not (member "12" names :test #'string=))))))
      (lem:delete-buffer buffer))))

;;; '@', completed in a real message buffer

(deftest at-query-start-and-items-test
  (with-session (session project)
    (write-file (format nil "~Aworld.txt" project) "x")
    (let ((buffer (lem-acp::session-buffer session)))
      (testing "an '@' right after a blank, with a letter typed, offers items"
        (lem-acp::set-input session "")
        (lem:insert-string (lem:buffer-point buffer) "hello @wor")
        (ok (lem-acp::at-query-start (lem:buffer-point buffer)))
        (ok (lem-acp::mention-items (lem:buffer-point buffer))))
      (testing "an '@' with nothing typed after it still offers the list (shown as a
popup through acp-at-sign's async spec, which never inserts the only match by itself:
that is what stops a single-file project from completing with no key pressed)"
        (lem-acp::set-input session "")
        (lem:insert-string (lem:buffer-point buffer) "hello @")
        (ok (lem-acp::at-query-start (lem:buffer-point buffer)))
        (ok (lem-acp::mention-items (lem:buffer-point buffer))))
      (testing "an '@' inside a word, such as an e-mail address, is not a mention"
        (lem-acp::set-input session "")
        (lem:insert-string (lem:buffer-point buffer) "bob@wor")
        (ok (not (lem-acp::at-query-start (lem:buffer-point buffer)))))
      (testing "right at the start of the message"
        (lem-acp::set-input session "")
        (lem:insert-string (lem:buffer-point buffer) "@wor")
        (ok (lem-acp::at-query-start (lem:buffer-point buffer))))
      (testing "right after an opening mark"
        (lem-acp::set-input session "")
        (lem:insert-string (lem:buffer-point buffer) "(@wor")
        (ok (lem-acp::at-query-start (lem:buffer-point buffer))))
      (testing "the async wrapper calls back with the same items, synchronously"
        (lem-acp::set-input session "")
        (lem:insert-string (lem:buffer-point buffer) "hello @wor")
        (let ((called nil))
          (lem-acp::mention-items-async (lem:buffer-point buffer)
                                        (lambda (items) (setf called items)))
          (ok called))))))

(deftest mention-cache-refresh-test
  (with-session (session project)
    (write-file (format nil "~Aold.txt" project) "a")
    (let ((buffer (lem-acp::session-buffer session)))
      (lem-acp::set-input session "")
      (lem:insert-string (lem:buffer-point buffer) "@")
      (let ((before (mapcar #'lem-acp::mention-label (lem-acp::session-mentions session))))
        (ok (member "old.txt" before :test #'string=))
        (write-file (format nil "~Anew.txt" project) "b")
        (testing "without starting a new completion, the list is the one already cached"
          (ok (not (member "new.txt" (mapcar #'lem-acp::mention-label (lem-acp::session-mentions session))
                           :test #'string=))))
        (testing "acp-at-sign starts fresh, so a file made since is seen"
          (press session 'acp-at-sign)
          (ok (member "new.txt" (mapcar #'lem-acp::mention-label (lem-acp::session-mentions session))
                     :test #'string=)))))))

;;; Listing the files of a project

(deftest git-files-test
  (with-session (session project)
    (declare (ignore session))
    (uiop:run-program (list "git" "-C" project "init" "-q"))
    (write-file (format nil "~Akept.txt" project) "a")
    (write-file (format nil "~Aignored.txt" project) "b")
    (write-file (format nil "~A.gitignore" project) (format nil "ignored.txt~%"))
    (multiple-value-bind (files git-p) (lem-acp::git-files project)
      (ok git-p)
      (ok (member "kept.txt" files :test #'string=))
      (ok (not (member "ignored.txt" files :test #'string=)))
      (ok (member ".gitignore" files :test #'string=)))))

(deftest git-files-does-not-run-fsmonitor-test
  (with-session (session project)
    (declare (ignore session))
    (uiop:run-program (list "git" "-C" project "init" "-q"))
    (write-file (format nil "~Afile.txt" project) "x")
    (let ((marker (format nil "~Amarker" project))
          (hook (format nil "~Ahook.sh" project)))
      (write-file hook (format nil "#!/bin/sh~%touch ~A~%echo '{}'~%" marker))
      (uiop:run-program (list "chmod" "+x" hook))
      (uiop:run-program (list "git" "-C" project "config" "core.fsmonitor" hook))
      (lem-acp::git-files project)
      (ok (not (uiop:file-exists-p marker))))))

(deftest project-files-empty-git-test
  (with-session (session project)
    (declare (ignore session))
    (uiop:run-program (list "git" "-C" project "init" "-q"))
    (write-file (format nil "~Aignored.txt" project) "a")
    (write-file (format nil "~A.gitignore" project) (format nil "ignored.txt~%.gitignore~%"))
    (testing "every file ignored: nothing offered, not a walk that ignores .gitignore"
      (ok (null (lem-acp::project-files project))))))

(deftest walk-files-test
  (with-session (session project)
    (declare (ignore session))
    (write-file (format nil "~Avisible.txt" project) "a")
    (ensure-directories-exist (format nil "~A.hidden/" project))
    (write-file (format nil "~A.hidden/secret.txt" project) "b")
    (uiop:run-program (list "ln" "-s" "." (format nil "~Aloop" project)))
    (unwind-protect
         (let ((files (lem-acp::walk-files project)))
           (ok (member "visible.txt" files :test #'string=))
           (testing "a hidden folder does not count"
             (ok (not (find-if (lambda (f) (uiop:string-prefix-p ".hidden/" f)) files))))
           (testing "a folder that is a link to itself does not loop forever"
             (ok (not (find-if (lambda (f) (uiop:string-prefix-p "loop/" f)) files)))))
      (uiop:delete-file-if-exists (format nil "~Aloop" project)))))

;;; Resolving '@' mentions into content blocks

(deftest mentions-in-the-project
  (with-session (session project)
    (write-file (format nil "~Ahello.lisp" project) "(old text)")
    (testing "a project file, embedded since the agent accepts it"
      (let ((blocks (lem-acp::mention-blocks session "check @hello.lisp please")))
        (ok (= 1 (length blocks)))
        (ok (equal "resource" (ref (first blocks) "type")))
        (ok (equal "(old text)" (ref (first blocks) "resource" "text")))))
    (testing "the open buffer's unsaved text, not the one on disk"
      (let ((buffer (lem:find-file-buffer (format nil "~Ahello.lisp" project))))
        (lem:erase-buffer buffer)
        (lem:insert-string (lem:buffer-point buffer) "(new text)")
        (let ((blocks (lem-acp::mention-blocks session "check @hello.lisp")))
          (ok (equal "(new text)" (ref (first blocks) "resource" "text"))))
        (lem:delete-buffer buffer)))
    (testing "a resource link when the agent does not accept embedded context"
      (setf (lem-acp::session-capabilities session) nil)
      (let ((blocks (lem-acp::mention-blocks session "check @hello.lisp")))
        (ok (equal "resource_link" (ref (first blocks) "type")))
        (ok (equal "hello.lisp" (ref (first blocks) "name")))))
    (testing "a word that is not a real file or an open buffer is left alone"
      (ok (null (lem-acp::mention-blocks session "ask @nonsense about it"))))))

(deftest mention-punctuation-and-quoting-test
  (with-session (session project)
    (write-file (format nil "~Ahello.lisp" project) "(x)")
    (write-file (format nil "~Amy file.txt" project) "spaced")
    (testing "ordinary trailing punctuation is tried off"
      (ok (= 1 (length (lem-acp::mention-blocks session "check @hello.lisp."))))
      (ok (= 1 (length (lem-acp::mention-blocks session "check @hello.lisp,"))))
      (ok (= 1 (length (lem-acp::mention-blocks session "(@hello.lisp)")))))
    (testing "a quoted name with a blank resolves exactly"
      (let ((blocks (lem-acp::mention-blocks session "look at @\"my file.txt\"")))
        (ok (= 1 (length blocks)))
        (ok (search "spaced" (ref (first blocks) "resource" "text")))))
    (testing "an e-mail address is not a mention"
      (ok (null (lem-acp::mention-blocks session "write to bob@example.com"))))
    (testing "a uri is percent-encoded, the shown name is not"
      (setf (lem-acp::session-capabilities session) nil)
      (let ((blocks (lem-acp::mention-blocks session "look at @\"my file.txt\"")))
        (ok (search "my%20file.txt" (ref (first blocks) "uri")))
        (ok (equal "my file.txt" (ref (first blocks) "name")))))))

(deftest mentions-outside-the-project
  (with-session (session project)
    (let ((outside (format nil "~A-outside/secret.txt" (string-right-trim "/" project))))
      (write-file outside "top secret")
      (unwind-protect
           (progn
             (testing "declining leaves it out"
               (with-answer ('lem:prompt-for-y-or-n-p nil)
                 (ok (null (lem-acp::mention-blocks session (format nil "read @~A" outside))))))
             (testing "allowing sends it"
               (with-answer ('lem:prompt-for-y-or-n-p t)
                 (let ((blocks (lem-acp::mention-blocks session (format nil "read @~A" outside))))
                   (ok (= 1 (length blocks)))
                   (ok (search "top secret" (ref (first blocks) "resource" "text")))))))
        (uiop:delete-file-if-exists outside)))))

(deftest mention-odd-paths-test
  (with-session (session project)
    (testing "'..' and a control character resolve to nothing, not an error"
      (ok (null (lem-acp::mention-blocks session "look at @../etc/passwd")))
      (ok (null (lem-acp::mention-blocks session (format nil "look at @a~Ab.txt" (code-char 0))))))
    (testing "a symlink inside the project that points outside still asks"
      (let ((outside (format nil "~A-outside" (string-right-trim "/" project))))
        (ensure-directories-exist (format nil "~A/" outside))
        (write-file (format nil "~A/secret.txt" outside) "outside secret")
        (uiop:run-program (list "ln" "-s" (format nil "~A/secret.txt" outside)
                               (format nil "~Alink.txt" project)))
        (unwind-protect
             (progn
               (testing "declining leaves it out"
                 (with-answer ('lem:prompt-for-y-or-n-p nil)
                   (ok (null (lem-acp::mention-blocks session "check @link.txt")))))
               (testing "allowing sends the real target"
                 (with-answer ('lem:prompt-for-y-or-n-p t)
                   (let ((blocks (lem-acp::mention-blocks session "check @link.txt")))
                     (ok (= 1 (length blocks)))
                     (ok (search "outside secret" (ref (first blocks) "resource" "text")))))))
          (uiop:delete-file-if-exists (format nil "~Alink.txt" project))
          (uiop:delete-directory-tree (uiop:ensure-directory-pathname outside) :validate t))))))

(deftest protected-name-asks-test
  (with-session (session project)
    (ensure-directories-exist (format nil "~A.git/" project))
    (write-file (format nil "~A.git/config" project) "[core]")
    (testing "declining a protected name leaves it out, even inside the project"
      (with-answer ('lem:prompt-for-y-or-n-p nil)
        (ok (null (lem-acp::mention-blocks session "check @.git/config")))))
    (testing "allowing sends it"
      (with-answer ('lem:prompt-for-y-or-n-p t)
        (ok (= 1 (length (lem-acp::mention-blocks session "check @.git/config"))))))))

(deftest mention-too-large-or-binary-falls-back-test
  (with-session (session project)
    (let ((big (format nil "~Abig.txt" project))
          (binary (format nil "~Abinary.dat" project)))
      (with-open-file (out big :direction :output :if-exists :supersede)
        (dotimes (i (1+ (ceiling lem-acp::*largest-embedded* 10)))
          (write-string "0123456789" out)))
      (with-open-file (out binary :direction :output :if-exists :supersede
                               :element-type '(unsigned-byte 8))
        (write-byte 0 out) (write-byte 65 out))
      (testing "too large to embed goes as a resource link, not dropped"
        (let ((blocks (lem-acp::mention-blocks session "look at @big.txt")))
          (ok (= 1 (length blocks)))
          (ok (equal "resource_link" (ref (first blocks) "type")))))
      (testing "binary content goes as a resource link, not mangled text"
        (let ((blocks (lem-acp::mention-blocks session "look at @binary.dat")))
          (ok (= 1 (length blocks)))
          (ok (equal "resource_link" (ref (first blocks) "type"))))))))

(deftest mentions-of-a-buffer-with-no-file
  (with-session (session)
    (let ((buffer (lem:make-buffer "*scratch-ish*" :temporary nil)))
      (unwind-protect
           (progn
             (lem:insert-string (lem:buffer-point buffer) "scratch text")
             (testing "embedded, with a synthetic uri"
               (let ((blocks (lem-acp::mention-blocks session "look at @*scratch-ish*")))
                 (ok (equal "resource" (ref (first blocks) "type")))
                 (ok (equal "buffer:*scratch-ish*" (ref (first blocks) "resource" "uri")))))
             (testing "plain text, folded in a code block, without embedded context"
               (setf (lem-acp::session-capabilities session) nil)
               (let ((blocks (lem-acp::mention-blocks session "look at @*scratch-ish*")))
                 (ok (equal "text" (ref (first blocks) "type")))
                 (ok (search "scratch text" (ref (first blocks) "text"))))))
        (lem:delete-buffer buffer)))))

;;; The transcript shows what really went, including a resource link

(deftest resource-link-shown-in-transcript-test
  (with-session (session)
    (lem-acp::send-prompt session "hello"
                          (list (object "type" "resource_link" "uri" "file:///x.py" "name" "x.py")))
    (run-events (state-p session :ready))
    (ok (shows-p session "[file:///x.py]"))
    (ok (not (shows-p session "with the selected text")))))

;;; A message that waits, is cancelled, and comes back, does not send a mention twice

(deftest resend-after-cancel-does-not-double-mention-test
  (with-session (session project)
    (write-file (format nil "~Ahello.lisp" project) "(x)")
    (let ((buffer (lem-acp::session-buffer session)))
      (lem-acp::send-prompt session "slow")
      (run-events (lambda () (eq :working (lem-acp::session-state session))))
      (press session (lambda ()
                       (lem:buffer-end (lem:current-point))
                       (lem:insert-string (lem:current-point) "look at @hello.lisp")))
      (press session 'acp-return) ; queued: the agent is still working on "slow"
      (lem-acp::cancel-turn session) ; stops "slow" and brings the queued text back
      (run-events (state-p session :ready))
      (ok (equal "look at @hello.lisp" (lem-acp::input-string session)))
      (testing "sending it now carries exactly one mention, not two"
        (press session 'acp-return)
        (run-events (state-p session :ready))
        (ok (= 1 (count-occurrences (lem:buffer-text buffer) "[file://")))))))

(deftest resend-after-deleting-the-mention-sends-nothing-extra-test
  (with-session (session project)
    (write-file (format nil "~Ahello.lisp" project) "(x)")
    (let ((buffer (lem-acp::session-buffer session)))
      (lem-acp::send-prompt session "slow")
      (run-events (lambda () (eq :working (lem-acp::session-state session))))
      (press session (lambda ()
                       (lem:buffer-end (lem:current-point))
                       (lem:insert-string (lem:current-point) "look at @hello.lisp")))
      (press session 'acp-return)
      (lem-acp::cancel-turn session)
      (run-events (state-p session :ready))
      (lem-acp::set-input session "no file here anymore")
      (press session 'acp-return)
      (run-events (state-p session :ready))
      (ok (not (search "[file://" (lem:buffer-text buffer)))))))

;;; Sending code from a buffer, without going through the message

(deftest sending-from-a-buffer
  (with-session (session)
    (let ((buffer (lem:make-buffer "*send-from*"
                                  :directory (lem-acp::session-directory session)
                                  :temporary t)))
      (unwind-protect
           (progn
             (setf (lem:current-buffer) buffer)
             (lem:insert-string (lem:buffer-point buffer) "whole buffer text")
             (testing "the whole buffer waits for the next message, cursor left in it"
               (acp-send-buffer)
               (ok (= 1 (length (lem-acp::session-draft-blocks session))))
               (ok (search "whole buffer text" (ref (first (lem-acp::session-draft-blocks session))
                                                    "resource" "text")))
               (testing "the cursor is left in the conversation, ready for a question"
                 (ok (eq (lem-acp::session-buffer session) (lem:current-buffer))))
               (setf (lem-acp::session-draft-blocks session) '()))
             (testing "a mode with no notion of a function refuses"
               (setf (lem:current-buffer) buffer)
               (ok (signals (acp-send-defun))))
             (testing "no compiler or LSP note loaded here, so nothing to send"
               (setf (lem:current-buffer) buffer)
               (ok (signals (acp-send-error)))))
        (lem:delete-buffer buffer)))))

(deftest send-ask-asks-outside-the-project-test
  (with-session (session project)
    (let* ((outside-dir (format nil "~A-outside" (string-right-trim "/" project)))
           (outside-file (format nil "~A/secret.conf" outside-dir)))
      (ensure-directories-exist (format nil "~A/" outside-dir))
      (write-file outside-file "outside secret")
      (unwind-protect
           (let ((buffer (lem:find-file-buffer outside-file)))
             (unwind-protect
                  (progn
                    (testing "declining means nothing is queued"
                      (with-answer ('lem:prompt-for-y-or-n-p nil)
                        (setf (lem:current-buffer) buffer)
                        (ok (signals (acp-send-buffer))))
                      (ok (null (lem-acp::session-draft-blocks session))))
                    (testing "allowing queues it"
                      (with-answer ('lem:prompt-for-y-or-n-p t)
                        (setf (lem:current-buffer) buffer)
                        (acp-send-buffer))
                      (ok (= 1 (length (lem-acp::session-draft-blocks session))))
                      (setf (lem-acp::session-draft-blocks session) '())))
               (lem:delete-buffer buffer)))
        (uiop:delete-directory-tree (uiop:ensure-directory-pathname outside-dir) :validate t)))))

;;; acp-send-defun, with a made-up language where functions are blank-line-separated

(defun blank-line-p (point)
  (string= "" (string-trim '(#\Space #\Tab) (lem:line-string point))))

(defun at-buffer-start-p (point)
  (and (lem:first-line-p point) (lem:start-line-p point)))

(defun at-buffer-end-p (point)
  (and (lem:last-line-p point) (lem:end-line-p point)))

(defun group-start-p (point)
  (and (lem:start-line-p point) (not (blank-line-p point))
       (lem:with-point ((prev point))
         (not (and (lem:line-offset prev -1) (not (blank-line-p prev)))))))

(defun group-end-p (point)
  (and (lem:end-line-p point) (not (blank-line-p point))
       (lem:with-point ((next point))
         (not (and (lem:line-offset next 1) (not (blank-line-p next)))))))

(defun fake-begin-of-defun (point n)
  "Searches strictly before POINT, like a real beginning-of-defun: already being at a
function's start still looks for the previous one."
  (dotimes (i n)
    (unless (lem:character-offset point -1) (return-from fake-begin-of-defun))
    (loop :until (or (at-buffer-start-p point) (group-start-p point))
          :do (unless (lem:character-offset point -1) (return))))
  (lem:line-start point))

(defun fake-end-of-defun (point n)
  (dotimes (i n)
    (unless (lem:character-offset point 1) (return-from fake-end-of-defun))
    (loop :until (or (at-buffer-end-p point) (group-end-p point))
          :do (unless (lem:character-offset point 1) (return)))))

(defmacro with-fake-defun-buffer ((buffer) &body body)
  `(let ((,buffer (lem:make-buffer "*defun-region*" :temporary t)))
     (unwind-protect
          (progn
            (lem:insert-string (lem:buffer-point ,buffer) (format nil "one~%~%two~%~%three"))
            (setf (lem:variable-value 'lem/language-mode:beginning-of-defun-function :buffer ,buffer)
                  #'fake-begin-of-defun)
            (setf (lem:variable-value 'lem/language-mode:end-of-defun-function :buffer ,buffer)
                  #'fake-end-of-defun)
            ,@body)
       (lem:delete-buffer ,buffer))))

(deftest defun-region-test
  (testing "a mode with no notion of a function sends nothing extra"
    (let ((buffer (lem:make-buffer "*defun-region-none*" :temporary t)))
      (unwind-protect
           (progn
             (lem:insert-string (lem:buffer-point buffer) "plain text, no language mode")
             (multiple-value-bind (start end) (lem-acp::defun-region (lem:buffer-point buffer))
               (ok (lem:point= start end))))
        (lem:delete-buffer buffer))))
  (with-fake-defun-buffer (buffer)
    (flet ((region-at (line column)
             (lem:with-point ((point (lem:buffer-point buffer)))
               (lem:move-to-line point line)
               (lem:line-offset point 0 column)
               (lem-acp::defun-region point))))
      (testing "cursor exactly at the start of the second function: only that one"
        (multiple-value-bind (start end) (region-at 3 0)
          (ok (equal "two" (lem:points-to-string start end)))))
      (testing "cursor in the middle of it: the same function"
        (multiple-value-bind (start end) (region-at 3 1)
          (ok (equal "two" (lem:points-to-string start end)))))
      (testing "cursor right after it: still that one, not the next"
        (multiple-value-bind (start end) (region-at 3 3)
          (ok (equal "two" (lem:points-to-string start end)))))
      (testing "cursor on the blank line between two functions: none"
        (multiple-value-bind (start end) (region-at 4 0)
          (ok (lem:point= start end))))
      (testing "cursor in the first function"
        (multiple-value-bind (start end) (region-at 1 1)
          (ok (equal "one" (lem:points-to-string start end)))))
      (testing "cursor in the last function"
        (multiple-value-bind (start end) (region-at 5 2)
          (ok (equal "three" (lem:points-to-string start end))))))))

(deftest acp-send-defun-test
  (with-session (session)
    (with-fake-defun-buffer (buffer)
      (setf (lem:current-buffer) buffer)
      (lem:move-to-line (lem:current-point) 3)
      (lem:line-start (lem:current-point))
      (acp-send-defun)
      (ok (= 1 (length (lem-acp::session-draft-blocks session))))
      (ok (equal "two" (ref (first (lem-acp::session-draft-blocks session)) "resource" "text")))
      (setf (lem-acp::session-draft-blocks session) '()))))

;;; acp-send-error, with a made-up note (neither lem-lisp-mode nor lem-lsp-mode is
;;; loaded in these tests), so the suite does not need either.

(defun fake-note-overlays (buffer)
  (lem:buffer-value buffer 'fake-notes))

(deftest acp-send-error-with-a-note-test
  (with-session (session)
    (let ((buffer (lem:make-buffer "*has-a-note*"
                                   :directory (lem-acp::session-directory session)
                                   :temporary t)))
      (unwind-protect
           (progn
             (lem:insert-string (lem:buffer-point buffer) (format nil "one~%bad line~%three~%"))
             (lem:move-to-line (lem:buffer-point buffer) 2)
             (lem:line-start (lem:buffer-point buffer))
             (let* ((start (lem:copy-point (lem:buffer-point buffer) :temporary))
                    (end (lem:with-point ((e start)) (lem:line-end e) (lem:copy-point e :temporary)))
                    (overlay (lem:make-overlay start end 'lem-acp::dim-attribute)))
               (lem:overlay-put overlay 'fake-message "a bad line")
               (setf (lem:buffer-value buffer 'fake-notes) (list overlay)))
             (setf (lem:current-buffer) buffer)
             (lem:move-to-line (lem:current-point) 2)
             (let ((lem-acp::*note-sources*
                     '(("LEM-ACP/TESTS/CONTEXT-TEST" "FAKE-NOTE-OVERLAYS" "FAKE-MESSAGE" nil))))
               (acp-send-error))
             (ok (= 2 (length (lem-acp::session-draft-blocks session))))
             (ok (equal "a bad line" (ref (first (lem-acp::session-draft-blocks session)) "text")))
             (ok (search "bad line" (ref (second (lem-acp::session-draft-blocks session))
                                        "resource" "text")))
             (setf (lem-acp::session-draft-blocks session) '()))
        (lem:delete-buffer buffer)))))

;;; The whole way through, typing the message: what the agent really received

(deftest at-mention-end-to-end
  (with-session (session project)
    (write-file (format nil "~Ahello.lisp" project) "(it works)")
    (press session (lambda ()
                     (lem:buffer-end (lem:current-point))
                     (lem:insert-string (lem:current-point) "mentions check @hello.lisp")))
    (press session 'acp-return)
    (run-events (state-p session :ready))
    (ok (shows-p session (format nil "file://~Ahello.lisp" project)))
    (testing "the agent itself received a resource, with that uri"
      (ok (shows-p session "resource 1 resource_link 0"))
      (ok (shows-p session (format nil "file://~Ahello.lisp" project))))))
