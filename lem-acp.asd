;;;; Inside Lem everything this needs is already loaded. Naming it as a dependency
;;;; there would make ASDF compile and load the running editor again, which breaks
;;;; it. So Lem and its libraries are dependencies only outside Lem (for the tests).

;;; Compiled files contain expanded macros of Lem, so they only work with the Lem
;;; that made them. ASDF does not know that and would load old ones after an upgrade.
;;; This class puts the running Lem in their names: the date of the program, and
;;; where its source is (the tests run on a plain SBCL, the same for every Lem).

(defclass file-for-this-lem (cl-source-file) ())

(defun running-lem ()
  (sxhash (format nil "~A ~A"
                  (ignore-errors
                   (file-write-date (or #+sbcl sb-ext:*core-pathname*
                                        (first (raw-command-line-arguments)))))
                  (ignore-errors (system-source-directory "lem")))))

(defmethod output-files :around ((operation compile-op) (file file-for-this-lem))
  (values (mapcar (lambda (path)
                    (make-pathname :name (format nil "~A-~36R" (pathname-name path) (running-lem))
                                   :defaults path))
                  (call-next-method))
          t))

(defsystem "lem-acp"
  :version "0.4.0"
  :author "Miguel Valencia"
  :license "MIT"
  :description "Chat with coding agents in Lem through the Agent Client Protocol (ACP)"
  :homepage "https://github.com/koalabs-ai/lem-acp"
  :depends-on ("lem-acp/client" . #.(unless (find-package :lem)
                                      ;; After 2.3.0 "lem" is the whole program, with its windows
                                      (list (if (find-system "lem/core" nil) "lem/core" "lem"))))
  :default-component-class file-for-this-lem
  :pathname "src"
  :serial t
  :components ((:file "text")
               (:file "files")
               (:file "chat")
               (:file "review")
               (:file "status")
               (:file "image")
               (:file "commands")
               (:file "start")
               (:file "folder")
               (:file "sessions")
               (:file "context")
               (:file "render")
               (:file "style")
               (:file "reading")))

(defsystem "lem-acp/client"
  :author "Miguel Valencia"
  :license "MIT"
  :description "ACP client side: JSON-RPC over the standard input and output of an agent. Does not need Lem"
  :depends-on #.(unless (find-package :lem) '("alexandria" "bordeaux-threads" "yason"))
  :pathname "src"
  :components ((:file "client")))

(defsystem "lem-acp/tests"
  :author "Miguel Valencia"
  :license "MIT"
  :depends-on ("lem-acp" "lem-fake-interface" "rove")
  :default-component-class file-for-this-lem
  :pathname "tests"
  :serial t
  :components ((:file "client-test")
               (:file "chat-test")
               (:file "reading-test")
               (:file "start-test")
               (:file "sessions-test")
               (:file "folder-test")
               (:file "context-test")
               (:file "review-test")
               (:file "image-test")
               (:file "status-test")
               (:file "style-test")))
