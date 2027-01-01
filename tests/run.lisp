;;;; Run every test from a Lem checkout:
;;;;   sbcl --load .qlot/setup.lisp --non-interactive --load /path/to/lem-acp/tests/run.lisp

(require :sb-introspect)
;; The tests must never read or write the settings of the person who runs them:
;; Lem's own folder is an empty temporary one from here on.
(setf (uiop:getenv "LEM_HOME")
      (namestring (ensure-directories-exist
                   (format nil "~Alem-acp-tests-~36R/" (uiop:temporary-directory)
                           (random (expt 36 8) (make-random-state t))))))
(asdf:load-asd (merge-pathnames "../lem-acp.asd" *load-truename*))
;; Everything at once: Lem 2.3.0 locks its packages and cannot be loaded twice.
(ql:quickload :lem-acp/tests :silent t)
;; RUN-SUITE for each package: ROVE:RUN finds no tests in a system like this one,
;; and says that all of them passed.
(uiop:quit (if (every #'rove:run-suite
                      '(:lem-acp/tests/client-test :lem-acp/tests/chat-test
                        :lem-acp/tests/reading-test
                        :lem-acp/tests/start-test
                        :lem-acp/tests/sessions-test
                        :lem-acp/tests/folder-test
                        :lem-acp/tests/context-test
                        :lem-acp/tests/review-test
                        :lem-acp/tests/image-test
                        :lem-acp/tests/status-test
                        :lem-acp/tests/style-test))
               0 1))
