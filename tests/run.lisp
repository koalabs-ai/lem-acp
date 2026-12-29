;;;; Run every test from a Lem checkout:
;;;;   sbcl --load .qlot/setup.lisp --non-interactive --load /path/to/lem-acp/tests/run.lisp

(require :sb-introspect)
(asdf:load-asd (merge-pathnames "../lem-acp.asd" *load-truename*))
;; Everything at once: Lem 2.3.0 locks its packages and cannot be loaded twice.
(ql:quickload :lem-acp/tests :silent t)
;; RUN-SUITE for each package: ROVE:RUN finds no tests in a system like this one,
;; and says that all of them passed.
(uiop:quit (if (every #'rove:run-suite
                      '(:lem-acp/tests/client-test :lem-acp/tests/chat-test))
               0 1))
