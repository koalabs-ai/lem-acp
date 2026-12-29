;;;; Run every test from a Lem checkout:
;;;;   sbcl --load .qlot/setup.lisp --non-interactive --load /path/to/lem-acp/tests/run.lisp

(require :sb-introspect)
;; Lem locks its packages, and compiling 2.3.0 from zero changes them after that.
(sb-ext:without-package-locks
  (ql:quickload '(:lem-fake-interface :rove) :silent t))
(asdf:load-asd (merge-pathnames "../lem-acp.asd" *load-truename*))
(asdf:load-system :lem-acp/tests)
;; RUN-SUITE for each package: ROVE:RUN finds no tests in a system like this one,
;; and says that all of them passed.
(uiop:quit (if (every #'rove:run-suite
                      '(:lem-acp/tests/client-test :lem-acp/tests/chat-test))
               0 1))
