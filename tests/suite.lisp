;;;; tests/suite.lisp

(in-package #:tuilisp/tests)

(def-suite tuilisp
  :description "All TUILISP tests.")

(defun run-tests ()
  "Run every TUILISP test, print a report and return true if all of them passed."
  (run! 'tuilisp))
