;;;; tests/suite.lisp

(in-package #:tuilisp/tests)

(def-suite tuilisp
  :description "All TUILISP tests.")

(defun run-tests ()
  "Run every TUILISP test, print a report and return true if all of them passed."
  (run! 'tuilisp))

(defmacro do-cases ((vars &rest cases) &body body)
  "Run BODY once per case, with VARS bound to the values of the forms in that case.
The equivalent of rstest's #[case] lines:

  (do-cases ((a b expected)
             (1 2 3)
             (2 2 4))
    (is (= expected (+ a b))))"
  `(progn
     ,@(loop for case in cases
             collect `(let ,(mapcar #'list vars case)
                        (declare (ignorable ,@vars))
                        ,@body))))
