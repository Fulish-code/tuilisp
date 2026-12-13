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

(defun make-pseudo-random (seed)
  "A function of N that returns integers in [0, N) from a fixed sequence, so that a failing
run can be reproduced on every implementation."
  (let ((state seed))
    (lambda (n)
      (setf state (mod (+ (* state 1103515245) 12345) (expt 2 31)))
      (mod (ash state -8) n))))
