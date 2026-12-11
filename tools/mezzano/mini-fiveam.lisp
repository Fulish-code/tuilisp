;;;; tools/mezzano/mini-fiveam.lisp
;;;;
;;;; The small part of FiveAM that the TUILISP tests use, for systems where FiveAM does not
;;;; load (Mezzano). It is only a test runner; the tests themselves stay unchanged.

(defpackage #:fiveam
  (:use #:cl)
  (:export #:def-suite #:in-suite #:test #:is #:is-true #:is-false #:signals #:finishes
           #:fail #:run! #:*results*))

(in-package #:fiveam)

(defvar *tests* '() "Registered tests, newest first, as (NAME . FUNCTION).")
(defvar *failures* 0)
(defvar *checks* 0)
(defvar *current-test* nil)
(defvar *results* nil)

(defmacro def-suite (name &key description in)
  (declare (ignore description in))
  `',name)

(defmacro in-suite (name)
  `',name)

(defun register-test (name function)
  (let ((entry (assoc name *tests*)))
    (if entry
        (setf (cdr entry) function)
        (push (cons name function) *tests*))))

(defmacro test (name &body body)
  (let ((name (if (consp name) (first name) name)))
    `(register-test ',name (lambda () ,@body))))

(defun report-failure (what)
  (incf *failures*)
  (format t "~&FAIL ~S: ~A~%" *current-test* what))

(defmacro is (form &rest message)
  (declare (ignore message))
  `(progn
     (incf *checks*)
     (unless ,form
       (report-failure ',form))))

(defmacro is-true (form &rest message)
  `(is ,form ,@message))

(defmacro is-false (form &rest message)
  (declare (ignore message))
  `(is (not ,form)))

(defmacro signals (condition &body body)
  `(progn
     (incf *checks*)
     (unless (handler-case (progn ,@body nil)
               (,condition () t))
       (report-failure '(signals ,condition ,@body)))))

(defmacro finishes (&body body)
  `(progn
     (incf *checks*)
     (handler-case (progn ,@body)
       (error (condition)
         (report-failure (format nil "~S signalled ~A" ',body condition))))))

(defun fail (&rest message)
  (incf *checks*)
  (report-failure (if message (apply #'format nil message) "explicit failure")))

(defun run! (&optional suite)
  "Run every registered test. Returns true when all checks passed."
  (declare (ignore suite))
  (setf *failures* 0 *checks* 0)
  (dolist (entry (reverse *tests*))
    (let ((*current-test* (car entry)))
      (handler-case (funcall (cdr entry))
        (error (condition)
          (report-failure (format nil "error: ~A" condition))))))
  (format t "~&Ran ~D tests, ~D checks, ~D failures.~%" (length *tests*) *checks* *failures*)
  (setf *results* (list (length *tests*) *checks* *failures*))
  (zerop *failures*))
