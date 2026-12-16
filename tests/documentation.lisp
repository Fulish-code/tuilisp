;;;; tests/documentation.lisp
;;;;
;;;; Every exported symbol is documented. scripts/check-docs.lisp lists what is missing.

(in-package #:tuilisp/tests)

(def-suite docstrings :in tuilisp
  :description "Docstrings of the exported symbols.")

(in-suite docstrings)

(defun undocumented-exports (package)
  "The names of the exported symbols of PACKAGE that name a function, macro, generic function,
class, structure, condition or variable and have no documentation string."
  (let ((missing '()))
    (flet ((check (symbol kind doc)
             (when (or (null doc) (zerop (length doc)))
               (push (format nil "~A ~(~A~)" (symbol-name symbol) kind) missing))))
      (do-external-symbols (symbol package)
        (cond ((macro-function symbol)
               (check symbol :macro (documentation symbol 'function)))
              ((and (fboundp symbol) (not (special-operator-p symbol)))
               (check symbol :function (documentation symbol 'function))))
        (when (find-class symbol nil)
          (check symbol :class (documentation symbol 'type)))
        (when (boundp symbol)
          (check symbol :variable (documentation symbol 'variable)))))
    (sort missing #'string<)))

(defun documentation-round-trips-p ()
  "True if this implementation returns what (setf documentation) stored for a function
defined by DEFSTRUCT or DEFUN (ECL, for one, does not, so the checks below cannot run there)."
  (let ((package (make-package "TUILISP-TEST-DOC-PROBE" :use '("CL"))))
    (unwind-protect
         (let ((*package* package))
           (eval (read-from-string "(defstruct probe a)"))
           (let ((accessor (find-symbol "PROBE-A" package)))
             (setf (documentation accessor 'function) "Probe.")
             (equal (documentation accessor 'function) "Probe.")))
      (delete-package package))))

(test exported-symbols-have-docstrings
  (if (documentation-round-trips-p)
      (is (null (undocumented-exports "TUILISP"))
          "Exported symbols without a docstring: ~{~A~^, ~}" (undocumented-exports "TUILISP"))
      (skip "(setf documentation) does not round-trip on this implementation")))

(test the-checker-finds-a-missing-docstring
  (if (documentation-round-trips-p)
      (let ((package (make-package "TUILISP-TEST-UNDOCUMENTED" :use '("CL"))))
        (unwind-protect
             (let ((symbol (intern "NO-DOC" package)))
               (export symbol package)
               (setf (symbol-function symbol) (lambda ()))
               (is (equal '("NO-DOC function") (undocumented-exports package)))
               (setf (documentation symbol 'function) "Documented.")
               (is (null (undocumented-exports package))))
          (delete-package package)))
      (skip "(setf documentation) does not round-trip on this implementation")))
