;;;; scripts/check-docs.lisp
;;;;
;;;; List the exported symbols of TUILISP that have no documentation string:
;;;;
;;;;   sbcl --non-interactive --load scripts/check-docs.lisp
;;;;   ccl --batch --load scripts/check-docs.lisp
;;;;   ecl --load scripts/check-docs.lisp
;;;;
;;;; It loads the system TUILISP, and TUILISP-ANSI and TUILISP-APP when their dependencies
;;;; can be loaded, and checks the exported functions, generic functions, macros, classes,
;;;; structures, conditions and variables. The exit status is 0 if nothing is missing and 1
;;;; otherwise.

(defpackage #:tuilisp-check-docs
  (:use #:cl)
  (:export #:undocumented-symbols #:symbol-kinds))

(in-package #:tuilisp-check-docs)

(defun load-systems ()
  "Load the systems to check; return the list of package names that exist afterwards."
  (let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
        (root (merge-pathnames "../" (make-pathname :name nil :type nil
                                                    :defaults *load-truename*))))
    (when (probe-file setup)
      (load setup))
    (require :asdf)
    (push (truename root) (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF")))
    (dolist (system '("tuilisp" "tuilisp-ansi" "tuilisp-app"))
      (handler-case
          (if (find-package "QL")
              (funcall (find-symbol "QUICKLOAD" "QL") system :silent t)
              (funcall (find-symbol "LOAD-SYSTEM" "ASDF") system))
        (error (condition)
          (format t "~&Skipping ~A: ~A~%" system condition))))
    (remove-if-not #'find-package '("TUILISP" "TUILISP-ANSI" "TUILISP-APP"))))

(defun symbol-kinds (symbol)
  "The list of kinds SYMBOL names, among :macro :generic-function :function :class
:variable and :constant, each with whether it has a documentation string."
  (let ((kinds '()))
    (cond ((macro-function symbol)
           (push (cons :macro (documentation symbol 'function)) kinds))
          ((and (fboundp symbol) (not (special-operator-p symbol)))
           (push (cons (if (typep (fdefinition symbol) 'generic-function)
                           :generic-function
                           :function)
                       (documentation symbol 'function))
                 kinds)))
    (let ((class (find-class symbol nil)))
      (when class
        (push (cons :class (documentation symbol 'type)) kinds)))
    (when (boundp symbol)
      (push (cons (if (constantp symbol) :constant :variable)
                  (documentation symbol 'variable))
            kinds))
    ;; DEFTYPE without a class.
    (when (and (null (find-class symbol nil))
               (not (boundp symbol))
               (not (fboundp symbol))
               (documentation symbol 'type))
      (push (cons :type (documentation symbol 'type)) kinds))
    (nreverse kinds)))

(defun undocumented-symbols (package)
  "A sorted list of (SYMBOL . KIND) for the exported symbols of PACKAGE that have no docstring."
  (let ((missing '()))
    (do-external-symbols (symbol package)
      (dolist (kind (symbol-kinds symbol))
        (let ((doc (cdr kind)))
          (when (or (null doc) (zerop (length doc)))
            (push (cons symbol (car kind)) missing)))))
    (sort missing #'string< :key (lambda (entry)
                                   (format nil "~A ~A" (symbol-name (car entry)) (cdr entry))))))

(defun main ()
  (let ((total 0))
    (dolist (name (load-systems))
      (let ((missing (undocumented-symbols name)))
        (format t "~&~A: ~D exported symbols without a docstring~%" name (length missing))
        (dolist (entry missing)
          (format t "  ~(~A~) ~A~%" (cdr entry) (symbol-name (car entry))))
        (incf total (length missing))))
    (format t "~&Total: ~D~%" total)
    (finish-output)
    total))

(let ((total (main)))
  (if (find-package "UIOP")
      (funcall (intern "QUIT" "UIOP") (if (zerop total) 0 1))
      (progn
        #+sbcl (sb-ext:exit :code (if (zerop total) 0 1) :abort t)
        #+ccl (ccl:quit (if (zerop total) 0 1))
        #+ecl (ext:quit (if (zerop total) 0 1)))))
