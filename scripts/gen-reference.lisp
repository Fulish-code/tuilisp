;;;; scripts/gen-reference.lisp
;;;;
;;;; Generate docs/reference.md from the exported symbols of TUILISP, TUILISP-ANSI and
;;;; TUILISP-APP and their documentation strings:
;;;;
;;;;   sbcl --non-interactive --load scripts/gen-reference.lisp
;;;;   ccl --batch --load scripts/gen-reference.lisp
;;;;   ecl --load scripts/gen-reference.lisp
;;;;
;;;; The symbols are grouped by the source file that defines them, in the order of the ASDF
;;;; system (which is the order of dependencies), and sorted by name inside a file, so the
;;;; output is the same on every run. The lambda lists are read from the definitions in the
;;;; source files (the forms are read, not evaluated), so they are the same on every
;;;; implementation. The documentation strings come from DOCUMENTATION.

(defpackage #:tuilisp-gen-reference
  (:use #:cl))

(in-package #:tuilisp-gen-reference)

(defvar *root*
  (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*)))

(defun load-systems ()
  "Load the systems and return the list of (SYSTEM-NAME PACKAGE-NAME) that could be loaded."
  (let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
        (loaded '()))
    (when (probe-file setup)
      (load setup))
    (require :asdf)
    (push (truename *root*) (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF")))
    (dolist (entry '(("tuilisp" "TUILISP") ("tuilisp-ansi" "TUILISP-ANSI")
                     ("tuilisp-app" "TUILISP-APP")))
      (handler-case
          (progn
            (if (find-package "QL")
                (funcall (find-symbol "QUICKLOAD" "QL") (first entry) :silent t)
                (funcall (find-symbol "LOAD-SYSTEM" "ASDF") (first entry)))
            (push entry loaded))
        (error (condition)
          (format *error-output* "~&Skipping ~A: ~A~%" (first entry) condition))))
    (nreverse loaded)))

(defun system-files (system-name)
  "The pathnames of the source files of the system, in load order."
  (let ((system (funcall (find-symbol "FIND-SYSTEM" "ASDF") system-name)))
    (loop for component in (funcall (find-symbol "COMPONENT-CHILDREN" "ASDF") system)
          collect (funcall (find-symbol "COMPONENT-PATHNAME" "ASDF") component))))

;;; Reading the source files

(defstruct definition
  "A name that a source file defines: its kind and, for functions, the lambda list."
  name kind lambda-list)

(defun read-forms (path package)
  "The top-level forms of the file PATH, read in PACKAGE, following IN-PACKAGE."
  (let ((*package* package)
        (*read-eval* t)
        (forms '()))
    (with-open-file (in path :external-format :utf-8)
      (handler-case
          (loop for form = (read in nil in)
                until (eq form in)
                do (push form forms)
                   (when (and (consp form) (eq (first form) 'in-package))
                     (let ((new (find-package (second form))))
                       (when new (setf *package* new)))))
        (error (condition)
          (format *error-output* "~&Stopped reading ~A: ~A~%" path condition))))
    (nreverse forms)))

(defun shorthand-definitions (keywords prefix-1 prefix-2)
  "The pairs of one-argument functions that DEFINE-COLOR-SHORTHANDS and
DEFINE-MODIFIER-SHORTHANDS define for each of KEYWORDS."
  (loop for keyword in keywords
        append (loop for prefix in (list prefix-1 prefix-2)
                     collect (make-definition
                              :name (intern (concatenate 'string prefix (symbol-name keyword))
                                            (find-package "TUILISP"))
                              :kind :function :lambda-list '(object)))))

(defun class-definitions (form kind)
  "The class and the slot readers and accessors that a DEFCLASS or DEFINE-CONDITION defines."
  (cons (make-definition :name (second form) :kind kind)
        (loop for slot in (fourth form)
              when (consp slot)
                append (loop for (option value) on (rest slot) by #'cddr
                             when (member option '(:reader :accessor))
                               collect (make-definition :name value :kind :generic-function
                                                        :lambda-list '(object))))))

(defun struct-definitions (form)
  "The structure and the functions that DEFSTRUCT defines for it."
  (let* ((spec (second form))
         (name (if (consp spec) (first spec) spec))
         (options (if (consp spec) (rest spec) '()))
         (conc-name (format nil "~A-" (symbol-name name)))
         (predicate (intern (format nil "~A-P" (symbol-name name)) (symbol-package name)))
         (copier (intern (format nil "COPY-~A" (symbol-name name)) (symbol-package name)))
         (constructors '())
         (default-constructor t)
         (slots (if (stringp (third form)) (cdddr form) (cddr form)))
         (result '()))
    (dolist (option options)
      (let ((key (if (consp option) (first option) option))
            (args (if (consp option) (rest option) '())))
        (case key
          (:conc-name (setf conc-name (if (first args) (string (first args)) "")))
          (:predicate (setf predicate (first args)))
          (:copier (setf copier (first args)))
          (:constructor
           (cond ((null args))
                 ((null (first args)) (setf default-constructor nil))
                 ((rest args) (push (cons (first args) (second args)) constructors)
                  (setf default-constructor nil))
                 (t (push (cons (first args) :keys) constructors)
                    (setf default-constructor nil)))))))
    (let ((slot-names (mapcar (lambda (slot) (if (consp slot) (first slot) slot)) slots)))
      (push (make-definition :name name :kind :structure) result)
      (when default-constructor
        (push (cons (intern (format nil "MAKE-~A" (symbol-name name)) (symbol-package name))
                    :keys)
              constructors))
      (dolist (constructor (reverse constructors))
        (push (make-definition :name (car constructor) :kind :function
                               :lambda-list (if (eq (cdr constructor) :keys)
                                                (cons '&key slot-names)
                                                (cdr constructor)))
              result))
      (when predicate
        (push (make-definition :name predicate :kind :function :lambda-list '(object)) result))
      (when copier
        (push (make-definition :name copier :kind :function :lambda-list '(object)) result))
      (dolist (slot slot-names)
        (push (make-definition :name (intern (format nil "~A~A" conc-name (symbol-name slot))
                                             (symbol-package name))
                               :kind :function :lambda-list '(object))
              result)))
    (nreverse result)))

(defun definitions-of (form)
  "A list of DEFINITIONs for what the top-level FORM defines."
  (when (consp form)
    (let ((operator (first form)))
      (flet ((named (kind &optional lambda-list)
               (list (make-definition :name (second form) :kind kind :lambda-list lambda-list))))
        (cond
          ((not (symbolp operator)) '())
          ((member (symbol-name operator) '("PROGN" "EVAL-WHEN") :test #'string=)
           (loop for sub in (if (string= (symbol-name operator) "PROGN") (rest form) (cddr form))
                 append (definitions-of sub)))
          ((string= (symbol-name operator) "DEFUN")
           (and (symbolp (second form)) (named :function (third form))))
          ((string= (symbol-name operator) "DEFMACRO") (named :macro (third form)))
          ((string= (symbol-name operator) "DEFGENERIC") (named :generic-function (third form)))
          ((string= (symbol-name operator) "DEFTYPE") (named :type (third form)))
          ((member (symbol-name operator) '("DEFVAR" "DEFPARAMETER") :test #'string=)
           (named :variable))
          ((string= (symbol-name operator) "DEFCONSTANT") (named :constant))
          ((string= (symbol-name operator) "DEFCLASS") (class-definitions form :class))
          ((string= (symbol-name operator) "DEFINE-CONDITION")
           (class-definitions form :condition))
          ((string= (symbol-name operator) "DEFSTRUCT") (struct-definitions form))
          ((string= (symbol-name operator) "DEFINE-COLOR-SHORTHANDS")
           (shorthand-definitions (rest form) "" "ON-"))
          ((string= (symbol-name operator) "DEFINE-MODIFIER-SHORTHANDS")
           (shorthand-definitions (rest form) "" "NOT-"))
          (t '()))))))

(defun header-comment (path)
  "The first paragraph of the comment at the top of the file PATH, after its title line."
  (with-open-file (in path :external-format :utf-8)
    (let ((lines '()))
      (loop for line = (read-line in nil nil)
            while (and line (>= (length line) 4) (string= ";;;;" line :end2 4))
            do (push (string-trim '(#\Space #\Return) (subseq line (min (length line) 5))) lines))
      (setf lines (rest (nreverse lines)))
      (let ((text '()))
        (loop for line in lines
              do (cond ((and (null text) (zerop (length line))))
                       ((zerop (length line)) (return))
                       (t (push line text))))
        (format nil "~{~A~^ ~}" (nreverse text))))))

;;; Writing the manual

(defun kind-label (kind)
  (ecase kind
    (:function "Function") (:generic-function "Generic function") (:macro "Macro")
    (:variable "Variable") (:constant "Constant") (:class "Class") (:condition "Condition")
    (:structure "Structure") (:type "Type") (:restart "Restart name")))

(defun doc-kind (kind)
  "The first argument of DOCUMENTATION to use for KIND."
  (case kind
    ((:function :generic-function :macro) 'function)
    ((:variable :constant) 'variable)
    (t 'type)))

(defvar *package-to-print-in* (find-package "CL-USER"))

(defun print-form (form)
  (let ((*package* *package-to-print-in*)
        (*print-case* :downcase) (*print-pretty* nil) (*print-readably* nil)
        (*print-right-margin* 100))
    (prin1-to-string form)))

(defun lambda-list-text (name kind lambda-list)
  (case kind
    ((:function :generic-function :macro)
     (print-form (cons name lambda-list)))
    (t nil)))

(defun exported-p (symbol package)
  (multiple-value-bind (found status) (find-symbol (symbol-name symbol) package)
    (and (eq found symbol) (eq status :external))))

(defun emit-symbol (out definition)
  (let* ((name (definition-name definition))
         (kind (definition-kind definition))
         (doc (documentation name (doc-kind kind)))
         (signature (lambda-list-text name kind (definition-lambda-list definition))))
    (format out "~%#### `~A`~%~%*~A*~%~%" (string-downcase (symbol-name name)) (kind-label kind))
    (when signature
      (format out "```lisp~%~A~%```~%~%" signature))
    (format out "~A~%" (or doc
                           (if (eq kind :restart)
                               "The name of a restart that functions of the library establish; see their documentation."
                               "(undocumented)")))))

(defun module-title (path)
  (pathname-name path))

(defun write-reference (stream systems)
  (format stream "# TUILISP reference~%~%")
  (format stream "This manual is generated by `scripts/gen-reference.lisp` from the exported symbols~%")
  (format stream "and their documentation strings. Do not edit it by hand: change the docstring~%")
  (format stream "and generate it again. Inside a module the symbols are sorted by name; the~%")
  (format stream "modules are in the order in which the system loads them.~%")
  (dolist (entry systems)
    (destructuring-bind (system-name package-name) entry
      (let* ((package (find-package package-name))
             (*package-to-print-in* package)
             (listed (make-hash-table :test #'eq))
             (exported '()))
        (do-external-symbols (symbol package)
          (push symbol exported))
        (format stream "~%## System `~A`, package `~(~A~)`~%" system-name package-name)
        (let ((count 0))
          (dolist (path (system-files system-name))
            (let ((found '())
                  (seen (make-hash-table :test #'equal)))
              (dolist (form (read-forms path package))
                (dolist (definition (definitions-of form))
                  (let ((name (definition-name definition)))
                    (when (and (symbolp name) (exported-p name package)
                               (not (gethash (list name (definition-kind definition)) seen)))
                      (setf (gethash (list name (definition-kind definition)) seen) t)
                      (push definition found)
                      (setf (gethash name listed) t)))))
              (when found
                (setf found (sort found #'string<
                                  :key (lambda (d)
                                         (format nil "~A ~A" (string-downcase
                                                              (symbol-name (definition-name d)))
                                                 (definition-kind d)))))
                (format stream "~%### Module `~A`~%~%" (module-title path))
                (let ((header (header-comment path)))
                  (when (plusp (length header))
                    (format stream "~A~%" header)))
                (dolist (definition found)
                  (incf count)
                  (emit-symbol stream definition)))))
          ;; Symbols that no definition form names, such as those a macro defines.
          (let ((rest (sort (remove-if (lambda (s) (gethash s listed)) exported) #'string<
                            :key #'symbol-name)))
            (when rest
              (format stream "~%### Other symbols~%")
              (dolist (symbol rest)
                (let ((kind (cond ((macro-function symbol) :macro)
                                  ((fboundp symbol) :function)
                                  ((find-class symbol nil) :class)
                                  ((boundp symbol) :variable)
                                  ((member (symbol-name symbol)
                                           '("SHOW-ERROR-PANEL" "SKIP-MESSAGE" "RENDER-PLACEHOLDER"
                                             "RETRY" "SKIP-WIDGET" "USE-MINIMUM-SIZE"
                                             "WAIT-FOR-RESIZE")
                                           :test #'string=)
                                   :restart)
                                  (t :type))))
                  (incf count)
                  (emit-symbol stream (make-definition
                                       :name symbol :kind kind
                                       :lambda-list (if (fboundp symbol) '(&rest arguments) nil)))))))
          (format stream "~%*~D entries.*~%" count))))))

(let* ((systems (load-systems))
       (path (merge-pathnames "docs/reference.md" *root*)))
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede
                            :external-format :utf-8)
    (write-reference out systems))
  (format t "~&Wrote ~A~%" (namestring (truename path))))
