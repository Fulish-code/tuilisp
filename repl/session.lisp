;;;; repl/session.lisp
;;;;
;;;; Evaluating what was typed. A session keeps the current package and the other variables that
;;;; a REPL remembers from one input to the next, and nothing that evaluated code writes or reads
;;;; reaches the terminal.

(in-package #:tuilisp-repl)

(defparameter *session-variables*
  '(* ** *** + ++ +++ / // /// - *package* *readtable* *print-base* *print-radix* *print-case*
    *print-circle* *print-length* *print-level* *print-pretty* *read-default-float-format*
    *read-base*)
  "The special variables that a session keeps between inputs.")

(defstruct (session (:constructor %make-session (values))
                    (:copier nil))
  (values '()))                         ; the values of *SESSION-VARIABLES*, in order

(defun make-session (&optional (package "COMMON-LISP-USER"))
  (let ((package (or (find-package package) (error "There is no package ~S." package))))
    (%make-session
     (mapcar (lambda (variable)
               (case variable
                 ((* ** *** + ++ +++ / // /// -) nil)
                 (*package* package)
                 (*print-circle* t)
                 (*print-length* 100)
                 (*print-level* 10)
                 (*print-pretty* t)
                 (t (symbol-value variable))))
             *session-variables*))))

(defun session-value (session variable)
  (nth (position variable *session-variables*) (session-values session)))

(defun condition-text (condition)
  (format nil "~A: ~A" (type-of condition)
          (handler-case (princ-to-string condition)
            (serious-condition () "(the report of this condition signals an error)"))))

(defun session-evaluate (session string output emit)
  "Read the forms of STRING and evaluate them one by one. What they write goes to the stream
OUTPUT, and reading from the terminal finds the end of the input. EMIT is called with a kind,
:VALUE, :ERROR or :NOTE, and a line or more of text. True if the stack or the heap ran out,
which may leave messages of the implementation itself on the terminal."
  (let ((exhausted nil))
   (progv *session-variables* (copy-list (session-values session))
    (unwind-protect
         (block evaluation
           (let* ((input (make-string-input-stream ""))
                  (both (make-two-way-stream input output))
                  (*standard-input* input)
                  (*standard-output* output)
                  (*error-output* output)
                  (*trace-output* output)
                  (*query-io* both)
                  (*debug-io* both)
                  (*terminal-io* both))
             (flet ((fail (condition)
                      (when (typep condition 'storage-condition)
                        (setf exhausted t))
                      (funcall emit :error (condition-text condition))
                      (return-from evaluation nil)))
               (let ((*debugger-hook* (lambda (condition hook)
                                        (declare (ignore hook))
                                        (fail condition)))
                     ;; SBCL asks this hook first, and BREAK goes past *DEBUGGER-HOOK*:
                     ;; without it a break would wait at a debugger that nobody sees.
                     #+sbcl
                     (sb-ext:*invoke-debugger-hook*
                       (lambda (condition hook)
                         (declare (ignore hook))
                         (fail condition))))
                 (handler-bind ((serious-condition #'fail))
                   (with-simple-restart (abort "Return to the REPL.")
                     (with-input-from-string (source string)
                       (loop for form = (read source nil source)
                             until (eq form source)
                             do (setf - form)
                                (let ((results (multiple-value-list (eval form))))
                                  (shiftf +++ ++ + form)
                                  (shiftf /// // / results)
                                  (shiftf *** ** * (first results))
                                  (if results
                                      (dolist (value results)
                                        (funcall emit :value (prin1-to-string value)))
                                      (funcall emit :note "; No values")))))))))))
      (setf (session-values session) (mapcar #'symbol-value *session-variables*))))
    ;; Now that the stack is unwound, free what filled the heap: SBCL does not always do it
    ;; before the next allocation fails.
    #+sbcl (when exhausted (sb-ext:gc :full t))
    exhausted))
