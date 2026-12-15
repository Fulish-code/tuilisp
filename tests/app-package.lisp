;;;; tests/app-package.lisp

(defpackage #:tuilisp-app/tests
  (:use #:cl #:fiveam #:tuilisp #:tuilisp-app)
  (:export #:run-tests #:tuilisp-app))

(in-package #:tuilisp-app/tests)

(def-suite tuilisp-app
  :description "All tuilisp-app tests.")

(defun run-tests ()
  "Run every tuilisp-app test, print a report and return true if all of them passed."
  (run! 'tuilisp-app))

(defstruct (recording-backend (:include test-backend)
                              (:constructor %make-recording-backend (buffer)))
  (restored 0))

(defun make-recording-backend (width height)
  (%make-recording-backend (buffer (rect 0 0 width height))))

(defmethod restore-terminal ((backend recording-backend))
  (incf (recording-backend-restored backend)))

(defmacro with-test-app ((app state &rest keys &key (width 40) (height 6) &allow-other-keys)
                         &body body)
  "Start an application on a test backend of WIDTH x HEIGHT, fast refresh, run BODY with APP bound
to it and stop it afterwards. The other KEYS go to START-APP."
  (let ((backend (gensym "BACKEND"))
        (rest (loop for (key value) on keys by #'cddr
                    unless (member key '(:width :height)) append (list key value))))
    `(let* ((,backend (make-recording-backend ,width ,height))
            (,app (start-app ,state :backend ,backend ,@rest :refresh 0.02 :poll 0.01)))
       (unwind-protect (progn ,@body)
         (stop-app ,app :force t)))))

(defun wait-for (predicate &optional (timeout 5))
  "True if PREDICATE becomes true within TIMEOUT seconds."
  (let ((deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
    (loop
      (when (funcall predicate) (return t))
      (when (> (get-internal-real-time) deadline) (return nil))
      (sleep 0.005))))

(defun screen-line (app row)
  "Row ROW of the screen of APP without trailing spaces."
  (string-right-trim " " (nth row (app-screen app))))

(defun wait-for-line (app row text &optional (timeout 5))
  "Wait until row ROW of the screen of APP starts with TEXT; returns the row as it ended up."
  (wait-for (lambda () (let ((line (screen-line app row)))
                         (and line (>= (length line) (length text))
                              (string= text line :end2 (length text)))))
            timeout)
  (screen-line app row))

(defun redefine (form)
  "Evaluate FORM, which redefines classes or methods, without the notes about it."
  (handler-bind ((warning #'muffle-warning))
    (eval form)))

(defun key (code &rest modifiers)
  (key-event code :modifiers modifiers))
