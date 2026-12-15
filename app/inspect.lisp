;;;; app/inspect.lisp
;;;;
;;;; Looking at a running application from the REPL.

(in-package #:tuilisp-app)

(defun print-state-slots (state stream)
  (let ((*print-length* 8) (*print-level* 3) (*print-pretty* nil))
    (let ((names (declared-slot-names state)))
      (if names
          (dolist (name names)
            (format stream "~&    ~(~A~) = ~S~%" name
                    (if (slot-boundp state name) (slot-value state name) :unbound)))
          (format stream "~&    ~S~%" state)))))

(defun inspect-app (&optional app (stream *standard-output*))
  "Print a report on APP to STREAM: status, thread, frames, policies, the slots of the state, the
errors it caught and the screen. Returns APP. Use it as the first thing at the REPL."
  (let* ((app (current-app app))
         (state (app-state app)))
    (format stream "~&~A: ~(~A~)~%" (app-name app) (app-status app))
    (format stream "  thread ~A~%  frames ~D, queued ~D, refresh ~A, poll ~A~%"
            (and (app-thread app) (bt:thread-name (app-thread app)))
            (app-frame-count app) (length (app-queue app))
            (or (app-refresh-interval app) "off") (app-poll-interval app))
    (format stream "  policies: too small ~(~S~), widget errors ~(~S~), errors ~(~S~)~%"
            (app-too-small-policy app) (app-widget-error-policy app) (app-error-policy app))
    (format stream "  state, a ~S:~%" (class-name (class-of state)))
    (print-state-slots state stream)
    (let ((errors (app-errors app)))
      (if errors
          (progn (format stream "  errors, newest first:~%")
                 (dolist (failure errors)
                   (format stream "    ~(~A~)~@[ x~D~]: ~A~%" (app-failure-kind failure)
                           (and (> (app-failure-count failure) 1) (app-failure-count failure))
                           (first-line* (app-failure-message failure)))))
          (format stream "  no errors~%")))
    (let ((screen (app-screen app)))
      (when screen
        (format stream "  screen:~%")
        (dolist (line screen)
          (format stream "    |~A~%" (string-right-trim " " line)))))
    app))

(defun first-line* (string)
  (subseq string 0 (position #\Newline string)))

(defun inspect-in-emacs (&optional app)
  "Show APP (or its state) in the inspector of Emacs if SLIME (Swank) or Sly (Slynk) is connected,
by looking the function up at run time, so that this system depends on neither. Without one, print
INSPECT-APP. Returns APP."
  (let* ((app (current-app app))
         (function (or (find-external-function "INSPECT-IN-EMACS" "SWANK")
                       (find-external-function "INSPECT-IN-EMACS" "SLYNK"))))
    (if function
        (funcall function app)
        (inspect-app app))
    app))

(defun find-external-function (name package)
  (let ((package (find-package package)))
    (when package
      (multiple-value-bind (symbol status) (find-symbol name package)
        (when (and symbol (eq status :external) (fboundp symbol))
          (symbol-function symbol))))))
