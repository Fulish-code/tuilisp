;;;; tools/pty/app-probe.lisp
;;;;
;;;; A small application for tools/pty/drive-app.py. It runs on the real terminal (a pseudo-terminal
;;;; when driven by the script), writes its screen to the file in PROBE_SCREEN every 0.1 seconds
;;;; and loads and deletes the file PROBE_COMMANDS when it appears: the driver's way of typing at the
;;;; REPL to redefine things while the application runs.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (truename (merge-pathnames "../../" (directory-namestring *load-truename*)))
      (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF")))
(funcall (find-symbol "QUICKLOAD" "QL") "tuilisp-app" :silent t)

(defpackage #:probe (:use #:cl #:tuilisp))
(in-package #:probe)

(define-app probe
    ((count 0))
  (:update (state message)
    (key-case message
      (#\+ (incf count))
      (#\q :quit)))
  (:view (state frame)
    (render-widget frame (format nil "probe v1 count ~D size ~Dx~D" count
                                 (rect-width (frame-area frame)) (rect-height (frame-area frame)))
                   (frame-area frame))))

(defun write-screen (app)
  (with-open-file (out (sb-posix:getenv "PROBE_SCREEN") :direction :output :if-exists :supersede)
    (write-string (tuilisp-app:app-screen-string app) out)))

(let ((app (tuilisp-app:start-app 'probe))
      (commands (sb-posix:getenv "PROBE_COMMANDS")))
  (with-open-file (log (sb-posix:getenv "PROBE_LOG") :direction :output :if-exists :supersede)
    (format log "ready~%"))
  (loop while (tuilisp-app:app-running-p app)
        do (write-screen app)
           (when (probe-file commands)
             (load commands)
             (delete-file commands))
           (sleep 0.1))
  (write-screen app)
  (with-open-file (log (sb-posix:getenv "PROBE_LOG") :direction :output :if-exists :append)
    (format log "exited ~A~%" (tuilisp-app:app-status app))))
