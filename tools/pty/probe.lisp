;;;; tools/pty/probe.lisp
;;;;
;;;; Opens a terminal with mouse, paste and focus reporting and writes every event it reads to
;;;; the file named by the PROBE_LOG environment variable, until the key Q. Driven by
;;;; drive.py through a pseudo-terminal.

(load "~/quicklisp/setup.lisp")
(push (uiop:pathname-parent-directory-pathname
       (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*)))
      asdf:*central-registry*)
(ql:quickload :tuilisp-ansi :silent t)

(with-open-file (log (uiop:getenv "PROBE_LOG") :direction :output :if-exists :supersede)
  (tuilisp-ansi:with-ansi-terminal (term :events source :mouse t :paste t :focus t)
    (declare (ignore term))
    (format log "ready~%")
    (finish-output log)
    (handler-case
        (loop repeat 300
              for event = (tuilisp:poll-event source 0.1)
              do (when event
                   (format log "~S~%" event)
                   (finish-output log))
              until (and event (tuilisp:key-event-p event)
                         (eql (tuilisp:key-event-code event) #\q)))
      (condition (condition)
        (format log "stopped: ~A~%" condition)))))
