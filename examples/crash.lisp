;;;; examples/crash.lisp
;;;;
;;;; Signals an error inside WITH-ANSI-TERMINAL. The console must come back to the normal
;;;; screen, in cooked mode, before the message below is printed.

(defpackage #:tuilisp-crash
  (:use #:cl #:tuilisp)
  (:import-from #:tuilisp-ansi #:with-ansi-terminal))

(in-package #:tuilisp-crash)

(handler-case
    (with-ansi-terminal (terminal)
      (draw terminal (lambda (frame)
                       (buffer-set-string (frame-buffer frame) 2 1
                                          "About to crash..." (style :fg :red :add-modifier :bold))))
      (sleep 1)
      (error "Deliberate failure"))
  (error (condition)
    (format t "~&Console restored; caught: ~A~%" condition)))
