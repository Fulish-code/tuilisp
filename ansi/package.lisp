;;;; ansi/package.lisp

(defpackage #:tuilisp-ansi
  (:use #:cl)
  (:import-from #:tuilisp #:size #:size-width #:size-height #:ansi-backend
                #:restore-terminal #:with-terminal)
  (:documentation "A real-terminal backend for TUILISP, with the platform code kept out of the core.")
  (:export #:make-terminal-backend #:with-ansi-terminal #:terminal-backend
           #:console-size #:make-utf8-output-stream #:make-ansi-event-source))
