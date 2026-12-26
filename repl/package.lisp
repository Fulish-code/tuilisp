;;;; repl/package.lisp

(defpackage #:tuilisp-repl
  (:use #:cl #:tuilisp)
  (:documentation "A Lisp REPL drawn with TUILISP. TUILISP-REPL:REPL (in the system tuilisp-repl)
opens it on the terminal; MAKE-REPL, REPL-HANDLE-EVENT and MAKE-REPL-VIEW (in the system
tuilisp-repl/core, which is portable) put it inside an application of your own.")
  (:export
   ;; the whole terminal (system tuilisp-repl)
   #:repl
   ;; embedding
   #:make-repl #:repl-p #:repl-handle-event #:repl-view #:make-repl-view #:repl-cursor
   ;; working with it
   #:repl-evaluate #:repl-print #:repl-clear #:repl-text #:repl-set-text #:repl-busy-p
   #:repl-package #:repl-history #:repl-transcript
   #:repl-load-history #:repl-save-history))
