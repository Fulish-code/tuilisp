;;;; mezzano/package.lisp

(defpackage #:tuilisp-mezzano
  (:use #:cl #:tuilisp)
  (:documentation "A native backend for TUILISP on Mezzano: cells are drawn into a window with
a monospace font and compositor events become TUILISP events.")
  (:export
   ;; backend
   #:mezzano-backend #:make-mezzano-backend #:mezzano-backend-window #:mezzano-backend-closed-p
   #:mezzano-backend-cell-size
   ;; events
   #:mezzano-event-source #:make-mezzano-event-source
   ;; application entry point
   #:with-mezzano-terminal
   ;; pure helpers, shared with the host tests
   #:color-rgb #:cell-pixels #:translate-key #:translate-key-modifiers #:translate-mouse-buttons
   #:pixel-to-cell))
