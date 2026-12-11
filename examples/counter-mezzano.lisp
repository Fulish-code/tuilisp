;;;; examples/counter-mezzano.lisp
;;;;
;;;; The counter in a Mezzano window; see counter-app.lisp for what it does. With the core and
;;;; the backend loaded (tools/mezzano/load-backend.lisp does that from a file server), load this
;;;; file and call (tuilisp-counter::main), or run it in a thread of its own:
;;;;
;;;;   (mezzano.supervisor:make-thread #'tuilisp-counter::main :name "TUILISP counter")

(load (merge-pathnames "counter-app.lisp" *load-truename*))

(in-package #:tuilisp-counter)

(defun main ()
  (tuilisp-mezzano:with-mezzano-terminal (terminal :title "TUILISP counter" :events events)
    (run terminal events)))
