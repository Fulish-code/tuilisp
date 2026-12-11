;;;; examples/counter.lisp
;;;;
;;;; A counter driven by input events on a real terminal; see counter-app.lisp for what it does.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-ansi")' --load examples/counter.lisp --eval '(quit)'

(load (merge-pathnames "counter-app.lisp" *load-truename*))

(in-package #:tuilisp-counter)

(defun main ()
  (tuilisp-ansi:with-ansi-terminal (terminal :mouse t :events events)
    (run terminal events)))

(main)
