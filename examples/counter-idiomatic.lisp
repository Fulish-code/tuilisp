;;;; examples/counter-idiomatic.lisp
;;;;
;;;; counter-app.lisp written with the idiomatic API: DEFINE-APP, KEY-CASE, WITH-LAYOUT and
;;;; DEFINE-WIDGET, run by tuilisp-app. Up/+ and down/- change the counter, r resets it, a mouse
;;;; click shows where it happened, q or Ctrl+C quits. Needs tuilisp-app (and so tuilisp-ansi):
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-app")' --load examples/counter-idiomatic.lisp \
;;;;        --eval '(tuilisp-counter-idiomatic:main)' --eval '(quit)'

(defpackage #:tuilisp-counter-idiomatic
  (:use #:cl #:tuilisp)
  (:export #:main #:counter))

(in-package #:tuilisp-counter-idiomatic)

(define-widget centered-text ((text "") (style nil))
  (:render (area buffer)
    (render (paragraph text :style style :alignment :center) area buffer)))

(define-app counter
    ((count 0)
     (click nil))
  (:minimum-size 28 7)
  (:update (state message)
    (typecase message
      (mouse-event (when (eq (mouse-event-kind message) :down)
                     (setf click (list (mouse-event-column message) (mouse-event-row message)))))
      (t (key-case message
           (#\q :quit)
           ((:up #\+ #\=) (incf count))
           ((:down #\- #\_) (decf count))
           (#\r (setf count 0))))))
  (:view (state frame)
    (let ((area (frame-area frame)))
      (with-layout (:vertical 1 (:fill 1) 1 1 1 (:fill 1) 1 :in area)
          (size _ title _ clicked _ help)
        (flet ((show (where text &rest style)
                 (render-widget frame (make-centered-text :text text
                                                          :style (apply #'compose-style style))
                                where)))
          (show size (format nil "~D x ~D" (rect-width area) (rect-height area)) :dark-gray)
          (show title (format nil "Counter: ~D" count) :yellow :bold)
          (show clicked (if click
                            (format nil "Last click at column ~D, row ~D"
                                    (first click) (second click))
                            "Click anywhere")
                :cyan)
          (show help "up/+ down/- r reset q quit" :dark-gray))))))

(defun main ()
  "Run the counter on the terminal."
  (tuilisp-app:run-app 'counter :mouse t))
