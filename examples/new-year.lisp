;;;; examples/new-year.lisp
;;;;
;;;; Fireworks for 2027, drawn on a canvas: rockets climb, burst into sparks, and the sparks slow
;;;; down and fall. Every spark is an object, and SHAPE says which way each one of a burst flies.
;;;;
;;;;   (ql:quickload "tuilisp-app")
;;;;   (load "examples/new-year.lisp")
;;;;   (tuilisp-new-year:main)

(defpackage #:tuilisp-new-year
  (:use #:cl #:tuilisp)
  (:export #:main))

(in-package #:tuilisp-new-year)

(defparameter *colors* '(:light-red :light-yellow :light-green :light-cyan :light-magenta))
(defvar *sparks* '())
(defvar *rockets* '() "Each one is (X Y HEIGHT COLOR).")
(defvar *bursts* 0)
(defvar *seed* 2027)

(defun roll (n)
  "An integer below N. The same ones every time, so that the show can be drawn again."
  (setf *seed* (mod (+ (* *seed* 1103515245) 12345) 2147483648))
  (mod (ash *seed* -16) n))

(defun pick (list)
  (nth (roll (length list)) list))

(defun shape (a)
  "The direction of the spark at the angle A of a burst, as two values: a circle."
  (values (cos a) (sin a)))

(defclass spark ()
  ((x :initarg :x :accessor x)
   (y :initarg :y :accessor y)
   (vx :initarg :vx :accessor vx)
   (vy :initarg :vy :accessor vy)
   (color :initarg :color :accessor color)
   (life :initarg :life :accessor life)))

(defgeneric move (spark)
  (:documentation "Move SPARK by one step: it flies, slows down and falls."))

(defmethod move ((s spark))
  (incf (x s) (vx s))
  (incf (y s) (vy s))
  (setf (vx s) (* 0.92 (vx s))
        (vy s) (- (* 0.92 (vy s)) 0.14))
  (decf (life s)))

(defun burst (x y color)
  (incf *bursts*)
  (dotimes (i 72)
    (multiple-value-bind (dx dy) (shape (/ (* 2 pi i) 72))
      (push (make-instance 'spark :x x :y y :color color :life 17 :vx (* 3.6 dx) :vy (* 3.6 dy))
            *sparks*))))

(defun launch ()
  "Send up one rocket."
  (push (list (+ 20 (roll 160)) 0 (+ 48 (roll 38)) (pick *colors*)) *rockets*))

(defun advance (tick)
  (when (zerop (mod tick 7)) (launch))
  (dolist (rocket *rockets*)
    (incf (second rocket) 8)
    (when (>= (second rocket) (third rocket))
      (burst (first rocket) (second rocket) (fourth rocket))))
  (setf *rockets* (remove-if (lambda (r) (>= (second r) (third r))) *rockets*))
  (mapc #'move *sparks*)
  (setf *sparks* (remove-if-not #'plusp *sparks* :key #'life)))

(defun sky (context)
  "Paint the stars, the sparks and the rockets."
  (loop for i below 34
        do (canvas-context-draw context
                                (make-points (list (list (mod (* i 53) 200) (mod (* i 37) 100)))
                                             :color :dark-gray)))
  (dolist (color *colors*)
    (let ((dots (loop for s in *sparks*
                      when (eq (color s) color)
                        collect (list (x s) (y s))
                        and collect (list (- (x s) (* 0.5 (vx s))) (- (y s) (* 0.5 (vy s)))))))
      (when dots
        (canvas-context-draw context (make-points dots :color color)))))
  (dolist (r *rockets*)
    (canvas-context-draw context
                         (make-points (loop for k below 6
                                            collect (list (first r) (- (second r) (* 1.6 k))))
                                      :color (fourth r)))))

(defun panel (title &optional (color :dark-gray))
  (bordered-block :titles (list title) :border-type :rounded :border-style (style :fg color)))

(define-app new-year
    ((tick 0))
  (:subscriptions (state) (list (list 0.08 :tick)))
  (:update (state message)
    (cond ((eq message :tick) (advance (incf tick)))
          ((key-event-p message)
           (key-case message
             (#\Space (launch))
             ((#\q :escape) :quit)))))
  (:view (state frame)
    (render-widget frame
                   (make-canvas :block (panel " Happy New Year " :blue)
                                :x-bounds '(0 200) :y-bounds '(0 100) :paint #'sky)
                   (frame-area frame))))

(defun main ()
  (tuilisp-app:run-app 'new-year))
