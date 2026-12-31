;;;; examples/new-year.lisp
;;;;
;;;; Fireworks for 2027, drawn on a canvas: rockets climb, burst into sparks, and the sparks slow
;;;; down and fall. Every spark is an object, and SHAPE says which way each one of a burst flies.
;;;;
;;;; The prompt on the left is inside the program. Redefine SHAPE, add a method to MOVE or write a
;;;; macro, and the fireworks follow at once; a mistake in one of them is shown in a box, and the
;;;; show goes on. For example:
;;;;
;;;;   (defun shape (a) (values (cos a) (* 0.5 (sin a))))
;;;;   (defmethod move :after ((s spark)) (setf (color s) (pick *colors*)))
;;;;   (defmacro times (n &body body) `(loop repeat ,n do ,@body))
;;;;   (times 9 (launch))
;;;;   (setf *sign* (format nil "~@R" 2027))
;;;;
;;;; Type :quit at the prompt to leave.
;;;;
;;;;   (ql:quickload "tuilisp-repl")
;;;;   (load "examples/new-year.lisp")
;;;;   (new-year:main)

(defpackage #:new-year
  (:use #:cl #:tuilisp)
  (:export #:main))

(in-package #:new-year)

(defparameter *colors* '(:light-red :light-yellow :light-green :light-cyan :light-magenta))
(defvar *sparks* '())
(defvar *rockets* '() "Each one is (X Y HEIGHT COLOR).")
(defvar *bursts* 0)
(defvar *history* '() "How many sparks there were at each of the last steps.")
(defvar *sign* "" "A line shown under the year, when it is not empty.")
(defvar *mistake* nil "What went wrong in the last step or burst, or NIL.")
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

(defun one-line (string)
  "STRING with every run of blanks and line breaks made into one space."
  (with-output-to-string (out)
    (loop with blank = nil
          for char across string
          do (if (member char '(#\Space #\Newline #\Tab))
                 (setf blank t)
                 (progn (when blank (write-char #\Space out))
                        (setf blank nil)
                        (write-char char out))))))

(defmacro keeping-the-show (&body body)
  "Run BODY; an error in it is kept in *MISTAKE* instead of ending the program."
  `(handler-case (progn ,@body)
     (error (condition)
       (setf *mistake* (one-line (princ-to-string condition))))))

(defun burst (x y color)
  (keeping-the-show
    (let ((new (loop for i below 72
                     collect (multiple-value-bind (dx dy) (shape (/ (* 2 pi i) 72))
                               (make-instance 'spark :x x :y y :color color :life 17
                                                     :vx (* 3.6 dx) :vy (* 3.6 dy))))))
      (incf *bursts*)
      (setf *mistake* nil
            *sparks* (append new *sparks*)))))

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
  (keeping-the-show
    (mapc #'move *sparks*)
    (setf *sparks* (remove-if-not #'plusp *sparks* :key #'life)))
  (setf *history* (last (append *history* (list (length *sparks*))) 60)))

(defparameter *font*
  '((#\H "#   #" "#   #" "#####" "#   #" "#   #") (#\A " ### " "#   #" "#####" "#   #" "#   #")
    (#\P "#### " "#   #" "#### " "#    " "#    ") (#\Y "#   #" " # # " "  #  " "  #  " "  #  ")
    (#\N "#   #" "##  #" "# # #" "#  ##" "#   #") (#\E "#####" "#    " "#### " "#    " "#####")
    (#\W "#   #" "#   #" "# # #" "## ##" "#   #") (#\R "#### " "#   #" "#### " "#  # " "#   #")
    (#\0 " ### " "#   #" "#   #" "#   #" " ### ") (#\2 " ### " "#   #" "  ## " " #   " "#####")
    (#\7 "#####" "    #" "   # " "  #  " "  #  ") (#\Space "   " "   " "   " "   " "   "))
  "The rows of each large letter.")

(define-widget big-text
    ((text "" :doc "The text, of the letters in *FONT*.")
     (scale 1 :doc "Columns for each dot.")
     (colors (list :white) :doc "Colors, one for each letter in turn.")
     (shift 0 :doc "Which color is first."))
  (:documentation "Large letters that leave what is around them alone.")
  (:render (area buffer)
    (let* ((width (- (loop for char across text
                           sum (* scale (1+ (length (second (assoc char *font*))))))
                     scale))
           (x (+ (rect-x area) (max 0 (floor (- (rect-width area) width) 2)))))
      (loop for char across text
            for index from 0
            for rows = (rest (assoc char *font*))
            for color = (nth (mod (+ index shift) (length colors)) colors)
            do (loop for row in rows
                     for y from (rect-y area) below (rect-bottom area)
                     do (loop for dot across row
                              for column from 0
                              when (char= dot #\#)
                                do (dotimes (i scale)
                                     (buffer-set-stringn buffer (+ x (* column scale) i) y
                                                         (string (code-char #x2588)) 1
                                                         (style :fg color)))))
               (incf x (* scale (1+ (length (first rows)))))))))

(defun greeting (frame area tick)
  "Write the greeting in large letters over AREA."
  (flet ((down (offset height)
           (rect (rect-x area) (+ (rect-y area) offset) (rect-width area) height)))
    (let ((shift (floor tick 4)))
      (render-widget frame (make-big-text :text "HAPPY" :colors *colors* :shift shift) (down 1 5))
      (render-widget frame (make-big-text :text "NEW YEAR" :colors *colors* :shift shift)
                     (down 7 5))
      (render-widget frame (make-big-text :text "2027" :scale 2) (down 14 5)))
    (when (plusp (length *sign*))
      (let ((width (min (rect-width area) (+ 2 (string-width *sign*)))))
        (render-widget frame
                       (make-paragraph *sign* :style (style :fg :black :bg :light-yellow)
                                              :alignment :center)
                       (rect-intersection
                        area (rect (+ (rect-x area) (floor (- (rect-width area) width) 2))
                                   (+ (rect-y area) 20) width 1)))))))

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
    ((tick 0)
     (repl (tuilisp-repl:make-repl :package "NEW-YEAR" :greeting nil)))
  (:minimum-size 110 30)
  (:subscriptions (state) (list (list 0.08 :tick)))
  (:update (state message)
    (cond ((eq message :tick) (advance (incf tick)))
          ((eq (tuilisp-repl:repl-handle-event repl message) :quit) :quit)))
  (:view (state frame)
    (with-layout (:horizontal 53 (:fill 1) :in (frame-area frame)) (left right)
      (let ((prompt (panel " REPL, inside the program " :light-cyan)))
        (render-widget frame prompt left)
        (render-widget frame (tuilisp-repl:make-repl-view :repl repl) (block-inner prompt left))
        (when (tuilisp-repl:repl-cursor repl)
          (set-cursor-position frame (tuilisp-repl:repl-cursor repl))))
      (with-layout (:vertical (:fill 1) 5 :in right) (top bottom)
        (render-widget frame
                       (make-canvas :block (panel " The party, never restarted " :blue)
                                    :x-bounds '(0 200) :y-bounds '(0 100) :paint #'sky)
                       top)
        (greeting frame (rect-inner top (margin 1)) tick)
        (when *mistake*
          (let ((area (rect (+ (rect-x top) 4) (- (rect-bottom top) 6) (- (rect-width top) 8) 5)))
            (render-widget frame (make-clear) area)
            (render-widget frame
                           (make-paragraph *mistake* :wrap :trim :style (style :fg :light-red)
                                                     :block (panel " An error, and the program lives "
                                                                   :light-red))
                           area)))
        (render-widget
         frame
         (make-sparkline :block (panel (format nil " Sparks in the sky. Bursts so far: ~D " *bursts*))
                         :data *history* :style (style :fg :light-yellow))
         bottom)))))

(defun main ()
  (tuilisp-app:run-app 'new-year))
