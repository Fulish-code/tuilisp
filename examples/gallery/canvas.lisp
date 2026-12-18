;;;; examples/gallery/canvas.lisp
;;;;
;;;; Port of Ratatui's examples/apps/canvas: four canvases, a world map with a label that moves, a
;;;; sheet to draw on with the mouse, a bouncing ball and a row of rectangles. h j k l or the
;;;; arrows move the label, Enter cycles the marker the shapes are drawn with, q or Escape quits,
;;;; and dragging the mouse draws.
;;;;
;;;; What differs: the ball moves on a :TICK that a subscription sends every 16 ms, and the paint
;;;; functions are plain closures over the state variables of DEFINE-APP. The mouse needs
;;;; :MOUSE T in RUN-APP, which MAIN passes. The marker that Ratatui never reaches in its cycle
;;;; (the custom cross) is a (:CUSTOM #\x) here, and the cycle is one list.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-app")' --load examples/gallery/canvas.lisp \
;;;;        --eval '(tuilisp-gallery-canvas:main)' --eval '(quit)'

(defpackage #:tuilisp-gallery-canvas
  (:use #:cl #:tuilisp)
  (:export #:main #:canvases))

(in-package #:tuilisp-gallery-canvas)

(defparameter *markers*
  '(:dot :braille :block :half-block :quadrant :sextant :octant (:custom #\x) :bar))

(defparameter *playground* '(10 10 210 110)
  "Left, bottom, right and top of the box the ball bounces in.")

(defun next-marker (marker)
  (or (second (member marker *markers* :test #'equal)) (first *markers*)))

(define-app canvases
    ((x 0)
     (y 0)
     (ball-x 20)
     (ball-y 40)
     (vx 1)
     (vy 1)
     (marker :dot)
     (points '())          ; mouse positions (column . row), newest first
     (drawing nil))
  (:minimum-size 40 16)
  (:subscriptions (state) (list (list 0.016 :tick)))
  (:update (state message)
    (cond
      ((eq message :tick)
       (destructuring-bind (left bottom right top) *playground*
         (when (or (< (- ball-x 10) left) (> (+ ball-x 10) right)) (setf vx (- vx)))
         (when (or (< (- ball-y 10) bottom) (> (+ ball-y 10) top)) (setf vy (- vy)))
         (incf ball-x vx)
         (incf ball-y vy)))
      ((mouse-event-p message)
       (case (mouse-event-kind message)
         (:down (setf drawing t))
         (:up (setf drawing nil))
         (:drag (push (cons (mouse-event-column message) (mouse-event-row message)) points))))
      (t (key-case message
           ((#\q :escape) :quit)
           ((#\j :down) (incf y))
           ((#\k :up) (decf y))
           ((#\l :right) (incf x))
           ((#\h :left) (decf x))
           (:enter (setf marker (next-marker marker)))))))
  (:view (state frame)
    (with-layout (:vertical 2 (:fill 1) (:fill 1) :in frame) (header up down)
      (render-widget frame (centered (text (list (bold "Canvas Example")
                                                 "<q> Quit | <enter> Change Marker | <hjkl> Move")))
                     header)
      (with-layout (:horizontal (:fill 1) (:fill 1) :in up) (draw pong)
        (with-layout (:horizontal (:fill 1) (:fill 1) :in down) (world boxes)
          (render-widget
           frame
           (make-canvas :block (bordered-block :titles '("World")) :marker marker
                        :x-bounds '(-180 180) :y-bounds '(-90 90)
                        :paint (lambda (context)
                                 (canvas-context-draw context (make-world-map :resolution :high
                                                                              :color :green))
                                 (canvas-context-print context x (- y) (yellow "You are here"))))
           world)
          (render-widget
           frame
           (make-canvas :block (bordered-block :titles '("Draw here")) :marker marker
                        :x-bounds (list 0 (rect-width draw)) :y-bounds (list 0 (rect-height draw))
                        :paint (lambda (context)
                                 (canvas-context-draw
                                  context
                                  (make-points (loop for (column . row) in points
                                                     collect (list (- column (rect-left draw))
                                                                   (- (rect-bottom draw) row)))
                                               :color :white))))
           draw)
          (render-widget
           frame
           (make-canvas :block (bordered-block :titles '("Pong")) :marker marker
                        :x-bounds '(10 210) :y-bounds '(10 110)
                        :paint (lambda (context)
                                 (canvas-context-draw context (make-circle ball-x ball-y 10
                                                                           :color :yellow))))
           pong)
          (render-widget
           frame
           (make-canvas :block (bordered-block :titles '("Rects")) :marker marker
                        :x-bounds (list 0 (rect-width boxes))
                        :y-bounds (list 0 (- (* 2 (rect-height boxes)) 4))
                        :paint (lambda (context)
                                 (loop for i from 0 to 11
                                       for rx = (+ 2 (/ (+ (* i i) (* 3 i)) 2))
                                       do (canvas-context-draw
                                           context (make-rectangle rx 2 i i :color :red))
                                          (canvas-context-draw
                                           context (make-rectangle rx 21 i i :color :blue)))
                                 (loop for i below 100
                                       do (unless (zerop (mod i 10))
                                            (canvas-context-print context (1+ i) 0
                                                                  (format nil "~D" (mod i 10))))
                                          (when (and (evenp i) (plusp (mod i 10)))
                                            (canvas-context-print context 0 i
                                                                  (format nil "~D" (mod i 10)))))))
           boxes))))))

(defun main ()
  "Run the canvas example on the terminal, with the mouse."
  (tuilisp-app:run-app 'canvases :mouse t))
