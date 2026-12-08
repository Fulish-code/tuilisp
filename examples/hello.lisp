;;;; examples/hello.lisp
;;;;
;;;; Styled text and a box built from plain cells; redraws when the window is resized and
;;;; exits after three seconds (keys arrive with the input layer in phase 5).
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-ansi")' --load examples/hello.lisp --eval '(quit)'

(defpackage #:tuilisp-hello
  (:use #:cl #:tuilisp)
  (:import-from #:tuilisp-ansi #:with-ansi-terminal))

(in-package #:tuilisp-hello)

(defun draw-box (buffer x y width height style)
  (let ((inner (max 0 (- width 2))))
    (buffer-set-string buffer x y
                       (format nil "┌~A┐" (make-string inner :initial-element #\─)) style)
    (loop for row from (1+ y) below (+ y (1- height))
          do (buffer-set-string buffer x row
                                (format nil "│~A│" (make-string inner :initial-element #\Space))
                                style))
    (buffer-set-string buffer x (+ y (1- height))
                       (format nil "└~A┘" (make-string inner :initial-element #\─)) style)))

(defun put-centered (buffer area y text style)
  (let ((x (+ (rect-x area) (max 0 (floor (- (rect-width area) (length text)) 2)))))
    (buffer-set-string buffer x y text style)))

(defun render-hello (frame seconds-left)
  (let* ((buffer (frame-buffer frame))
         (area (frame-area frame))
         (width (min 44 (rect-width area)))
         (height (min 9 (rect-height area)))
         (x (+ (rect-x area) (floor (- (rect-width area) width) 2)))
         (y (+ (rect-y area) (floor (- (rect-height area) height) 2)))
         (box (rect x y width height)))
    (when (and (>= width 20) (>= height 7))
      (draw-box buffer x y width height (style :fg :cyan))
      (put-centered buffer box (+ y 2) "Hello, TUILISP!" (style :fg :yellow :add-modifier :bold))
      (put-centered buffer box (+ y 3) "red green blue" (style :fg (rgb 255 90 90) :add-modifier :italic))
      (put-centered buffer box (+ y 4) (format nil "~D x ~D" (rect-width area) (rect-height area))
                (style :fg :black :bg :green))
      (put-centered buffer box (+ y 6) (format nil "exits in ~D s; resize me" seconds-left)
                (style :fg :dark-gray)))))

(defun main ()
  (with-ansi-terminal (terminal)
    (let ((end (+ (get-internal-real-time) (* 3 internal-time-units-per-second))))
      (loop for left = (ceiling (- end (get-internal-real-time)) internal-time-units-per-second)
            while (plusp left)
            do (draw terminal (lambda (frame) (render-hello frame left)))
               (sleep 0.05)))))

(main)
