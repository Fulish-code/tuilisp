;;;; src/canvas-shapes.lisp
;;;;
;;;; The shapes that can be drawn on a canvas: points, lines (plain and filled down to a value),
;;;; rectangles and circles. Port of ratatui-widgets/src/canvas/{points,line,rectangle,circle}.rs.
;;;; The world map is in canvas-map.lisp.
;;;;
;;;; Coordinates are real numbers of the plane of the canvas (see MAKE-CANVAS), converted to double
;;;; floats, and colors are color designators. A shape is drawn with CANVAS-CONTEXT-DRAW, and a new
;;;; kind of shape only needs a method of DRAW-SHAPE. Shapes are immutable.

(in-package #:tuilisp)

(defun coordinate-vector (coords)
  "The list or vector COORDS of points, each a list (X Y) or a pair (X . Y), as a vector of
double floats that has the X and the Y of each point one after the other."
  (let* ((points (coerce coords 'list))
         (vector (make-array (* 2 (length points)) :element-type 'double-float)))
    (loop for point in points
          for i from 0 by 2
          do (let ((x (car point))
                   (y (if (consp (cdr point)) (cadr point) (cdr point))))
               (setf (aref vector i) (float x 1d0)
                     (aref vector (1+ i)) (float y 1d0))))
    vector))

;;; Points

(defstruct (points (:constructor %make-points (coords color))
                   (:copier nil)
                   (:predicate points-p))
  "A group of points with a color. COORDS is a vector of double floats: X and Y of each point,
one after the other. Ratatui's Points."
  (coords (make-array 0 :element-type 'double-float)
   :type (simple-array double-float (*)) :read-only t)
  (color :reset :read-only t))

(defun make-points (coords &key (color :reset))
  "A shape that draws a dot at each of COORDS, a list or vector of points, each a list (X Y) or a
pair (X . Y), with COLOR, a color designator. Ratatui's Points::new."
  (%make-points (coordinate-vector coords) (ensure-color color)))

(defmethod print-object ((points points) stream)
  (with-debug-output (points stream)
    (format stream "~D points" (floor (length (points-coords points)) 2))))

(defmethod draw-shape ((points points) painter)
  (let ((coords (points-coords points))
        (color (points-color points)))
    (loop for i from 0 below (length coords) by 2
          do (multiple-value-bind (x y) (painter-get-point painter (aref coords i)
                                                           (aref coords (1+ i)))
               (when x
                 (painter-paint painter x y color))))))

;;; Clipping and drawing lines

(defun clip-line (x-bounds y-bounds x1 y1 x2 y2)
  "Cut the line from (X1, Y1) to (X2, Y2) to the window of X-BOUNDS and Y-BOUNDS, lists of the
smallest and the largest value, with the Cohen-Sutherland algorithm. Returns the coordinates of
the new ends as four values, or NIL if no part of the line is inside."
  (destructuring-bind (xmin xmax) x-bounds
    (destructuring-bind (ymin ymax) y-bounds
      (declare (double-float xmin xmax ymin ymax x1 y1 x2 y2))
      (flet ((region (x y)
               (logior (cond ((< x xmin) 1) ((> x xmax) 2) (t 0))
                       (cond ((< y ymin) 4) ((> y ymax) 8) (t 0)))))
        (let ((code1 (region x1 y1))
              (code2 (region x2 y2)))
          (loop
            (when (and (zerop code1) (zerop code2))
              (return (values x1 y1 x2 y2)))
            (unless (zerop (logand code1 code2))
              (return nil))
            (let* ((out (if (zerop code1) code2 code1))
                   (x 0d0)
                   (y 0d0))
              (declare (double-float x y))
              (cond ((logtest out 8)
                     (setf x (+ x1 (/ (* (- x2 x1) (- ymax y1)) (- y2 y1)))
                           y ymax))
                    ((logtest out 4)
                     (setf x (+ x1 (/ (* (- x2 x1) (- ymin y1)) (- y2 y1)))
                           y ymin))
                    ((logtest out 2)
                     (setf y (+ y1 (/ (* (- y2 y1) (- xmax x1)) (- x2 x1)))
                           x xmax))
                    (t
                     (setf y (+ y1 (/ (* (- y2 y1) (- xmin x1)) (- x2 x1)))
                           x xmin)))
              (if (= out code1)
                  (setf x1 x y1 y code1 (region x y))
                  (setf x2 x y2 y code2 (region x y))))))))))

(defun for-each-line-point-low (function x1 y1 x2 y2)
  (let* ((dx (- x2 x1))
         (dy (abs (- y2 y1)))
         (d (- (* 2 dy) dx))
         (y y1))
    (loop for x from x1 to x2
          do (funcall function x y)
             (when (> d 0)
               (setf y (if (> y1 y2) (max 0 (1- y)) (1+ y)))
               (decf d (* 2 dx)))
             (incf d (* 2 dy)))))

(defun for-each-line-point-high (function x1 y1 x2 y2)
  (let* ((dx (abs (- x2 x1)))
         (dy (- y2 y1))
         (d (- (* 2 dx) dy))
         (x x1))
    (loop for y from y1 to y2
          do (funcall function x y)
             (when (> d 0)
               (setf x (if (> x1 x2) (max 0 (1- x)) (1+ x)))
               (decf d (* 2 dy)))
             (incf d (* 2 dx)))))

(defun for-each-line-point (function x1 y1 x2 y2)
  "Call FUNCTION with the column and the row of each dot on the Bresenham line from the dot
(X1, Y1) to the dot (X2, Y2), whose coordinates are non-negative integers."
  (let ((dx (abs (- x2 x1)))
        (dy (abs (- y2 y1))))
    (cond ((zerop dx)
           (loop for y from (min y1 y2) to (max y1 y2) do (funcall function x1 y)))
          ((zerop dy)
           (loop for x from (min x1 x2) to (max x1 x2) do (funcall function x y1)))
          ((< dy dx)
           (if (> x1 x2)
               (for-each-line-point-low function x2 y2 x1 y1)
               (for-each-line-point-low function x1 y1 x2 y2)))
          ((> y1 y2)
           (for-each-line-point-high function x2 y2 x1 y1))
          (t
           (for-each-line-point-high function x1 y1 x2 y2)))))

(defun clipped-line-dots (painter x1 y1 x2 y2)
  "The dots of the grid that the ends of the line from (X1, Y1) to (X2, Y2) fall on once the line
is cut to the bounds of the canvas, as four values, or NIL if the line is not visible."
  (multiple-value-bind (x-bounds y-bounds) (painter-bounds painter)
    (multiple-value-bind (world-x1 world-y1 world-x2 world-y2)
        (clip-line x-bounds y-bounds x1 y1 x2 y2)
      (when world-x1
        (multiple-value-bind (dot-x1 dot-y1) (painter-get-point painter world-x1 world-y1)
          (when dot-x1
            (multiple-value-bind (dot-x2 dot-y2) (painter-get-point painter world-x2 world-y2)
              (when dot-x2
                (values dot-x1 dot-y1 dot-x2 dot-y2 world-x1)))))))))

;;; Lines

(defstruct (canvas-line (:constructor %make-canvas-line (x1 y1 x2 y2 color))
                        (:copier nil)
                        (:predicate canvas-line-p))
  "A line from (X1, Y1) to (X2, Y2) with a color. Ratatui's canvas Line."
  (x1 0d0 :type double-float :read-only t)
  (y1 0d0 :type double-float :read-only t)
  (x2 0d0 :type double-float :read-only t)
  (y2 0d0 :type double-float :read-only t)
  (color :reset :read-only t))

(defun make-canvas-line (x1 y1 x2 y2 &key (color :reset))
  "A shape that draws the line from the point (X1, Y1) to the point (X2, Y2) with COLOR, a color
designator. The part of the line outside of the canvas is not drawn. Ratatui's Line::new."
  (%make-canvas-line (float x1 1d0) (float y1 1d0) (float x2 1d0) (float y2 1d0)
                     (ensure-color color)))

(defmethod print-object ((line canvas-line) stream)
  (with-debug-output (line stream)
    (format stream "~F,~F to ~F,~F" (canvas-line-x1 line) (canvas-line-y1 line)
            (canvas-line-x2 line) (canvas-line-y2 line))))

(defmethod draw-shape ((line canvas-line) painter)
  (multiple-value-bind (x1 y1 x2 y2)
      (clipped-line-dots painter (canvas-line-x1 line) (canvas-line-y1 line)
                         (canvas-line-x2 line) (canvas-line-y2 line))
    (when x1
      (let ((color (canvas-line-color line)))
        (for-each-line-point (lambda (x y) (painter-paint painter x y color)) x1 y1 x2 y2)))))

;;; Filled lines

(defstruct (filled-line (:constructor %make-filled-line (x1 y1 x2 y2 fill-to-y color))
                        (:copier nil)
                        (:predicate filled-line-p))
  "A line from (X1, Y1) to (X2, Y2) that also fills the area between it and the height FILL-TO-Y
with its color. Ratatui's FilledLine."
  (x1 0d0 :type double-float :read-only t)
  (y1 0d0 :type double-float :read-only t)
  (x2 0d0 :type double-float :read-only t)
  (y2 0d0 :type double-float :read-only t)
  (fill-to-y 0d0 :type double-float :read-only t)
  (color :reset :read-only t))

(defun make-filled-line (x1 y1 x2 y2 fill-to-y &key (color :reset))
  "A shape that draws the line from (X1, Y1) to (X2, Y2) and fills the area between it and the
height FILL-TO-Y, which is useful for area charts. The color is a color designator. Ratatui's
FilledLine::new."
  (%make-filled-line (float x1 1d0) (float y1 1d0) (float x2 1d0) (float y2 1d0)
                     (float fill-to-y 1d0) (ensure-color color)))

(defmethod print-object ((line filled-line) stream)
  (with-debug-output (line stream)
    (format stream "~F,~F to ~F,~F down to ~F" (filled-line-x1 line) (filled-line-y1 line)
            (filled-line-x2 line) (filled-line-y2 line) (filled-line-fill-to-y line))))

(defmethod draw-shape ((line filled-line) painter)
  (multiple-value-bind (x1 y1 x2 y2 world-x1)
      (clipped-line-dots painter (filled-line-x1 line) (filled-line-y1 line)
                         (filled-line-x2 line) (filled-line-y2 line))
    (when x1
      (multiple-value-bind (x-bounds y-bounds) (painter-bounds painter)
        (declare (ignore x-bounds))
        (let ((fill-y (nth-value 1 (painter-get-point
                                    painter world-x1
                                    (max (first y-bounds)
                                         (min (second y-bounds) (filled-line-fill-to-y line))))))
              (color (filled-line-color line)))
          (when fill-y
            (for-each-line-point (lambda (x y)
                                   (loop for row from (min y fill-y) to (max y fill-y)
                                         do (painter-paint painter x row color)))
                                 x1 y1 x2 y2)))))))

;;; Rectangles

(defstruct (rectangle (:constructor %make-rectangle (x y width height color))
                      (:copier nil)
                      (:predicate rectangle-p))
  "A rectangle with its lower left corner at (X, Y), a width, a height and a color. The sizes
are in the coordinates of the canvas, not in terminal cells. Ratatui's Rectangle."
  (x 0d0 :type double-float :read-only t)
  (y 0d0 :type double-float :read-only t)
  (width 0d0 :type double-float :read-only t)
  (height 0d0 :type double-float :read-only t)
  (color :reset :read-only t))

(defun make-rectangle (x y width height &key (color :reset))
  "A shape that draws the outline of a rectangle whose lower left corner is the point (X, Y),
with the sizes WIDTH and HEIGHT in the coordinates of the canvas and COLOR, a color designator.
Ratatui's Rectangle::new."
  (%make-rectangle (float x 1d0) (float y 1d0) (float width 1d0) (float height 1d0)
                   (ensure-color color)))

(defmethod print-object ((rectangle rectangle) stream)
  (with-debug-output (rectangle stream)
    (format stream "~Fx~F at ~F,~F" (rectangle-width rectangle) (rectangle-height rectangle)
            (rectangle-x rectangle) (rectangle-y rectangle))))

(defmethod draw-shape ((rectangle rectangle) painter)
  (let* ((x (rectangle-x rectangle))
         (y (rectangle-y rectangle))
         (right (+ x (rectangle-width rectangle)))
         (top (+ y (rectangle-height rectangle)))
         (color (rectangle-color rectangle)))
    (dolist (line (list (%make-canvas-line x y x top color)
                        (%make-canvas-line x top right top color)
                        (%make-canvas-line right y right top color)
                        (%make-canvas-line x y right y color)))
      (draw-shape line painter))))

;;; Circles

(defstruct (circle (:constructor %make-circle (x y radius color))
                   (:copier nil)
                   (:predicate circle-p))
  "A circle with its center at (X, Y), a radius and a color. Ratatui's Circle."
  (x 0d0 :type double-float :read-only t)
  (y 0d0 :type double-float :read-only t)
  (radius 0d0 :type double-float :read-only t)
  (color :reset :read-only t))

(defun make-circle (x y radius &key (color :reset))
  "A shape that draws the outline of a circle with its center at the point (X, Y), a RADIUS in
the coordinates of the canvas and COLOR, a color designator. Ratatui's Circle::new."
  (%make-circle (float x 1d0) (float y 1d0) (float radius 1d0) (ensure-color color)))

(defmethod print-object ((circle circle) stream)
  (with-debug-output (circle stream)
    (format stream "radius ~F at ~F,~F" (circle-radius circle) (circle-x circle)
            (circle-y circle))))

(defun fused-multiply-add (a b c)
  "A*B+C rounded once, as Rust's f64::mul_add, with exact arithmetic on the rationals."
  (float (+ (* (rational a) (rational b)) (rational c)) 1d0))

(defmethod draw-shape ((circle circle) painter)
  (let ((radius (circle-radius circle))
        (color (circle-color circle)))
    (dotimes (angle 360)
      (let* ((radians (* (float angle 1d0) (/ 3.141592653589793d0 180d0)))
             (circle-x (fused-multiply-add radius (cos radians) (circle-x circle)))
             (circle-y (fused-multiply-add radius (sin radians) (circle-y circle))))
        (multiple-value-bind (x y) (painter-get-point painter circle-x circle-y)
          (when x
            (painter-paint painter x y color)))))))
