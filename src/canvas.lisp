;;;; src/canvas.lisp
;;;;
;;;; The canvas widget: a space on which shapes are drawn with points in a coordinate system of
;;;; your choice. Port of ratatui-widgets/src/canvas.rs.
;;;;
;;;; A canvas calls a function with a CANVAS-CONTEXT when it is rendered. The function draws shapes
;;;; with CANVAS-CONTEXT-DRAW (see canvas-shapes.lisp), starts a new layer with
;;;; CANVAS-CONTEXT-LAYER, switches to another marker with CANVAS-CONTEXT-SET-MARKER and prints
;;;; text with CANVAS-CONTEXT-PRINT. A shape draws itself with a PAINTER, which turns coordinates
;;;; of the canvas into dots of the grid. The origin of the canvas coordinates is the lower left
;;;; corner, unlike the cell positions of the rest of the library.
;;;;
;;;; The bounds and the coordinates of the shapes are real numbers, converted to double floats.

(in-package #:tuilisp)

;;; Shapes

(defgeneric draw-shape (shape painter)
  (:documentation "Draw SHAPE with PAINTER. This is the only method needed to make a new shape
that can be drawn on a canvas. Ratatui's Shape::draw. A function is a shape too: it is called
with the painter."))

(defmethod draw-shape ((shape function) painter)
  (funcall shape painter))

;;; Contexts

(defstruct (canvas-context (:constructor %make-canvas-context
                               (width height x-bounds y-bounds grid))
                           (:copier nil)
                           (:predicate canvas-context-p))
  "What a canvas gives to the function that paints it: the grid being painted, the layers saved
so far and the labels to print. WIDTH and HEIGHT are in terminal cells, X-BOUNDS and Y-BOUNDS
are lists of the left and right (bottom and top) coordinates. Ratatui's Context."
  (width 0 :type u16 :read-only t)
  (height 0 :type u16 :read-only t)
  (x-bounds '(0d0 0d0) :type list :read-only t)
  (y-bounds '(0d0 0d0) :type list :read-only t)
  (grid nil :type grid)
  (dirty nil)
  (layers '() :type list)
  (labels '() :type list))

(defun make-canvas-context (width height x-bounds y-bounds &optional (marker :braille))
  "A context for a canvas of WIDTH by HEIGHT terminal cells that shows the part of the plane
between the coordinates X-BOUNDS and Y-BOUNDS (lists of the left and right, bottom and top
values), drawing dots as MARKER says. Applications do not need to make one: CANVAS makes it and
passes it to its paint function. Ratatui's Context::new."
  (check-type width u16)
  (check-type height u16)
  (flet ((bounds (bounds)
           (destructuring-bind (low high) (coerce bounds 'list)
             (list (float low 1d0) (float high 1d0)))))
    (%make-canvas-context width height (bounds x-bounds) (bounds y-bounds)
                          (marker-grid marker width height))))

(defmethod print-object ((context canvas-context) stream)
  (with-debug-output (context stream)
    (format stream "~Dx~D, ~D layers" (canvas-context-width context) (canvas-context-height context)
            (length (canvas-context-layers context)))))

(defun canvas-context-finish (context)
  "Save the last layer of CONTEXT if something was drawn on it."
  (when (canvas-context-dirty context)
    (canvas-context-layer context)))

(defun canvas-context-set-marker (context marker)
  "Change the marker CONTEXT draws with. This saves the last layer if something was drawn on it
and starts a new one. Ratatui's Context::marker."
  (canvas-context-finish context)
  (setf (canvas-context-grid context)
        (marker-grid marker (canvas-context-width context) (canvas-context-height context)))
  context)

(defun canvas-context-draw (context shape)
  "Draw SHAPE (see DRAW-SHAPE) in the current layer of CONTEXT."
  (setf (canvas-context-dirty context) t)
  (draw-shape shape (make-painter context))
  context)

(defun canvas-context-layer (context)
  "Save what was drawn as a layer and start a new one. The layers are drawn in order, so what is
drawn on a later one is on top of the earlier ones; where a later layer draws nothing the earlier
ones show through. Ratatui's Context::layer."
  (let ((grid (canvas-context-grid context)))
    (push (grid-save grid) (canvas-context-layers context))
    (grid-reset grid)
    (setf (canvas-context-dirty context) nil))
  context)

(defun canvas-context-print (context x y line)
  "Print LINE, a line designator, with its first cell at the coordinates X and Y. Text is
always printed on top of the canvas and is not affected by the layers. Ratatui's Context::print."
  (push (list (float x 1d0) (float y 1d0) (ensure-line line)) (canvas-context-labels context))
  context)

;;; Painters

(defstruct (painter (:constructor %make-painter (context resolution-x resolution-y))
                    (:copier nil)
                    (:predicate painter-p))
  "What a shape draws with: it turns the coordinates of the canvas into dots of the grid of a
context and paints them. Ratatui's Painter."
  (context nil :type canvas-context :read-only t)
  (resolution-x 0d0 :type double-float :read-only t)
  (resolution-y 0d0 :type double-float :read-only t))

(defun make-painter (context)
  "A painter for the current grid of CONTEXT."
  (multiple-value-bind (x y) (grid-resolution (canvas-context-grid context))
    (%make-painter context x y)))

(defmethod print-object ((painter painter) stream)
  (with-debug-output (painter stream)
    (format stream "~Fx~F" (painter-resolution-x painter) (painter-resolution-y painter))))

(defun painter-get-point (painter x y)
  "The dot of the grid that the point (X, Y) of the canvas falls on, as two values: its column
and its row counted from the top left corner of the grid. The point is rounded to the nearest
dot (half way rounds up). NIL if the point is outside of the bounds of the canvas. Ratatui's
Painter::get_point.

The origin of (X, Y) is the lower left corner, unlike that of the dots. The bounds of the canvas
and the resolution of the grid make the conversion."
  (let* ((context (painter-context painter))
         (x (float x 1d0))
         (y (float y 1d0))
         (left (first (canvas-context-x-bounds context)))
         (right (second (canvas-context-x-bounds context)))
         (bottom (first (canvas-context-y-bounds context)))
         (top (second (canvas-context-y-bounds context))))
    (declare (double-float x y left right bottom top))
    (unless (or (< x left) (> x right) (< y bottom) (> y top))
      (let ((width (- right left))
            (height (- top bottom)))
        (when (and (> width 0d0) (> height 0d0))
          (values (rust-round (/ (* (- x left) (- (painter-resolution-x painter) 1d0)) width))
                  (rust-round (/ (* (- top y) (- (painter-resolution-y painter) 1d0)) height))))))))

(defun painter-paint (painter x y color)
  "Paint the dot of the grid at column X and row Y (see PAINTER-GET-POINT) with COLOR."
  (grid-paint (canvas-context-grid (painter-context painter)) x y color))

(defun painter-bounds (painter)
  "The bounds of the canvas as two values: the list of the left and right coordinates and the
list of the bottom and top coordinates."
  (let ((context (painter-context painter)))
    (values (canvas-context-x-bounds context) (canvas-context-y-bounds context))))

;;; The widget

(defstruct (canvas (:constructor %make-canvas (block x-bounds y-bounds paint background-color marker))
                   (:copier nil)
                   (:predicate canvas-p))
  "A canvas: a function that paints on it, the coordinates it shows (lists of the left and
right, bottom and top values, as double floats), the background color and the marker the shapes
are drawn with. Ratatui's Canvas."
  (block nil :read-only t)
  (x-bounds '(0d0 0d0) :type list :read-only t)
  (y-bounds '(0d0 0d0) :type list :read-only t)
  (paint nil :type (or null function) :read-only t)
  (background-color :reset :read-only t)
  (marker :braille :type marker :read-only t))

(defun canvas-bounds (bounds)
  "BOUNDS, a list or vector of two real numbers, as a list of two double floats."
  (destructuring-bind (low high) (coerce bounds 'list)
    (list (float low 1d0) (float high 1d0))))

(defun make-canvas (&key block (x-bounds '(0 0)) (y-bounds '(0 0)) paint
                      (background-color :reset) (marker :braille))
  "A canvas that shows the part of the plane between X-BOUNDS (the left and right coordinates)
and Y-BOUNDS (the bottom and top ones), lists or vectors of two numbers. PAINT is a function
that is called with a CANVAS-CONTEXT every time the canvas is rendered, and draws on it (see
CANVAS-CONTEXT-DRAW). BLOCK is a block that goes around the canvas and BACKGROUND-COLOR a color
designator for its whole area. The shapes are drawn with MARKER: by default braille patterns,
which give 2x4 dots in each cell, but your terminal or font may not support them, and then :DOT,
:BLOCK or :BAR are safer; :HALF-BLOCK has two dots in each cell with a color of their own, and
:QUADRANT, :SEXTANT and :OCTANT use the newer pixel characters. Ratatui's Canvas::default with its
builder methods."
  (check-type block (or null block-widget))
  (check-type paint (or null function))
  (check-type marker marker)
  (%make-canvas block (canvas-bounds x-bounds) (canvas-bounds y-bounds) paint
                (ensure-color background-color) marker))

(defun canvas-with (canvas &key (block (canvas-block canvas)) (x-bounds (canvas-x-bounds canvas))
                             (y-bounds (canvas-y-bounds canvas)) (paint (canvas-paint canvas))
                             (background-color (canvas-background-color canvas))
                             (marker (canvas-marker canvas)))
  "CANVAS with some of its parts replaced. The keywords are those of MAKE-CANVAS, and a part that
is not given stays as it is."
  (make-canvas :block block :x-bounds x-bounds :y-bounds y-bounds :paint paint
               :background-color background-color :marker marker))

(defmethod print-object ((canvas canvas) stream)
  (with-debug-output (canvas stream)
    (format stream "~S ~S ~S" (canvas-marker canvas) (canvas-x-bounds canvas)
            (canvas-y-bounds canvas))))

(defun render-canvas-layers (layers canvas-area buffer)
  "Draw the saved LAYERS, the first one at the bottom, in CANVAS-AREA."
  (let* ((width (rect-width canvas-area))
         (left (rect-left canvas-area))
         (top (rect-top canvas-area))
         (visible (rect-intersection canvas-area (buffer-area buffer))))
    (dolist (layer layers)
      (let ((symbols (canvas-layer-symbols layer))
            (fgs (canvas-layer-fgs layer))
            (bgs (canvas-layer-bgs layer)))
        (dotimes (index (length symbols))
          (let ((x (+ left (mod index width)))
                (y (+ top (floor index width)))
                (symbol (svref symbols index))
                (fg (svref fgs index))
                (bg (svref bgs index)))
            (when (and (or symbol fg bg)
                       (>= x (rect-left visible)) (< x (rect-right visible))
                       (>= y (rect-top visible)) (< y (rect-bottom visible)))
              (let ((cell (buffer-ref buffer x y)))
                (when symbol (cell-set-symbol cell symbol))
                (when fg (cell-set-fg cell fg))
                (when bg (cell-set-bg cell bg))))))))))

(defun render-canvas-labels (labels canvas-area x-bounds y-bounds buffer)
  "Print the LABELS (lists of X, Y and a line) that fall inside the bounds on top of the canvas."
  (destructuring-bind (left right) x-bounds
    (destructuring-bind (bottom top) y-bounds
      (let ((width (abs (- right left)))
            (height (abs (- top bottom)))
            (resolution-x (float (1- (rect-width canvas-area)) 1d0))
            (resolution-y (float (1- (rect-height canvas-area)) 1d0)))
        (flet ((to-u16 (value)
                 ;; Rust's `as u16` saturates, and turns NaN into 0
                 (if (and (> value 0d0) (< value 65535d0)) (truncate value) 0)))
          (loop for (label-x label-y line) in labels
                when (and (>= label-x left) (<= label-x right) (<= label-y top) (>= label-y bottom))
                  do (let ((x (+ (to-u16 (if (zerop width)
                                             0d0
                                             (/ (* (- label-x left) resolution-x) width)))
                                 (rect-left canvas-area)))
                           (y (+ (to-u16 (if (zerop height)
                                             0d0
                                             (/ (* (- top label-y) resolution-y) height)))
                                 (rect-top canvas-area))))
                       (when (and (< x (rect-right (buffer-area buffer)))
                                  (< y (rect-bottom (buffer-area buffer))))
                         (buffer-set-line buffer x y line (- (rect-right canvas-area) x))))))))))

(defmethod render ((canvas canvas) area buffer)
  (render (canvas-block canvas) area buffer)
  (let ((canvas-area (block-inner (canvas-block canvas) area)))
    (unless (rect-empty-p canvas-area)
      (buffer-set-style buffer canvas-area (style :bg (canvas-background-color canvas)))
      (when (canvas-paint canvas)
        (let ((context (make-canvas-context (rect-width canvas-area) (rect-height canvas-area)
                                            (canvas-x-bounds canvas) (canvas-y-bounds canvas)
                                            (canvas-marker canvas))))
          (funcall (canvas-paint canvas) context)
          (canvas-context-finish context)
          (render-canvas-layers (reverse (canvas-context-layers context)) canvas-area buffer)
          (render-canvas-labels (reverse (canvas-context-labels context)) canvas-area
                                (canvas-x-bounds canvas) (canvas-y-bounds canvas) buffer)))))
  nil)
