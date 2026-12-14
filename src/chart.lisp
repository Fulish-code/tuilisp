;;;; src/chart.lisp
;;;;
;;;; The chart widget: one or more datasets plotted in a cartesian coordinate system, with an axis
;;;; for each direction (bounds, a title and labels) and a legend. Port of
;;;; ratatui-widgets/src/chart.rs.
;;;;
;;;; The data of a dataset is a list or vector of points, each a list (X Y) or a pair (X . Y) of
;;;; real numbers, which are converted to double floats. The Y axis goes from the bottom to the
;;;; top, as in mathematics, unlike the rows of a buffer. The chart is drawn on a canvas, so a
;;;; dataset uses the marker of the canvas for its points, and only the data inside the bounds of
;;;; the axes is shown.

(in-package #:tuilisp)

;;; Axes

(defstruct (axis (:constructor %make-axis (title bounds labels style labels-alignment))
                 (:copier nil)
                 (:predicate axis-p))
  "An axis of a chart: an optional title shown at its end (the right of an X axis, the top of a Y
axis), the bounds of the data it shows, the labels spread along it and the style of the axis. The
labels are put on the left of or below the axis, aligned as LABELS-ALIGNMENT says. Ratatui's
Axis."
  (title nil :type (or null line) :read-only t)
  (bounds '(0d0 0d0) :type list :read-only t)
  (labels '() :type list :read-only t)
  (style (style) :type style :read-only t)
  (labels-alignment :left :type horizontal-alignment :read-only t))

(defun make-axis (&key title (bounds '(0 0)) labels style (labels-alignment :left))
  "An axis. TITLE is a line designator (or NIL for none) shown at the end of the axis. BOUNDS is a
list or vector of the smallest and the largest value of the axis; the data outside of them is not
shown. LABELS is a list of line designators spread along the axis, the first at its start and the
last at its end; give at least two to see any. STYLE is a style designator for the axis itself.
LABELS-ALIGNMENT, :LEFT, :CENTER or :RIGHT, says how the labels line up with the ticks. Ratatui's
Axis::default with its builder methods."
  (check-type labels-alignment horizontal-alignment)
  (%make-axis (and title (ensure-line title)) (canvas-bounds bounds) (mapcar #'ensure-line labels)
              (ensure-style style) labels-alignment))

(defun axis-with (axis &key (title (axis-title axis)) (bounds (axis-bounds axis))
                         (labels (axis-labels axis)) (style (axis-style axis))
                         (labels-alignment (axis-labels-alignment axis)))
  "AXIS with some of its parts replaced. The keywords are those of MAKE-AXIS, and a part that is
not given stays as it is."
  (make-axis :title title :bounds bounds :labels labels :style style
             :labels-alignment labels-alignment))

(defmethod style-of ((axis axis)) (axis-style axis))
(defmethod restyle ((axis axis) style) (axis-with axis :style style))

(defmethod print-object ((axis axis) stream)
  (with-debug-output (axis stream)
    (format stream "~S ~D labels" (axis-bounds axis) (length (axis-labels axis)))))

;;; Graph types

(deftype graph-type ()
  "How a dataset is drawn: :SCATTER (a dot for each point, the default), :LINE (also a line
between each point and the next), :BAR (a bar from the X axis to each point) or :AREA (a line
whose area down to the dataset's FILL-TO-Y is filled). Ratatui's GraphType."
  '(member :scatter :line :bar :area))

(defparameter *graph-type-names*
  '((:scatter . "Scatter") (:line . "Line") (:bar . "Bar") (:area . "Area"))
  "The names of the graph types as Rust's strum prints and parses them.")

(defun graph-type-string (graph-type)
  "The name of GRAPH-TYPE as Ratatui's Display shows it: \"Scatter\", \"Line\", \"Bar\" or
\"Area\"."
  (check-type graph-type graph-type)
  (cdr (assoc graph-type *graph-type-names*)))

(defun parse-graph-type (string)
  "The graph type named STRING (as GRAPH-TYPE-STRING prints it), or NIL if there is none."
  (car (rassoc string *graph-type-names* :test #'string=)))

;;; Legend positions

(deftype legend-position ()
  "Where the legend of a chart goes: :TOP (centered), :TOP-RIGHT (the default), :TOP-LEFT, :LEFT
and :RIGHT (centered vertically), :BOTTOM (centered), :BOTTOM-RIGHT or :BOTTOM-LEFT. Ratatui's
LegendPosition."
  '(member :top :top-right :top-left :left :right :bottom :bottom-right :bottom-left))

(defun legend-position-layout (position area legend-width legend-height x-title-width
                               y-title-width)
  "The area of a legend of the given size placed at POSITION in AREA, the graph area of a chart,
or NIL if there is no room for it. The widths of the titles of the X and the Y axes (0 if they are
not shown) move it so that it does not cover them. Ratatui's LegendPosition::layout."
  (check-type position legend-position)
  (let ((height-margin (- (rect-height area) legend-height)))
    (when (/= x-title-width 0) (decf height-margin))
    (when (/= y-title-width 0) (decf height-margin))
    (when (< height-margin 0)
      (return-from legend-position-layout nil))
    (flet ((vertical-center ()
             (let ((y (floor (- (rect-height area) legend-height) 2)))
               (when (/= y-title-width 0) (incf y))
               (when (/= x-title-width 0) (setf y (max 0 (1- y))))
               y)))
      (multiple-value-bind (x y)
          (ecase position
            (:top-right
             (values (- (rect-right area) legend-width)
                     (if (> (+ legend-width y-title-width) (rect-width area))
                         (1+ (rect-top area))
                         (rect-top area))))
            (:top-left
             (values (rect-left area)
                     (if (/= y-title-width 0) (1+ (rect-top area)) (rect-top area))))
            (:top
             (let ((x (floor (- (rect-width area) legend-width) 2)))
               (values (+ (rect-left area) x)
                       (if (> (+ (rect-left area) y-title-width) x)
                           (1+ (rect-top area))
                           (rect-top area)))))
            (:left
             (values (rect-left area) (+ (rect-top area) (vertical-center))))
            (:right
             (values (- (rect-right area) legend-width) (+ (rect-top area) (vertical-center))))
            (:bottom-left
             (values (rect-left area)
                     (if (> (+ x-title-width legend-width) (rect-width area))
                         (- (rect-bottom area) legend-height 1)
                         (- (rect-bottom area) legend-height))))
            (:bottom-right
             (values (- (rect-right area) legend-width)
                     (if (/= x-title-width 0)
                         (- (rect-bottom area) legend-height 1)
                         (- (rect-bottom area) legend-height))))
            (:bottom
             (let ((x (+ (rect-left area) (floor (- (rect-width area) legend-width) 2))))
               (values x
                       (if (> (+ x legend-width) (- (rect-right area) x-title-width))
                           (- (rect-bottom area) legend-height 1)
                           (- (rect-bottom area) legend-height))))))
        (rect x y legend-width legend-height)))))

;;; Datasets

(defstruct (dataset (:constructor %make-dataset (name data marker graph-type style fill-to-y))
                    (:copier nil)
                    (:predicate dataset-p))
  "A group of data points of a chart. The name, a line, is shown in the legend, but only for the
datasets that have one. DATA is a vector of double floats with the X and the Y of each point one
after the other. Ratatui's Dataset."
  (name nil :type (or null line) :read-only t)
  (data (make-array 0 :element-type 'double-float) :type (simple-array double-float (*))
   :read-only t)
  (marker :dot :type marker :read-only t)
  (graph-type :scatter :type graph-type :read-only t)
  (style (style) :type style :read-only t)
  (fill-to-y 0d0 :type double-float :read-only t))

(defun make-dataset (&key name data (marker :dot) (graph-type :scatter) style (fill-to-y 0))
  "A dataset. NAME is a line designator for the legend (the empty string is a name too), or NIL
for a dataset that is not in the legend. DATA is a list or vector of points, each a list (X Y) or
a pair (X . Y). MARKER is the marker the points are drawn with (see MAKE-CANVAS), GRAPH-TYPE says
how they are joined (see GRAPH-TYPE) and FILL-TO-Y is the height down to which an :AREA dataset is
filled. The foreground color of STYLE, a style designator, is the color of the points and the
whole style is that of the name in the legend. Ratatui's Dataset::default with its builder
methods."
  (check-type marker marker)
  (check-type graph-type graph-type)
  (%make-dataset (and name (ensure-line name)) (coordinate-vector data) marker graph-type
                 (ensure-style style) (float fill-to-y 1d0)))

(defun dataset-with (dataset &key (name (dataset-name dataset)) (data nil data-p)
                               (marker (dataset-marker dataset))
                               (graph-type (dataset-graph-type dataset))
                               (style (dataset-style dataset))
                               (fill-to-y (dataset-fill-to-y dataset)))
  "DATASET with some of its parts replaced. The keywords are those of MAKE-DATASET, and a part
that is not given stays as it is."
  (check-type marker marker)
  (check-type graph-type graph-type)
  (%make-dataset (and name (ensure-line name))
                 (if data-p (coordinate-vector data) (dataset-data dataset))
                 marker graph-type (ensure-style style) (float fill-to-y 1d0)))

(defun dataset-point-count (dataset)
  "The number of points of DATASET."
  (floor (length (dataset-data dataset)) 2))

(defmethod style-of ((dataset dataset)) (dataset-style dataset))
(defmethod restyle ((dataset dataset) style) (dataset-with dataset :style style))

(defmethod print-object ((dataset dataset) stream)
  (with-debug-output (dataset stream)
    (format stream "~S ~S, ~D points" (and (dataset-name dataset) (line-string (dataset-name dataset)))
            (dataset-graph-type dataset) (dataset-point-count dataset))))
