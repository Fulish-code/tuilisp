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

;;; The widget

(defstruct (chart (:constructor %make-chart (block x-axis y-axis datasets style
                                             hidden-legend-constraints legend-position))
                  (:copier nil)
                  (:predicate chart-p))
  "A chart: its datasets (a list), the two axes, a style for the whole area, the legend position
(or NIL for no legend) and the constraints on the size of the legend. Ratatui's Chart."
  (block nil :read-only t)
  (x-axis (make-axis) :type axis :read-only t)
  (y-axis (make-axis) :type axis :read-only t)
  (datasets '() :type list :read-only t)
  (style (style) :type style :read-only t)
  (hidden-legend-constraints (list (constraint-ratio 1 4) (constraint-ratio 1 4))
   :type list :read-only t)
  (legend-position :top-right :type (or null legend-position) :read-only t))

(defun make-chart (datasets &key block style (x-axis (make-axis)) (y-axis (make-axis))
                              (hidden-legend-constraints (list (constraint-ratio 1 4)
                                                               (constraint-ratio 1 4)))
                              (legend-position :top-right))
  "A chart that plots DATASETS, a list of datasets (see MAKE-DATASET), later ones on top of
earlier ones. BLOCK is a block that goes around the chart and STYLE a style designator for its
whole area. X-AXIS and Y-AXIS are axes (see MAKE-AXIS). The legend lists the named datasets at
LEGEND-POSITION (see LEGEND-POSITION), or is not shown if that is NIL. It is also hidden if it
would take more than HIDDEN-LEGEND-CONSTRAINTS say, a list of the largest width and height as
constraint designators (by default a quarter of the plot area each). Ratatui's Chart::new with
its builder methods."
  (check-type block (or null block-widget))
  (check-type x-axis axis)
  (check-type y-axis axis)
  (check-type legend-position (or null legend-position))
  (dolist (dataset datasets) (check-type dataset dataset))
  (destructuring-bind (width height) hidden-legend-constraints
    (%make-chart block x-axis y-axis (coerce datasets 'list) (ensure-style style)
                 (list (ensure-constraint width) (ensure-constraint height)) legend-position)))

(defun chart-with (chart &key (block (chart-block chart)) (datasets (chart-datasets chart))
                           (style (chart-style chart)) (x-axis (chart-x-axis chart))
                           (y-axis (chart-y-axis chart))
                           (hidden-legend-constraints (chart-hidden-legend-constraints chart))
                           (legend-position (chart-legend-position chart)))
  "CHART with some of its parts replaced. The keywords are those of MAKE-CHART, and a part that
is not given stays as it is (give NIL as LEGEND-POSITION to hide the legend)."
  (make-chart datasets :block block :style style :x-axis x-axis :y-axis y-axis
                       :hidden-legend-constraints hidden-legend-constraints
                       :legend-position legend-position))

(defmethod style-of ((chart chart)) (chart-style chart))
(defmethod restyle ((chart chart) style) (chart-with chart :style style))

(defmethod print-object ((chart chart) stream)
  (with-debug-output (chart stream)
    (format stream "~D datasets" (length (chart-datasets chart)))))

;;; Layout

(defstruct (chart-layout (:copier nil))
  "Where the parts of a chart go in the area it is rendered in. The titles are positions
(X . Y), the labels, axes and legend are rows or columns, or NIL if they are not shown."
  title-x title-y label-x label-y axis-x axis-y legend-area graph-area)

(defun chart-max-width-of-labels-left-of-y-axis (chart area has-y-axis)
  "The width of the column on the left of the Y axis: the widest label of the Y axis or the part
of the first label of the X axis that sticks out on the left, at most a third of AREA."
  (let ((max-width (reduce #'max (chart-y-labels chart) :key #'line-width :initial-value 0))
        (first-x-label (first (axis-labels (chart-x-axis chart)))))
    (when first-x-label
      (let ((first-label-width (line-width first-x-label)))
        (setf max-width
              (max max-width
                   (ecase (axis-labels-alignment (chart-x-axis chart))
                     ;; The last character of the label should be below the Y axis when it
                     ;; exists, not on its left
                     (:left (sat- first-label-width (if has-y-axis 1 0)))
                     (:center (floor first-label-width 2))
                     (:right 0))))))
    (min max-width (floor (rect-width area) 3))))

(defun chart-y-labels (chart) (axis-labels (chart-y-axis chart)))

(defun chart-legend-area (chart graph-area title-x title-y)
  "The area of the legend of CHART in GRAPH-AREA, or NIL if it is hidden or there is no room."
  (let ((position (chart-legend-position chart))
        (widths (loop for dataset in (chart-datasets chart)
                      when (dataset-name dataset)
                        collect (line-width (dataset-name dataset)))))
    (when (and position widths)
      (let* ((inner-width (reduce #'max widths))
             (legend-width (+ inner-width 2))
             (legend-height (+ (length widths) 2))
             (max-width (rect-width
                         (first (split (layout-horizontal
                                        (list (first (chart-hidden-legend-constraints chart)))
                                        :flex :start)
                                       graph-area))))
             (max-height (rect-height
                          (first (split (layout-vertical
                                         (list (second (chart-hidden-legend-constraints chart)))
                                         :flex :start)
                                        graph-area)))))
        (when (and (> inner-width 0) (<= legend-width max-width) (<= legend-height max-height))
          (legend-position-layout
           position graph-area legend-width legend-height
           (if (and title-x (axis-title (chart-x-axis chart)))
               (line-width (axis-title (chart-x-axis chart)))
               0)
           (if (and title-y (axis-title (chart-y-axis chart)))
               (line-width (axis-title (chart-y-axis chart)))
               0)))))))

(defun chart-layout-of (chart area)
  "The CHART-LAYOUT of CHART in AREA, or NIL if AREA is empty. Ratatui's Chart::layout."
  (when (or (zerop (rect-height area)) (zerop (rect-width area)))
    (return-from chart-layout-of nil))
  (let* ((x (rect-left area))
         (y (1- (rect-bottom area)))
         (x-labels (axis-labels (chart-x-axis chart)))
         (y-labels (chart-y-labels chart))
         (label-x nil) (label-y nil) (axis-x nil) (axis-y nil))
    (when (and x-labels (> y (rect-top area)))
      (setf label-x y)
      (decf y))
    (when y-labels
      (setf label-y x))
    (incf x (chart-max-width-of-labels-left-of-y-axis chart area (and y-labels t)))
    (when (and x-labels (> y (rect-top area)))
      (setf axis-x y)
      (decf y))
    (when (and y-labels (< (1+ x) (rect-right area)))
      (setf axis-y x)
      (incf x))
    (let* ((graph-width (sat- (rect-right area) x))
           (graph-height (sat+ (sat- y (rect-top area)) 1))
           (graph-area (rect x (rect-top area) graph-width graph-height))
           (x-title (axis-title (chart-x-axis chart)))
           (y-title (axis-title (chart-y-axis chart)))
           (title-x nil)
           (title-y nil))
      (when x-title
        (let ((w (line-width x-title)))
          (when (and (< w (rect-width graph-area)) (> (rect-height graph-area) 2))
            (setf title-x (cons (+ x (rect-width graph-area) (- w)) y)))))
      (when y-title
        (let ((w (line-width y-title)))
          (when (and (< (1+ w) (rect-width graph-area)) (> (rect-height graph-area) 2))
            (setf title-y (cons x (rect-top area))))))
      (make-chart-layout :title-x title-x :title-y title-y :label-x label-x :label-y label-y
                         :axis-x axis-x :axis-y axis-y
                         :legend-area (chart-legend-area chart graph-area title-x title-y)
                         :graph-area graph-area))))

;;; Rendering

(defun render-chart-label (buffer label label-area alignment)
  (render (with-alignment label alignment) label-area buffer))

(defun chart-first-x-label-area (chart y label-width max-width-after-y-axis chart-area graph-area)
  (multiple-value-bind (min-x max-x)
      (ecase (axis-labels-alignment (chart-x-axis chart))
        (:left (values (rect-left chart-area) (rect-left graph-area)))
        (:center (values (rect-left chart-area)
                         (+ (rect-left graph-area) (min max-width-after-y-axis label-width))))
        (:right (values (sat- (rect-left graph-area) 1)
                        (+ (rect-left graph-area) max-width-after-y-axis))))
    (rect min-x y (max 0 (- max-x min-x)) 1)))

(defun render-chart-x-labels (chart buffer layout chart-area graph-area)
  (let ((y (chart-layout-label-x layout))
        (labels (axis-labels (chart-x-axis chart))))
    (when (and y (>= (length labels) 2))
      (let* ((count (length labels))
             (width-between-ticks (floor (rect-width graph-area) count))
             (label-area (chart-first-x-label-area chart y (line-width (first labels))
                                                   width-between-ticks chart-area graph-area))
             (label-alignment (ecase (axis-labels-alignment (chart-x-axis chart))
                                (:left :right) (:center :center) (:right :left))))
        (render-chart-label buffer (first labels) label-area label-alignment)
        (loop for label in (rest (butlast labels))
              for i from 1
              do ;; one space is left before each intermediate label
                 (render-chart-label buffer label
                                     (rect (+ (rect-left graph-area) (* i width-between-ticks) 1)
                                           y (sat- width-between-ticks 1) 1)
                                     :center))
        ;; the last label is aligned right to be at the edge of the graph area
        (render-chart-label buffer (car (last labels))
                            (rect (- (rect-right graph-area) width-between-ticks) y
                                  width-between-ticks 1)
                            :right)))))

(defun render-chart-y-labels (chart buffer layout chart-area graph-area)
  (let ((x (chart-layout-label-y layout))
        (labels (chart-y-labels chart)))
    (when (and x (>= (length labels) 2))
      (let ((count (length labels)))
        (loop for label in labels
              for i from 0
              do (let ((dy (floor (* i (1- (rect-height graph-area))) (1- count))))
                   (when (< dy (rect-bottom graph-area))
                     (render-chart-label
                      buffer label
                      (rect x (- (sat- (rect-bottom graph-area) 1) dy)
                            (sat- (- (rect-left graph-area) (rect-left chart-area)) 1) 1)
                      (axis-labels-alignment (chart-y-axis chart))))))))))

(defun paint-chart-datasets (chart context)
  "Draw the datasets of CHART on the canvas context CONTEXT."
  (dolist (dataset (chart-datasets chart))
    (canvas-context-set-marker context (dataset-marker dataset))
    (let* ((color (or (style-fg (dataset-style dataset)) :reset))
           (data (dataset-data dataset))
           (count (length data)))
      (canvas-context-draw context (%make-points data color))
      (ecase (dataset-graph-type dataset)
        (:scatter)
        (:line
         (loop for i from 0 to (- count 4) by 2
               do (canvas-context-draw
                   context (%make-canvas-line (aref data i) (aref data (+ i 1))
                                              (aref data (+ i 2)) (aref data (+ i 3)) color))))
        (:bar
         (loop for i from 0 below count by 2
               do (canvas-context-draw
                   context (%make-canvas-line (aref data i) 0d0 (aref data i) (aref data (1+ i))
                                              color))))
        (:area
         (loop for i from 0 to (- count 4) by 2
               do (canvas-context-draw
                   context (%make-filled-line (aref data i) (aref data (+ i 1))
                                              (aref data (+ i 2)) (aref data (+ i 3))
                                              (dataset-fill-to-y dataset) color))))))))

(defun render-chart-title (title position graph-area original-style buffer)
  (destructuring-bind (x . y) position
    (let ((width (min (sat- (rect-right graph-area) x) (line-width title))))
      (buffer-set-style buffer (rect x y width 1) original-style)
      (buffer-set-line buffer x y title width))))

(defun render-chart-legend (chart legend-area original-style buffer)
  "Draw the legend: a border with the names of the named datasets, each with the style of its
dataset patched over the style of the name."
  (buffer-set-style buffer legend-area original-style)
  (render (bordered-block) legend-area buffer)
  (loop for dataset in (remove nil (chart-datasets chart) :key #'dataset-name)
        for i from 0
        do (render (patch-style (dataset-name dataset) (dataset-style dataset))
                   (rect (1+ (rect-x legend-area)) (+ (rect-y legend-area) 1 i)
                         (sat- (rect-width legend-area) 2) 1)
                   buffer)))

(defmethod render ((chart chart) area buffer)
  (buffer-set-style buffer area (chart-style chart))
  (render (chart-block chart) area buffer)
  (let* ((chart-area (block-inner (chart-block chart) area))
         (layout (chart-layout-of chart chart-area)))
    (when layout
      (let* ((graph-area (chart-layout-graph-area layout))
             ;; The style of the whole widget. It resets the style of the cells of the parts that
             ;; are put on top of the graph area (the legend and the titles of the axes).
             (original-style (let ((cell (buffer-cell buffer (rect-left area) (rect-top area))))
                               (if cell (cell-style cell) (style)))))
        (render-chart-x-labels chart buffer layout chart-area graph-area)
        (render-chart-y-labels chart buffer layout chart-area graph-area)
        (let ((y (chart-layout-axis-x layout)))
          (when y
            (loop for x from (rect-left graph-area) below (rect-right graph-area)
                  do (let ((cell (buffer-cell buffer x y)))
                       (when cell
                         (cell-set-style (cell-set-symbol cell (line-set-horizontal +line-normal+))
                                         (axis-style (chart-x-axis chart))))))))
        (let ((x (chart-layout-axis-y layout)))
          (when x
            (loop for y from (rect-top graph-area) below (rect-bottom graph-area)
                  do (let ((cell (buffer-cell buffer x y)))
                       (when cell
                         (cell-set-style (cell-set-symbol cell (line-set-vertical +line-normal+))
                                         (axis-style (chart-y-axis chart))))))))
        (let ((x (chart-layout-axis-y layout))
              (y (chart-layout-axis-x layout)))
          (when (and x y)
            (let ((cell (buffer-cell buffer x y)))
              (when cell
                (cell-set-style (cell-set-symbol cell (line-set-bottom-left +line-normal+))
                                (axis-style (chart-x-axis chart)))))))
        (render (make-canvas :background-color (or (style-bg (chart-style chart)) :reset)
                             :x-bounds (axis-bounds (chart-x-axis chart))
                             :y-bounds (axis-bounds (chart-y-axis chart))
                             :paint (lambda (context) (paint-chart-datasets chart context)))
                graph-area buffer)
        (when (chart-layout-title-x layout)
          (render-chart-title (axis-title (chart-x-axis chart)) (chart-layout-title-x layout)
                              graph-area original-style buffer))
        (when (chart-layout-title-y layout)
          (render-chart-title (axis-title (chart-y-axis chart)) (chart-layout-title-y layout)
                              graph-area original-style buffer))
        (when (chart-layout-legend-area layout)
          (render-chart-legend chart (chart-layout-legend-area layout) original-style buffer)))))
  nil)
