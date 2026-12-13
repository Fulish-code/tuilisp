;;;; src/bar-chart.lisp
;;;;
;;;; The bar chart widget, vertical or horizontal, with groups of bars. Port of
;;;; ratatui-widgets/src/barchart.rs.
;;;;
;;;; Only the bars that fit in the area are drawn. Finding the largest value (when there is no MAX)
;;;; and the labels takes a look at all the bars, so a chart with many bars should have a MAX.

(in-package #:tuilisp)

(defstruct (bar-chart (:constructor %make-bar-chart (block bar-width bar-gap group-gap bar-set
                                                     bar-style value-style label-style style data
                                                     max direction))
                      (:copier nil)
                      (:predicate bar-chart-p))
  "A chart of groups of bars. Ratatui's BarChart."
  (block nil :read-only t)
  (bar-width 1 :type (unsigned-byte 16) :read-only t)
  (bar-gap 1 :type (unsigned-byte 16) :read-only t)
  (group-gap 0 :type (unsigned-byte 16) :read-only t)
  (bar-set +bar-nine-levels+ :type level-set :read-only t)
  (bar-style (style) :type style :read-only t)
  (value-style (style) :type style :read-only t)
  (label-style (style) :type style :read-only t)
  (style (style) :type style :read-only t)
  (data #() :type simple-vector :read-only t)
  (max nil :type (or null u64) :read-only t)
  (direction :vertical :type direction :read-only t))

(defun non-empty-groups (groups)
  "A simple vector of the groups designated by GROUPS, a list or vector, that have bars."
  (coerce (remove-if (lambda (group) (zerop (length (bar-group-bars group))))
                     (map 'list #'ensure-bar-group groups))
          'simple-vector))

(defun make-bar-chart (&key block data max (bar-width 1) (bar-gap 1) (group-gap 0)
                         (bar-set +bar-nine-levels+) bar-style value-style label-style style
                         (direction :vertical))
  "A bar chart of DATA, a list or vector of groups (see ENSURE-BAR-GROUP; a group without bars is
left out). BLOCK is a block that goes around it and STYLE a style designator for the whole
area. MAX is the value that makes a bar as long as the chart; by default it is the largest value.
Each bar is BAR-WIDTH cells wide (a chart with a bar width of 0 draws nothing) with BAR-GAP cells
between bars and GROUP-GAP between groups, and is made of the symbols of BAR-SET. BAR-STYLE,
VALUE-STYLE and LABEL-STYLE are style designators for the bars, their values and their labels.
DIRECTION is :VERTICAL or :HORIZONTAL. Ratatui's BarChart::default, new, horizontal and grouped
with the builder methods."
  (check-type max (or null u64))
  (check-type bar-width (unsigned-byte 16))
  (check-type bar-gap (unsigned-byte 16))
  (check-type group-gap (unsigned-byte 16))
  (check-type bar-set level-set)
  (check-type direction direction)
  (check-type block (or null block-widget))
  (%make-bar-chart block bar-width bar-gap group-gap bar-set (ensure-style bar-style)
                   (ensure-style value-style) (ensure-style label-style) (ensure-style style)
                   (non-empty-groups data) max direction))

(defun bar-chart-with (chart &key (block (bar-chart-block chart)) (data (bar-chart-data chart))
                               (max (bar-chart-max chart)) (bar-width (bar-chart-bar-width chart))
                               (bar-gap (bar-chart-bar-gap chart))
                               (group-gap (bar-chart-group-gap chart))
                               (bar-set (bar-chart-bar-set chart))
                               (bar-style (bar-chart-bar-style chart))
                               (value-style (bar-chart-value-style chart))
                               (label-style (bar-chart-label-style chart))
                               (style (bar-chart-style chart))
                               (direction (bar-chart-direction chart)))
  "CHART with some of its parts replaced. The keywords are those of MAKE-BAR-CHART, and a part
that is not given stays as it is."
  (make-bar-chart :block block :data data :max max :bar-width bar-width :bar-gap bar-gap
                  :group-gap group-gap :bar-set bar-set :bar-style bar-style
                  :value-style value-style :label-style label-style :style style
                  :direction direction))

(defun bar-chart-add-data (chart group)
  "CHART with GROUP (see ENSURE-BAR-GROUP) added after its groups, unless it has no bars.
Ratatui's BarChart::data."
  (let ((group (ensure-bar-group group)))
    (if (zerop (length (bar-group-bars group)))
        chart
        (bar-chart-with chart :data (concatenate 'simple-vector (bar-chart-data chart)
                                                 (vector group))))))

(defmethod style-of ((chart bar-chart)) (bar-chart-style chart))

(defmethod restyle ((chart bar-chart) style)
  (bar-chart-with chart :style style))

(defmethod print-object ((chart bar-chart) stream)
  (with-debug-output (chart stream)
    (format stream "~D groups" (length (bar-chart-data chart)))))

;;; Sizes

(defun bar-chart-scale-ticks (value max max-length)
  "The length in eighths of a cell of a bar of VALUE, when MAX makes it MAX-LENGTH cells long."
  (let ((max-ticks (* max-length 8)))
    (min max-ticks (floor (* value max-ticks) max))))

(defun bar-chart-maximum-data-value (chart)
  "The value that makes a full bar: the MAX of CHART or its largest value, and at least 1."
  (max 1 (or (bar-chart-max chart)
             (let ((largest 0))
               (loop for group across (bar-chart-data chart)
                     do (setf largest (max largest (or (bar-group-max group) 0))))
               largest))))

(defun bar-chart-group-ticks (chart available-space bar-max-length)
  "For each group of CHART that fits in AVAILABLE-SPACE columns or rows, a list of the lengths in
eighths of the bars of the group that fit, with BAR-MAX-LENGTH cells for the largest value."
  (let ((max (bar-chart-maximum-data-value chart))
        (space available-space)
        (bar-width (bar-chart-bar-width chart))
        (bar-gap (bar-chart-bar-gap chart))
        (result '()))
    (loop for group across (bar-chart-data chart)
          do (when (zerop space)
               (return))
             (let* ((bars (bar-group-bars group))
                    (n-bars (length bars))
                    (group-width (+ (* n-bars bar-width) (* (max 0 (1- n-bars)) bar-gap)))
                    (fitting (if (> space group-width)
                                 (progn
                                   (setf space (sat- space (+ group-width (bar-chart-group-gap chart)
                                                              bar-gap)))
                                   n-bars)
                                 (let ((max-bars (floor (+ space bar-gap) (+ bar-width bar-gap))))
                                   (when (plusp max-bars)
                                     (setf space 0)
                                     max-bars)))))
               (unless fitting
                 (return))
               (push (loop for i below (min fitting n-bars)
                           collect (bar-chart-scale-ticks (bar-value (svref bars i)) max
                                                          bar-max-length))
                     result)))
    (nreverse result)))

(defun bar-chart-label-info (chart available-height)
  "Whether the labels of the groups and of the bars are shown and how many rows they take, as
three values, when there are AVAILABLE-HEIGHT rows for them."
  (if (zerop available-height)
      (values nil nil 0)
      (let ((bar-label-visible (some (lambda (group)
                                       (some #'bar-label (bar-group-bars group)))
                                     (bar-chart-data chart))))
        (if (and (= available-height 1) bar-label-visible)
            (values nil t 1)
            (let ((group-label-visible (and (some #'bar-group-label (bar-chart-data chart)) t)))
              (values group-label-visible (and bar-label-visible t)
                      (+ (if group-label-visible 1 0) (if bar-label-visible 1 0))))))))

;;; Rendering

(defmethod render ((chart bar-chart) area buffer)
  (buffer-set-style buffer area (bar-chart-style chart))
  (render (bar-chart-block chart) area buffer)
  (let ((inner (block-inner (bar-chart-block chart) area)))
    (unless (or (rect-empty-p inner) (zerop (length (bar-chart-data chart)))
                (zerop (bar-chart-bar-width chart)))
      (if (eq (bar-chart-direction chart) :horizontal)
          (render-bar-chart-horizontal chart buffer inner)
          (render-bar-chart-vertical chart buffer inner))))
  nil)

(defun render-bar-chart-horizontal (chart buffer area)
  (let* ((label-size (let ((widest 0))
                       (loop for group across (bar-chart-data chart)
                             do (loop for bar across (bar-group-bars group)
                                      do (when (bar-label bar)
                                           (setf widest (max widest (line-width (bar-label bar)))))))
                       widest))
         (label-x (rect-x area))
         (margin (if (zerop label-size) 0 1))
         (bars-area (rect (+ (rect-x area) label-size margin) (rect-y area)
                          (sat- (sat- (rect-width area) label-size) margin) (rect-height area)))
         (group-ticks (bar-chart-group-ticks chart (rect-height bars-area) (rect-width bars-area)))
         (bar-width (bar-chart-bar-width chart))
         (bar-gap (bar-chart-bar-gap chart))
         (bar-y (rect-top bars-area)))
    (loop for ticks-list in group-ticks
          for group across (bar-chart-data chart)
          do (loop for ticks in ticks-list
                   for bar across (bar-group-bars group)
                   do (let* ((bar-length (floor ticks 8))
                             (bar-style (patch-style (bar-chart-bar-style chart) (bar-style bar))))
                        (dotimes (y bar-width)
                          (dotimes (x (rect-width bars-area))
                            (let ((cell (safe-cell buffer (+ (rect-left bars-area) x) (+ bar-y y))))
                              (when cell
                                (cell-set-style
                                 (cell-set-symbol cell (if (< x bar-length)
                                                           (level-set-full (bar-chart-bar-set chart))
                                                           (level-set-empty (bar-chart-bar-set chart))))
                                 bar-style)))))
                        (let ((value-area (rect (rect-x bars-area) (+ bar-y (ash bar-width -1))
                                                (rect-width bars-area) (rect-height bars-area))))
                          (when (bar-label bar)
                            (buffer-set-line buffer label-x (rect-top value-area) (bar-label bar)
                                             label-size))
                          (bar-render-value-with-different-styles
                           bar buffer value-area bar-length (bar-chart-value-style chart)
                           (bar-chart-bar-style chart)))
                        (incf bar-y (+ bar-gap bar-width))))
             ;; with no gap between groups there is no place for the label of the group; it is
             ;; also skipped if it would be outside of the area
             (let ((label-y (- bar-y bar-gap)))
               (when (and (plusp (bar-chart-group-gap chart)) (< label-y (rect-bottom bars-area)))
                 (bar-group-render-label group buffer
                                         (rect (rect-x bars-area) label-y (rect-width bars-area)
                                               (rect-height bars-area))
                                         (bar-chart-label-style chart))
                 (incf bar-y (bar-chart-group-gap chart)))))))

(defun render-bar-chart-vertical (chart buffer area)
  (multiple-value-bind (group-label-visible bar-label-visible label-height)
      (bar-chart-label-info chart (sat- (rect-height area) 1))
    (let* ((bars-area (rect (rect-x area) (rect-y area) (rect-width area)
                            (sat- (rect-height area) label-height)))
           (group-ticks (bar-chart-group-ticks chart (rect-width bars-area)
                                               (rect-height bars-area))))
      (render-bar-chart-vertical-bars chart bars-area buffer group-ticks)
      (render-bar-chart-labels-and-values chart area buffer group-label-visible
                                          bar-label-visible label-height group-ticks))))

(defun render-bar-chart-vertical-bars (chart area buffer group-ticks)
  "Draw the bars, without their labels and values, of a vertical CHART in AREA."
  (let ((bar-x (rect-left area))
        (bar-set (bar-chart-bar-set chart)))
    (loop for ticks-list in group-ticks
          for group across (bar-chart-data chart)
          do (loop for ticks in ticks-list
                   for bar across (bar-group-bars group)
                   do (let ((bar-style (patch-style (bar-chart-bar-style chart) (bar-style bar))))
                        (loop for j from (1- (rect-height area)) downto 0
                              do (let ((symbol (case ticks
                                                 (0 (level-set-empty bar-set))
                                                 (1 (level-set-one-eighth bar-set))
                                                 (2 (level-set-one-quarter bar-set))
                                                 (3 (level-set-three-eighths bar-set))
                                                 (4 (level-set-half bar-set))
                                                 (5 (level-set-five-eighths bar-set))
                                                 (6 (level-set-three-quarters bar-set))
                                                 (7 (level-set-seven-eighths bar-set))
                                                 (t (level-set-full bar-set)))))
                                   (dotimes (x (bar-chart-bar-width chart))
                                     (let ((cell (safe-cell buffer (+ bar-x x) (+ (rect-top area) j))))
                                       (when cell
                                         (cell-set-style (cell-set-symbol cell symbol) bar-style))))
                                   (setf ticks (sat- ticks 8))))
                        (incf bar-x (+ (bar-chart-bar-gap chart) (bar-chart-bar-width chart)))))
             (incf bar-x (bar-chart-group-gap chart)))))

(defun render-bar-chart-labels-and-values (chart area buffer group-label-visible bar-label-visible
                                           label-height group-ticks)
  "Draw the labels and the values of the bars and the labels of the groups of a vertical CHART."
  (let ((bar-x (rect-left area))
        (bar-y (- (rect-bottom area) label-height 1))
        (bar-width (bar-chart-bar-width chart))
        (bar-gap (bar-chart-bar-gap chart)))
    (loop for ticks-list in group-ticks
          for group across (bar-chart-data chart)
          do (when group-label-visible
               (bar-group-render-label group buffer
                                       (rect bar-x (1- (rect-bottom area))
                                             (- (* (length ticks-list) (+ bar-width bar-gap))
                                                bar-gap)
                                             1)
                                       (bar-chart-label-style chart)))
             (loop for ticks in ticks-list
                   for bar across (bar-group-bars group)
                   do (when bar-label-visible
                        (bar-render-label bar buffer bar-width bar-x (1+ bar-y)
                                          (bar-chart-label-style chart)))
                      (bar-render-value bar buffer bar-width bar-x bar-y
                                        (bar-chart-value-style chart) ticks)
                      (incf bar-x (+ bar-gap bar-width)))
             (incf bar-x (bar-chart-group-gap chart)))))
