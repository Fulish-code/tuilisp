;;;; src/gauge.lisp
;;;;
;;;; The gauge widgets: GAUGE, a progress bar made of blocks, and LINE-GAUGE, a label followed by
;;;; a line. Port of ratatui-widgets/src/gauge.rs.
;;;;
;;;; Both are immutable (GAUGE-WITH and LINE-GAUGE-WITH return changed copies). The ratio is a
;;;; double float between 0 and 1.

(in-package #:tuilisp)

(defun ensure-ratio (ratio)
  "RATIO as a double float; signals an error unless it is a real number from 0 to 1."
  (unless (and (realp ratio) (<= 0 ratio 1))
    (error "Ratio should be between 0 and 1 inclusively."))
  (float ratio 1d0))

(defun percent-ratio (percent)
  "The ratio, a double float, for PERCENT, an integer from 0 to 100; signals an error otherwise."
  (unless (and (integerp percent) (<= 0 percent 100))
    (error "Percentage should be between 0 and 100 inclusively."))
  (/ (float percent 1d0) 100d0))

;;; Gauge

(defstruct (gauge (:constructor %make-gauge (block ratio label use-unicode style gauge-style))
                  (:copier nil)
                  (:predicate gauge-p))
  "A progress bar: a block, the ratio of the area that is filled, a label for its middle, whether
to use partial blocks for the last cell, a style for the whole area and one for the filled part.
Ratatui's Gauge."
  (block nil :read-only t)
  (ratio 0d0 :type double-float :read-only t)
  (label nil :type (or null span) :read-only t)
  (use-unicode nil :read-only t)
  (style (style) :type style :read-only t)
  (gauge-style (style) :type style :read-only t))

(defun make-gauge (&key block (ratio 0) percent label use-unicode style gauge-style)
  "A gauge that is filled up to RATIO, a real number from 0 to 1, or to PERCENT, an integer from 0
to 100 (it replaces RATIO). BLOCK is a block that goes around it. LABEL is a span designator
shown in the middle; it is the percentage by default. With USE-UNICODE true the last filled cell
can be a partial block, which makes the bar more precise. STYLE is a style designator for the
whole area, and GAUGE-STYLE one for the filled part: its foreground color is the color of the bar
and its background color the one of the rest. Ratatui's Gauge::default with its builder
methods."
  (check-type block (or null block-widget))
  (%make-gauge block (if percent (percent-ratio percent) (ensure-ratio ratio))
               (and label (ensure-span label)) (and use-unicode t) (ensure-style style)
               (ensure-style gauge-style)))

(defun gauge-with (gauge &key (block (gauge-block gauge)) (ratio nil ratio-p)
                           (percent nil percent-p) (label (gauge-label gauge))
                           (use-unicode (gauge-use-unicode gauge)) (style (gauge-style gauge))
                           (gauge-style (gauge-gauge-style gauge)))
  "GAUGE with some of its parts replaced. The keywords are those of MAKE-GAUGE, and a part that
is not given stays as it is (give NIL to remove the block or the label)."
  (make-gauge :block block
              :ratio (cond (percent-p 0) (ratio-p ratio) (t (gauge-ratio gauge)))
              :percent (and percent-p percent)
              :label label :use-unicode use-unicode :style style :gauge-style gauge-style))

(defmethod style-of ((gauge gauge)) (gauge-style gauge))

(defmethod restyle ((gauge gauge) style)
  (gauge-with gauge :style style))

(defmethod print-object ((gauge gauge) stream)
  (with-debug-output (gauge stream)
    (format stream "~F" (gauge-ratio gauge))))

(defmethod render ((gauge gauge) area buffer)
  (buffer-set-style buffer area (gauge-style gauge))
  (render (gauge-block gauge) area buffer)
  (render-gauge gauge (block-inner (gauge-block gauge) area) buffer)
  nil)

(defun gauge-unicode-block (fraction)
  "The partial block for a cell that is filled up to FRACTION, a double float from 0 to 1."
  (case (rust-round (* fraction 8d0))
    (1 (level-set-one-eighth +block-nine-levels+))
    (2 (level-set-one-quarter +block-nine-levels+))
    (3 (level-set-three-eighths +block-nine-levels+))
    (4 (level-set-half +block-nine-levels+))
    (5 (level-set-five-eighths +block-nine-levels+))
    (6 (level-set-three-quarters +block-nine-levels+))
    (7 (level-set-seven-eighths +block-nine-levels+))
    (8 (level-set-full +block-nine-levels+))
    (t " ")))

(defun render-gauge (gauge gauge-area buffer)
  "Draw the filled part and the label of GAUGE in GAUGE-AREA."
  (unless (rect-empty-p gauge-area)
    (let ((gauge-style (gauge-gauge-style gauge))
          (ratio (gauge-ratio gauge)))
      (buffer-set-style buffer gauge-area gauge-style)
      ;; the label is in the middle of the area
      (let* ((label (or (gauge-label gauge)
                        (span (format nil "~D%" (rust-round (* ratio 100d0))))))
             (clamped-label-width (min (rect-width gauge-area) (min +u16-max+ (span-width label))))
             (label-col (+ (rect-left gauge-area)
                           (floor (- (rect-width gauge-area) clamped-label-width) 2)))
             (label-row (+ (rect-top gauge-area) (floor (rect-height gauge-area) 2)))
             ;; the gauge is filled proportionally to the ratio
             (filled-width (* (float (rect-width gauge-area) 1d0) ratio))
             (end (+ (rect-left gauge-area)
                     (if (gauge-use-unicode gauge)
                         (floor filled-width)
                         (rust-round filled-width))))
             (fg (or (style-fg gauge-style) :reset))
             (bg (or (style-bg gauge-style) :reset)))
        (loop for y from (rect-top gauge-area) below (rect-bottom gauge-area)
              do ;; the filled part is full blocks; the cells under the label are spaces with the
                 ;; colors swapped, otherwise the label would be inverted
                 (loop for x from (rect-left gauge-area) below end
                       do (let ((cell (buffer-ref buffer x y)))
                            (if (or (< x label-col) (> x (+ label-col clamped-label-width))
                                    (/= y label-row))
                                (cell-set-fg (cell-set-bg (cell-set-symbol cell
                                                                           (level-set-full +block-nine-levels+))
                                                          bg)
                                             fg)
                                (cell-set-fg (cell-set-bg (cell-set-symbol cell " ") fg) bg))))
                 (when (and (gauge-use-unicode gauge) (< ratio 1d0)
                            (rect-contains-p (buffer-area buffer) (pos end y)))
                   (cell-set-symbol (buffer-ref buffer end y)
                                    (gauge-unicode-block (- filled-width (ffloor filled-width))))))
        (buffer-set-span buffer label-col label-row label clamped-label-width)))))

;;; Line gauge

(defstruct (line-gauge (:constructor %make-line-gauge (block ratio label style filled-symbol
                                                       unfilled-symbol filled-style
                                                       unfilled-style))
                       (:copier nil)
                       (:predicate line-gauge-p))
  "A line with a label before it, of which the part that matches the ratio is filled. Ratatui's
LineGauge."
  (block nil :read-only t)
  (ratio 0d0 :type double-float :read-only t)
  (label nil :type (or null line) :read-only t)
  (style (style) :type style :read-only t)
  (filled-symbol "" :type string :read-only t)
  (unfilled-symbol "" :type string :read-only t)
  (filled-style (style) :type style :read-only t)
  (unfilled-style (style) :type style :read-only t))

(defun make-line-gauge (&key block (ratio 0) label style
                          (filled-symbol (line-set-horizontal +line-normal+))
                          (unfilled-symbol (line-set-horizontal +line-normal+))
                          filled-style unfilled-style)
  "A line gauge that is filled up to RATIO, a real number from 0 to 1. BLOCK is a block that
goes around it. LABEL is a line designator shown before the line; it is the percentage by
default. The line is made of FILLED-SYMBOL with FILLED-STYLE and UNFILLED-SYMBOL with
UNFILLED-STYLE, and STYLE is a style designator for the whole area. Ratatui's LineGauge::default
with its builder methods."
  (check-type block (or null block-widget))
  (check-type filled-symbol string)
  (check-type unfilled-symbol string)
  (%make-line-gauge block (ensure-ratio ratio) (and label (ensure-line label)) (ensure-style style)
                    filled-symbol unfilled-symbol (ensure-style filled-style)
                    (ensure-style unfilled-style)))

(defun line-gauge-with (gauge &key (block (line-gauge-block gauge)) (ratio (line-gauge-ratio gauge))
                                (label (line-gauge-label gauge)) (style (line-gauge-style gauge))
                                (filled-symbol (line-gauge-filled-symbol gauge))
                                (unfilled-symbol (line-gauge-unfilled-symbol gauge))
                                (filled-style (line-gauge-filled-style gauge))
                                (unfilled-style (line-gauge-unfilled-style gauge)))
  "GAUGE with some of its parts replaced. The keywords are those of MAKE-LINE-GAUGE, and a part
that is not given stays as it is (give NIL to remove the block or the label)."
  (make-line-gauge :block block :ratio ratio :label label :style style
                   :filled-symbol filled-symbol :unfilled-symbol unfilled-symbol
                   :filled-style filled-style :unfilled-style unfilled-style))

(defmethod style-of ((gauge line-gauge)) (line-gauge-style gauge))

(defmethod restyle ((gauge line-gauge) style)
  (line-gauge-with gauge :style style))

(defmethod print-object ((gauge line-gauge) stream)
  (with-debug-output (gauge stream)
    (format stream "~F" (line-gauge-ratio gauge))))

(defmethod render ((gauge line-gauge) area buffer)
  (buffer-set-style buffer area (line-gauge-style gauge))
  (render (line-gauge-block gauge) area buffer)
  (let ((gauge-area (block-inner (line-gauge-block gauge) area)))
    (unless (rect-empty-p gauge-area)
      (let* ((ratio (line-gauge-ratio gauge))
             ;; Rust formats the percentage as {:3.0}: the nearest integer, with ties to even
             (label (or (line-gauge-label gauge)
                        (line (format nil "~3D%" (round (* ratio 100d0))))))
             (row (rect-top gauge-area)))
        (let ((start (1+ (buffer-set-line buffer (rect-left gauge-area) row label
                                          (rect-width gauge-area)))))
          (when (< start (rect-right gauge-area))
            (let ((end (+ start (floor (* (float (sat- (rect-right gauge-area) start) 1d0) ratio)))))
              (loop for col from start below end
                    do (cell-set-style (cell-set-symbol (buffer-ref buffer col row)
                                                        (line-gauge-filled-symbol gauge))
                                       (line-gauge-filled-style gauge)))
              (loop for col from end below (rect-right gauge-area)
                    do (cell-set-style (cell-set-symbol (buffer-ref buffer col row)
                                                        (line-gauge-unfilled-symbol gauge))
                                       (line-gauge-unfilled-style gauge)))))))))
  nil)
