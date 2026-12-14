;;;; tests/chart.lisp
;;;;
;;;; Ported from ratatui-widgets/src/chart.rs. Rust's rstest cases become DO-CASES.

(in-package #:tuilisp/tests)

(def-suite chart :in tuilisp)
(in-suite chart)

(defparameter *stylized*
  (style :fg :black :bg :white :add-modifier :bold :sub-modifier :dim))

(test axis-can-be-stylized
  (is (equalp *stylized* (axis-style (not-dim (bold (on-white (black (make-axis)))))))))

(test dataset-can-be-stylized
  (is (equalp *stylized* (dataset-style (not-dim (bold (on-white (black (make-dataset)))))))))

(test graph-type-to-string
  (is (string= "Scatter" (graph-type-string :scatter)))
  (is (string= "Line" (graph-type-string :line)))
  (is (string= "Bar" (graph-type-string :bar)))
  (is (string= "Area" (graph-type-string :area))))

(test graph-type-from-str
  (is (eq :scatter (parse-graph-type "Scatter")))
  (is (eq :line (parse-graph-type "Line")))
  (is (eq :bar (parse-graph-type "Bar")))
  (is (eq :area (parse-graph-type "Area")))
  (is (null (parse-graph-type ""))))

(test axis-defaults-and-conversions
  (let ((axis (make-axis :title "X" :bounds #(0 50) :labels '("0" "25" "50"))))
    (is (string= "X" (line-string (axis-title axis))))
    (is (equal '(0d0 50d0) (axis-bounds axis)))
    (is (equal '("0" "25" "50") (mapcar #'line-string (axis-labels axis))))
    (is (eq :left (axis-labels-alignment axis))))
  (let ((axis (make-axis)))
    (is (null (axis-title axis)))
    (is (null (axis-labels axis)))
    (is (equal '(0d0 0d0) (axis-bounds axis)))
    (is (equalp (style) (axis-style axis))))
  (is (eq :right (axis-labels-alignment (axis-with (make-axis) :labels-alignment :right)))))

(test dataset-defaults-and-conversions
  (let ((dataset (make-dataset :name "data" :data '((0 1) (2 . 3)) :graph-type :line)))
    (is (equalp #(0d0 1d0 2d0 3d0) (dataset-data dataset)))
    (is (= 2 (dataset-point-count dataset)))
    (is (eq :dot (dataset-marker dataset)))
    (is (= 0d0 (dataset-fill-to-y dataset)))
    (is (string= "data" (line-string (dataset-name dataset)))))
  (is (null (dataset-name (make-dataset))))
  (is (string= "" (line-string (dataset-name (make-dataset :name "")))))
  (is (eq :scatter (dataset-graph-type (make-dataset))))
  (let ((dataset (dataset-with (make-dataset :data '((1 2))) :marker :block :fill-to-y 4)))
    (is (equalp #(1d0 2d0) (dataset-data dataset)))
    (is (eq :block (dataset-marker dataset)))
    (is (= 4d0 (dataset-fill-to-y dataset))))
  (signals type-error (make-dataset :graph-type :pie)))

(test legend-position-layout-corners-and-edges
  ;; a 5x3 legend in a 20x10 area at (2, 1)
  (let ((area (rect 2 1 20 10)))
    (do-cases ((position expected)
               (:top-left (rect 2 1 5 3))
               (:top (rect 9 1 5 3))
               (:top-right (rect 17 1 5 3))
               (:left (rect 2 4 5 3))
               (:right (rect 17 4 5 3))
               (:bottom-left (rect 2 8 5 3))
               (:bottom (rect 9 8 5 3))
               (:bottom-right (rect 17 8 5 3)))
      (is (equalp expected (legend-position-layout position area 5 3 0 0))))))

(test legend-position-layout-leaves-room-for-titles
  (let ((area (rect 0 0 20 10)))
    (is (equalp (rect 0 1 5 3) (legend-position-layout :top-left area 5 3 0 4)))
    (is (equalp (rect 15 7 5 3) (legend-position-layout :bottom-right area 5 3 0 0)))
    (is (equalp (rect 15 6 5 3) (legend-position-layout :bottom-right area 5 3 4 0)))
    (is (equalp (rect 15 1 5 3) (legend-position-layout :top-right area 5 3 0 16)))
    (is (equalp (rect 0 3 5 3) (legend-position-layout :left area 5 3 4 4)))
    (is (equalp (rect 0 4 5 3) (legend-position-layout :left area 5 3 0 4)))
    (is (equalp (rect 0 2 5 3) (legend-position-layout :left area 5 3 4 0)))))

(test legend-position-layout-fails-without-room
  (is (null (legend-position-layout :top-left (rect 0 0 20 3) 5 3 0 4)))
  (is (null (legend-position-layout :top-left (rect 0 0 20 4) 5 3 4 4)))
  (is (equalp (rect 0 0 5 3) (legend-position-layout :top-left (rect 0 0 20 3) 5 3 0 0))))

(test chart-can-be-stylized
  (is (equalp *stylized* (chart-style (not-dim (bold (on-white (black (make-chart '())))))))))

;;; Layout

(defun legend-area-of (chart area)
  (tuilisp::chart-layout-legend-area (tuilisp::chart-layout-of chart area)))

(test it-should-hide-the-legend
  (let ((data '((0 5) (1 6) (3 7))))
    (do-cases ((constraints expected)
               ((list (constraint-ratio 1 4) (constraint-ratio 1 4)) (rect 88 0 12 12))
               ((list (constraint-ratio 1 10) (constraint-ratio 1 4)) nil))
      (let* ((datasets (loop for i below 10
                             collect (make-dataset :name (format nil "Dataset #~D" i) :data data)))
             (chart (make-chart datasets :x-axis (make-axis :title "X axis")
                                         :y-axis (make-axis :title "Y axis")
                                         :hidden-legend-constraints constraints)))
        (is (equalp expected (legend-area-of chart (rect 0 0 100 100))))))))

(test datasets-without-name-dont-contribute-to-legend-height
  (let* ((chart (make-chart (list (make-dataset :name "data1") ; must occupy a row in the legend
                                  (make-dataset)               ; must not occupy a row
                                  (make-dataset :name ""))))   ; occupies a row, though it is empty
         (area (legend-area-of chart (rect 0 0 50 25))))
    (is (not (null area)))
    (is (= 4 (rect-height area)))))                            ; 2 for borders, 2 for rows

(test no-legend-if-no-named-datasets
  (let ((chart (make-chart (list (make-dataset) (make-dataset) (make-dataset)))))
    (is (null (legend-area-of chart (rect 0 0 50 25))))))

(test chart-layout-of-an-empty-area
  (is (null (tuilisp::chart-layout-of (make-chart '()) (rect 0 0 0 5))))
  (is (null (tuilisp::chart-layout-of (make-chart '()) (rect 0 0 5 0)))))

(test chart-layout-with-labels-and-titles
  (let* ((chart (make-chart '() :x-axis (make-axis :title "xx" :labels '("a" "b" "c"))
                                :y-axis (make-axis :title "y" :labels '("1" "2"))))
         (layout (tuilisp::chart-layout-of chart (rect 0 0 20 10))))
    (is (= 9 (tuilisp::chart-layout-label-x layout)))
    (is (= 0 (tuilisp::chart-layout-label-y layout)))
    (is (= 8 (tuilisp::chart-layout-axis-x layout)))
    (is (= 1 (tuilisp::chart-layout-axis-y layout)))
    (is (equalp (rect 2 0 18 8) (tuilisp::chart-layout-graph-area layout)))
    (is (equal '(18 . 7) (tuilisp::chart-layout-title-x layout)))
    (is (equal '(2 . 0) (tuilisp::chart-layout-title-y layout)))))

;;; Rendering

(defun render-chart (chart width height)
  (let ((buffer (buffer (rect 0 0 width height))))
    (render chart (buffer-area buffer) buffer)
    buffer))

(defun blank-lines (width height)
  (loop repeat height collect (make-string width :initial-element #\Space)))

(test it-does-not-fail-if-title-is-wider-than-buffer
  (let ((chart (make-chart '() :y-axis (make-axis :title "xxxxxxxxxxxxxxxx")
                               :x-axis (make-axis :title "xxxxxxxxxxxxxxxx"))))
    (assert-buffer= (buffer-from-lines (blank-lines 8 4)) (render-chart chart 8 4))))

(test it-does-not-fail-if-y-axis-has-one-label
  (render-chart (make-chart '() :y-axis (make-axis :bounds '(0 1) :labels '("only"))) 20 5))

(test chart-bar-chart
  (let ((chart (make-chart
                (list (make-dataset :data '((0 0) (2 1) (4 4) (6 8) (8 9) (10 10)) :marker :dot
                                    :graph-type :bar))
                :x-axis (make-axis :bounds '(0 10)) :y-axis (make-axis :bounds '(0 10)))))
    (assert-buffer= (buffer-from-lines
                     (picture "          #" "        # #" "      # # #" "      # # #"
                              "      # # #" "      # # #" "    # # # #" "    # # # #"
                              "    # # # #" "  # # # # #" "# # # # # #"))
                    (render-chart chart 11 11))))

(test chart-overlapping-lines
  (do-cases ((marker symbol) (:dot (u #x2022)) (:braille (u #x28A3)))
    (let* ((chart (make-chart
                   (list (make-dataset :data '((0 0) (5 5)) :marker :block :graph-type :line
                                       :style (style :fg :blue))
                         (make-dataset :data '((0 5) (5 0)) :marker marker :graph-type :line
                                       :style (style :fg :red)))
                   :x-axis (make-axis :bounds '(0 5)) :y-axis (make-axis :bounds '(0 5))))
           (block (u #x2588))
           (expected (lines-buffer (u symbol "   " block) (u " " symbol " " block " ")
                                   (u "  " symbol "  ") (u " " block " " symbol " ")
                                   (u block "   " symbol))))
      (dotimes (i 5)
        ;; the dot or braille tiles have the foreground set to red
        (buffer-set-style expected (rect i i 1 1) (style :fg :red))
        ;; the block tiles have both the foreground and the background set to blue
        (buffer-set-style expected (rect i (- 4 i) 1 1) (style :fg :blue :bg :blue)))
      ;; Where the dot or braille overlaps with the block, the background is blue from the block
      ;; but the foreground is red from the dot or braille. This lets two line plots overlap, so
      ;; long as one of them is a block.
      (buffer-set-style expected (rect 2 2 1 1) (style :fg :red :bg :blue))
      (assert-buffer= expected (render-chart chart 5 5)))))

(test chart-filled-line
  (let ((chart (make-chart
                (list (make-dataset :data '((0 0) (5 5) (10 5)) :marker :dot :fill-to-y 0
                                    :graph-type :area))
                :x-axis (make-axis :bounds '(0 10)) :y-axis (make-axis :bounds '(0 10)))))
    (assert-buffer= (buffer-from-lines
                     (picture "           " "           " "           " "           "
                              "           " "     ######" "    #######" "   ########"
                              "  #########" " ##########" "###########"))
                    (render-chart chart 11 11))))

(test chart-render-in-minimal-buffer
  ;; This should not fail, even if the buffer is too small to render the chart.
  (let ((chart (make-chart (list (make-dataset :data '((0 0) (1 1))))
                           :x-axis (make-axis :bounds '(0 1)) :y-axis (make-axis :bounds '(0 1)))))
    (assert-buffer= (buffer-from-lines (list (u #x2022))) (render-chart chart 1 1))))

(test chart-render-in-zero-size-buffer
  (let ((chart (make-chart (list (make-dataset :data '((0 0) (1 1))))
                           :x-axis (make-axis :bounds '(0 1)) :y-axis (make-axis :bounds '(0 1))))
        (buffer (buffer (rect-zero))))
    (render chart (buffer-area buffer) buffer)))
