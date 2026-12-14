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
