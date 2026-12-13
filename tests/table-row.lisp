;;;; tests/table-row.lisp
;;;;
;;;; Ported from ratatui-widgets/src/table/cell.rs and table/row.rs.

(in-package #:tuilisp/tests)

(def-suite table-row :in tuilisp)
(in-suite table-row)

;;; cell.rs

(test table-cell-new
  (let ((cell (make-table-cell "")))
    (is (text= (text "") (table-cell-content cell)))
    (is (= 1 (table-cell-column-span cell)))
    (is (equalp (style) (table-cell-style cell)))))

(test table-cell-content
  (let ((cell (table-cell-with (make-table-cell "x") :content "")))
    (is (text= (text "") (table-cell-content cell)))))

(test table-cell-column-span
  (is (= 3 (table-cell-column-span (make-table-cell "" :column-span 3))))
  (is (= 0 (table-cell-column-span (table-cell-with (make-table-cell "") :column-span 0)))))

(test table-cell-style
  (let* ((style (style :fg :red :add-modifier :italic))
         (cell (make-table-cell "" :style style)))
    (is (equalp style (table-cell-style cell)))))

(test table-cell-from-designators
  (let ((cell (ensure-table-cell (span "x" (style :fg :blue)))))
    (is (text= (text (span "x" (style :fg :blue))) (table-cell-content cell))))
  (let ((cell (make-table-cell "a")))
    (is (eq cell (ensure-table-cell cell)))))

(test table-cell-can-be-stylized
  (is (equalp (style :fg :black :bg :white :add-modifier :bold :sub-modifier :dim)
              (table-cell-style (not-dim (bold (on-white (black (ensure-table-cell ""))))))))
  (is (equalp (style :fg :red) (style-of (red (make-table-cell ""))))))

;;; row.rs

(test table-row-new
  (let ((row (make-table-row (list "")))
        (cells (list (make-table-cell ""))))
    (is (= 1 (length (table-row-cells row))))
    (is (text= (table-cell-content (first cells))
               (table-cell-content (svref (table-row-cells row) 0))))
    (is (= 1 (table-row-height row)))
    (is (= 0 (table-row-top-margin row)))
    (is (= 0 (table-row-bottom-margin row)))))

(test table-row-collect-and-vectors
  (let ((from-vector (make-table-row (vector "a" "b")))
        (from-list (make-table-row (list "a" "b"))))
    (is (= 2 (length (table-row-cells from-vector))))
    (is (every #'text= (map 'list #'table-cell-content (table-row-cells from-vector))
               (map 'list #'table-cell-content (table-row-cells from-list))))
    (is (eq from-list (ensure-table-row from-list)))
    (is (= 2 (length (table-row-cells (ensure-table-row '("x" "y"))))))))

(test table-row-cells
  (let ((row (table-row-with (make-table-row '()) :cells (list (make-table-cell "")))))
    (is (= 1 (length (table-row-cells row))))))

(test table-row-height
  (is (= 2 (table-row-height (table-row-with (make-table-row '()) :height 2)))))

(test table-row-margins
  (is (= 1 (table-row-top-margin (make-table-row '() :top-margin 1))))
  (is (= 1 (table-row-bottom-margin (make-table-row '() :bottom-margin 1))))
  (is (= 5 (table-row-height-with-margin (make-table-row '() :height 2 :top-margin 1
                                                             :bottom-margin 2))))
  (is (= 65535 (table-row-height-with-margin (make-table-row '() :height 65535 :top-margin 1)))))

(test table-row-style
  (let* ((style (style :fg :red :add-modifier :italic))
         (row (make-table-row '() :style style)))
    (is (equalp style (table-row-style row)))))

(test table-row-stylize
  (is (equalp (style :fg :black :bg :white :add-modifier :bold :sub-modifier :italic)
              (table-row-style (not-italic (bold (on-white (black (make-table-row (list "")))))))))
  (is (equalp (style :bg :red)
              (style-of (table-row-with (make-table-row '()) :style (style :bg :red))))))
