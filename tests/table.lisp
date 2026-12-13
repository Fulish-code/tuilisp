;;;; tests/table.lisp
;;;;
;;;; Ported from ratatui-widgets/src/table.rs. The tests that Rust runs once per rstest case run
;;;; each case here.

(in-package #:tuilisp/tests)

(def-suite table :in tuilisp)
(in-suite table)

(defun row-of (&rest cells)
  (make-table-row cells))

(defun rects= (expected actual)
  (and (= (length expected) (length actual))
       (every #'equalp expected actual)))

(defun r (x y width height)
  (rect x y width height))

(test table-new
  (let* ((rows (list (make-table-row (list (make-table-cell "")))))
         (widths (list (constraint-percentage 100)))
         (table (make-table rows widths)))
    (is (= 1 (length (table-rows table))))
    (is (equal widths (table-widths table)))
    (is (null (table-header table)))
    (is (null (table-footer table)))
    (is (= 1 (table-column-spacing table)))
    (is (null (table-block table)))
    (is (equalp (style) (table-style table)))
    (is (equalp (style) (table-row-highlight-style table)))
    (is (text= (text nil) (table-highlight-symbol table)))
    (is (eq :when-selected (table-highlight-spacing table)))
    (is (eq :start (table-flex table)))))

(test table-default
  (let ((table (make-table '() '())))
    (is (zerop (length (table-rows table))))
    (is (null (table-header table)))
    (is (null (table-footer table)))
    (is (null (table-widths table)))
    (is (= 1 (table-column-spacing table)))
    (is (null (table-block table)))
    (is (equalp (style) (table-style table)))
    (is (equalp (style) (table-row-highlight-style table)))
    (is (text= (text nil) (table-highlight-symbol table)))
    (is (eq :when-selected (table-highlight-spacing table)))
    (is (eq :start (table-flex table)))))

(test table-collect
  (let* ((rows (loop for i below 4
                     collect (loop for j below 4 collect (format nil "~D*~D = ~D" i j (* i j)))))
         (table (make-table rows (make-list 4 :initial-element (constraint-percentage 25)))))
    (is (= 4 (length (table-rows table))))
    (is (equal (make-list 4 :initial-element (constraint-percentage 25)) (table-widths table)))
    (dotimes (i 4)
      (is (every #'text=
                 (loop for j below 4 collect (text (format nil "~D*~D = ~D" i j (* i j))))
                 (map 'list #'table-cell-content (table-row-cells (table-row-at table i))))))))

(test table-widths
  (is (equal (list (constraint-length 100))
             (table-widths (table-with (make-table '() '()) :widths (list (constraint-length 100))))))
  (is (equal (list (constraint-length 100))
             (table-widths (table-with (make-table '() '()) :widths #((:length 100))))))
  (is (equal (list (constraint-length 100)) (table-widths (make-table '() '(100)))))
  (is (equal (list (constraint-length 100))
             (table-widths (make-table '() (mapcar #'constraint-length '(100)))))))

(test table-rows
  (let* ((rows (list (make-table-row (list (make-table-cell "")))))
         (table (table-with (make-table '() '()) :rows rows)))
    (is (= 1 (length (table-rows table))))
    (is (eq (first rows) (table-row-at table 0)))))

(test table-column-spacing
  (is (= 2 (table-column-spacing (table-with (make-table '() '()) :column-spacing 2)))))

(test table-block
  (let* ((block (bordered-block :titles '("Table")))
         (table (table-with (make-table '() '()) :block block)))
    (is (eq block (table-block table)))))

(test table-header-and-footer
  (let* ((header (make-table-row (list (make-table-cell ""))))
         (table (table-with (make-table '() '()) :header header)))
    (is (eq header (table-header table))))
  (let* ((footer (make-table-row (list (make-table-cell ""))))
         (table (table-with (make-table '() '()) :footer footer)))
    (is (eq footer (table-footer table))))
  (is (null (table-header (table-with (make-table '() '() :header '("a")) :header nil)))))

(test table-highlight-styles
  (let ((style (style :fg :red :add-modifier :italic))
        (table (make-table '() '())))
    (is (equalp style (table-row-highlight-style
                       (table-with table :row-highlight-style style))))
    (is (equalp style (table-column-highlight-style
                       (table-with table :column-highlight-style style))))
    (is (equalp style (table-cell-highlight-style
                       (table-with table :cell-highlight-style style))))))

(test table-highlight-symbol-and-spacing
  (is (text= (text ">>") (table-highlight-symbol (make-table '() '() :highlight-symbol ">>"))))
  (is (eq :always (table-highlight-spacing (make-table '() '() :highlight-spacing :always)))))

(test table-invalid-percentages
  (signals error (make-table '() (list (constraint-percentage 110))))
  (signals error (table-with (make-table '() '()) :widths (list (list :percentage 110)))))

(test table-widths-conversions
  (dolist (widths (list (list (constraint-percentage 100))
                        (vector (constraint-percentage 100))))
    (is (equal (list (constraint-percentage 100)) (table-widths (make-table '() widths))))))

(test table-can-be-stylized
  (is (equalp (style :fg :black :bg :white :add-modifier :bold :sub-modifier :crossed-out)
              (table-style (not-crossed-out
                            (bold (on-white (black
                                             (make-table (list (list "")) '((:percentage 100)))))))))))

(test table-column-count
  (do-cases ((header rows footer expected)
             ('() '() '() 0)
             ('("H1" "H2") '() '() 2)
             ('() '(("C1" "C2") ("C1" "C2" "C3")) '() 3)
             ('() '() '("F1" "F2" "F3" "F4") 4)
             ('("H1" "H2" "H3" "H4") '(("C1" "C2") ("C1" "C2" "C3")) '("F1" "F2") 4)
             ('("H1" "H2") '(("C1" "C2") ("C1" "C2" "C3" "C4")) '("F1" "F2") 4)
             ('("H1" "H2") '(("C1" "C2") ("C1" "C2" "C3")) '("F1" "F2" "F3" "F4") 4))
    (let ((table (make-table (mapcar #'make-table-row rows) '()
                             :header (make-table-row header) :footer (make-table-row footer))))
      (is (= expected (table-column-count table))))
    ;; rows that are not made into table rows are counted as well, and the result is kept
    (let ((table (make-table rows '() :header (make-table-row header)
                                      :footer (make-table-row footer))))
      (is (= expected (table-column-count table)))
      (is (= expected (table-column-count table))))))

;;; Column widths

(defun widths-table (widths &rest keys)
  (apply #'make-table '() widths keys))

(test column-widths-length-constraint
  ;; without selection, more than needed width
  (let ((table (widths-table (list (constraint-length 4) (constraint-length 4)))))
    (is (rects= (list (r 0 0 4 1) (r 5 0 4 1)) (table-column-widths table 20 0 0)))
    ;; with selection, more than needed width
    (is (rects= (list (r 3 0 4 1) (r 8 0 4 1)) (table-column-widths table 20 3 0)))
    ;; without selection, less than needed width
    (is (rects= (list (r 0 0 3 1) (r 4 0 3 1)) (table-column-widths table 7 0 0)))
    ;; with selection, less than needed width: column spacing is always prioritized
    (is (rects= (list (r 3 0 2 1) (r 6 0 1 1)) (table-column-widths table 7 3 0)))))

(test column-widths-max-constraint
  (let ((table (widths-table (list (constraint-max 4) (constraint-max 4)))))
    (is (rects= (list (r 0 0 4 1) (r 5 0 4 1)) (table-column-widths table 20 0 0)))
    (is (rects= (list (r 3 0 4 1) (r 8 0 4 1)) (table-column-widths table 20 3 0)))
    (is (rects= (list (r 0 0 3 1) (r 4 0 3 1)) (table-column-widths table 7 0 0)))
    (is (rects= (list (r 3 0 2 1) (r 6 0 1 1)) (table-column-widths table 7 3 0)))))

(test column-widths-min-constraint
  (let ((table (widths-table (list (constraint-min 4) (constraint-min 4)))))
    (is (rects= (list (r 0 0 10 1) (r 11 0 9 1)) (table-column-widths table 20 0 0)))
    (is (rects= (list (r 3 0 8 1) (r 12 0 8 1)) (table-column-widths table 20 3 0)))
    (is (rects= (list (r 0 0 3 1) (r 4 0 3 1)) (table-column-widths table 7 0 0)))
    (is (rects= (list (r 3 0 2 1) (r 6 0 1 1)) (table-column-widths table 7 3 0)))))

(test column-widths-percentage-constraint
  (let ((table (widths-table (list (constraint-percentage 30) (constraint-percentage 30)))))
    (is (rects= (list (r 0 0 6 1) (r 7 0 6 1)) (table-column-widths table 20 0 0)))
    (is (rects= (list (r 3 0 5 1) (r 9 0 5 1)) (table-column-widths table 20 3 0)))
    (is (rects= (list (r 0 0 2 1) (r 3 0 2 1)) (table-column-widths table 7 0 0)))
    (is (rects= (list (r 3 0 1 1) (r 5 0 1 1)) (table-column-widths table 7 3 0)))))

(test column-widths-ratio-constraint
  (let ((table (widths-table (list (constraint-ratio 1 3) (constraint-ratio 1 3)))))
    (is (rects= (list (r 0 0 7 1) (r 8 0 6 1)) (table-column-widths table 20 0 0)))
    (is (rects= (list (r 3 0 6 1) (r 10 0 5 1)) (table-column-widths table 20 3 0)))
    (is (rects= (list (r 0 0 2 1) (r 3 0 3 1)) (table-column-widths table 7 0 0)))
    (is (rects= (list (r 3 0 1 1) (r 5 0 2 1)) (table-column-widths table 7 3 0)))))

(test column-widths-underconstrained-flex
  (let ((widths (list (constraint-min 10) (constraint-min 10) (constraint-min 1))))
    (is (rects= (list (r 0 0 20 1) (r 21 0 20 1) (r 42 0 20 1))
                (table-column-widths (widths-table widths) 62 0 0)))
    (is (rects= (list (r 0 0 10 1) (r 11 0 10 1) (r 22 0 40 1))
                (table-column-widths (widths-table widths :flex :legacy) 62 0 0)))
    (is (rects= (list (r 0 0 20 1) (r 21 0 20 1) (r 42 0 20 1))
                (table-column-widths (widths-table widths :flex :space-between) 62 0 0)))))

(test column-widths-underconstrained-segment-size
  (let ((widths (list (constraint-min 10) (constraint-min 10) (constraint-min 1))))
    (is (rects= (list (r 0 0 20 1) (r 21 0 20 1) (r 42 0 20 1))
                (table-column-widths (widths-table widths) 62 0 0)))
    (is (rects= (list (r 0 0 10 1) (r 11 0 10 1) (r 22 0 40 1))
                (table-column-widths (widths-table widths :flex :legacy) 62 0 0)))))

(test column-widths-no-constraint-with-rows
  (let ((table (make-table (list '("a" "b") '("c" "d" "e")) '()
                           ;; rows should get precedence over header
                           :header '("f" "g") :footer '("h" "i") :column-spacing 0)))
    (is (rects= (list (r 0 0 10 1) (r 10 0 10 1) (r 20 0 10 1))
                (table-column-widths table 30 0 3)))))

(test column-widths-no-constraint-with-header
  (let ((table (make-table '() '() :header '("f" "g") :column-spacing 0)))
    (is (rects= (list (r 0 0 5 1) (r 5 0 5 1)) (table-column-widths table 10 0 2)))))

(test column-widths-no-constraint-with-footer
  (let ((table (make-table '() '() :footer '("h" "i") :column-spacing 0)))
    (is (rects= (list (r 0 0 5 1) (r 5 0 5 1)) (table-column-widths table 10 0 2)))))

;;; Cell areas

(test cell-area-with-no-more-columns
  (is (null (table-cell-area '() 1 1)))
  (is (null (table-cell-area '() 2 1))))

(test cell-area-width-with-single-column-spacing
  (flet ((column () (r 3 0 2 1)))
    (do-cases ((count column-span expected)
               (3 2 5) (2 2 5) (2 1 2) (2 3 5) (1 1 2) (1 2 2) (4 3 8) (3 3 8))
      (let ((area (table-cell-area (loop repeat count collect (column)) column-span 1)))
        (is (not (null area)))
        (is (= expected (rect-width area)))))))

(test cell-area-width-with-two-column-spacing
  (flet ((column () (r 3 0 2 1)))
    (do-cases ((count column-span expected)
               (3 3 10) (1 3 2))
      (let ((area (table-cell-area (loop repeat count collect (column)) column-span 2)))
        (is (not (null area)))
        (is (= expected (rect-width area)))))))

(test cell-area-consumes-the-columns-it-takes
  (let ((columns (list (r 0 0 5 1) (r 6 0 5 1) (r 12 0 5 1))))
    (multiple-value-bind (area left) (table-cell-area columns 2 1)
      (is (equalp (r 0 0 11 1) area))
      (is (rects= (list (r 12 0 5 1)) left)))
    (multiple-value-bind (area left) (table-cell-area columns 0 1)
      (is (null area))
      (is (eq columns left)))))

;;; Visible rows

(defun numbered-table (count &rest keys)
  (apply #'make-table (loop for i below count collect (list (princ-to-string i)))
         (list (constraint-length 4)) keys))

(test visible-rows-from-the-offset
  (let ((table (numbered-table 100)))
    (do-cases ((offset selected height start end)
               (0 nil 5 0 5)
               (50 nil 5 50 55)
               (50 nil 0 50 50)
               (50 20 5 20 25)
               (50 49 5 49 54)
               (50 54 5 50 55)
               (50 55 5 51 56)
               (50 80 5 76 81)
               (50 99 5 95 100)
               (98 nil 5 98 100)
               (500 nil 5 99 100))
      (multiple-value-bind (first last)
          (table-visible-rows table (make-table-state :offset offset :selected selected) height)
        (is (= start first) "offset ~S selected ~S" offset selected)
        (is (= end last) "offset ~S selected ~S" offset selected)))))

(test visible-rows-with-margins-and-heights
  (let ((table (make-table (list (make-table-row '("a") :height 2 :bottom-margin 1)
                                 (make-table-row '("b") :height 2)
                                 (make-table-row '("c"))
                                 (make-table-row '("d")))
                           '())))
    (multiple-value-bind (first last) (table-visible-rows table (make-table-state) 5)
      (is (= 0 first))
      (is (= 2 last)))
    (multiple-value-bind (first last) (table-visible-rows table (make-table-state :selected 3) 5)
      (is (= 1 first))
      (is (= 4 last)))
    (multiple-value-bind (first last) (table-visible-rows table (make-table-state) 1)
      (is (= 0 first))
      (is (= 1 last)))))

(defun reference-visible-rows (heights margins offset selected area-height)
  "A literal port of Ratatui's Table::visible_rows, with the heights and the heights with
margins of the rows in two vectors."
  (let* ((count (length heights))
         (last-row (max 0 (1- count)))
         (start (min offset last-row)))
    (when selected (setf start (min start selected)))
    (let ((end start)
          (height 0))
      (loop for index from start below count
            do (when (> (+ height (aref heights index)) area-height)
                 (return))
               (incf height (aref margins index))
               (incf end))
      (when selected
        (let ((selected (min selected last-row)))
          (loop while (>= selected end)
                do (incf height (aref margins end))
                   (incf end)
                   (loop while (> height area-height)
                         do (decf height (aref margins start))
                            (incf start)))))
      (when (and (< height area-height) (< end count))
        (incf end))
      (list start end))))

(test visible-rows-agree-with-the-row-by-row-algorithm
  (let ((next (make-pseudo-random 777)))
    (dotimes (i 3000)
      (let* ((count (1+ (funcall next 12)))
             (heights (coerce (loop repeat count collect (funcall next 4)) 'vector))
             (tops (coerce (loop repeat count collect (funcall next 2)) 'vector))
             (bottoms (coerce (loop repeat count collect (funcall next 2)) 'vector))
             (margins (map 'vector #'+ heights tops bottoms))
             (selected (if (zerop (funcall next 4)) nil (funcall next (+ count 3))))
             (offset (funcall next (+ count 3)))
             (area-height (funcall next 9))
             (table (make-table (loop for i below count
                                      collect (make-table-row '("x") :height (aref heights i)
                                                                     :top-margin (aref tops i)
                                                                     :bottom-margin (aref bottoms i)))
                                '())))
        (is (equal (reference-visible-rows heights margins offset selected area-height)
                   (multiple-value-list
                    (table-visible-rows table (make-table-state :offset offset :selected selected)
                                        area-height)))
            "heights ~S margins ~S selected ~S offset ~S area-height ~S"
            heights margins selected offset area-height)))))
