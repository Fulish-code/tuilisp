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

;;; Rendering

(defun table-buffer (table width height)
  (widget-buffer table width height))

(defun two-rows ()
  (list '("Cell1" "Cell2") '("Cell3" "Cell4")))

(defun lengths (count width)
  (make-list count :initial-element (constraint-length width)))

(test table-state-with-an-empty-table
  (let ((state (make-table-state))
        (buffer (buffer (rect 0 0 10 10))))
    (table-state-select-first state)
    (render-stateful (make-table '() (list (constraint-percentage 100)))
                     (buffer-area buffer) buffer state)
    (is (null (table-state-selected state)))
    (is (null (table-state-selected-column state)))))

(test table-state-with-a-single-item
  (let* ((buffer (buffer (rect 0 0 10 10)))
         (table (make-table '(("Item 1")) (list (constraint-percentage 100))))
         (state (make-table-state)))
    (flet ((check (move selected selected-column)
             (funcall move state)
             (render-stateful table (buffer-area buffer) buffer state)
             (is (eql selected (table-state-selected state)))
             (is (eql selected-column (table-state-selected-column state)))))
      (table-state-select-first state)
      (render-stateful table (buffer-area buffer) buffer state)
      (is (eql 0 (table-state-selected state)))
      (check #'table-state-select-last 0 nil)
      (check #'table-state-select-previous 0 nil)
      (check #'table-state-select-next 0 nil))
    (let ((state (make-table-state)))
      (flet ((check (move)
               (funcall move state)
               (render-stateful table (buffer-area buffer) buffer state)
               (is (eql 0 (table-state-selected-column state)))
               (is (null (table-state-selected state)))))
        (check #'table-state-select-first-column)
        (check #'table-state-select-last-column)
        (check #'table-state-select-previous-column)
        (check #'table-state-select-next-column)))))

(test table-render-empty-area
  (let ((buffer (buffer (rect 0 0 15 3))))
    (render (make-table (list '("Cell1" "Cell2")) (lengths 2 5)) (rect 0 0 0 0) buffer)
    (assert-buffer= (buffer (rect 0 0 15 3)) buffer)))

(test table-render-default
  (let ((buffer (buffer (rect 0 0 15 3))))
    (render (make-table '() '()) (rect 0 0 15 3) buffer)
    (assert-buffer= (buffer (rect 0 0 15 3)) buffer)))

(test table-render-with-block
  (let ((table (make-table (two-rows) (lengths 2 5) :block (bordered-block :titles '("Block")))))
    (assert-buffer= (lines-buffer (u #x250C "Block" (rep #x2500 8) #x2510)
                                  (u #x2502 "Cell1 Cell2  " #x2502)
                                  (u #x2514 (rep #x2500 13) #x2518))
                    (table-buffer table 15 3))))

(defun colspan-row (&rest cells)
  "A row of cells (CONTENT SPAN)."
  (make-table-row (mapcar (lambda (cell) (make-table-cell (first cell) :column-span (second cell)))
                          cells)))

(test table-colspans-two-columns
  (do-cases ((width column-width rows expected)
             (15 5 (list (colspan-row '("Cell1" 1) '("Cell2" 1)) (colspan-row '("Cell3" 1) '("Cell4" 1)))
                 '("Cell1 Cell2    " "Cell3 Cell4    "))
             (15 5 (list (colspan-row '("Cell1" 0) '("Cell2" 1)) (colspan-row '("Cell3" 1) '("Cell4" 1)))
                 '("Cell2          " "Cell3 Cell4    "))
             (15 5 (list (colspan-row '("Cell1" 2) '("Cell2" 1)) (colspan-row '("Cell3" 1) '("Cell4" 1)))
                 '("Cell1          " "Cell3 Cell4    ")))
    (assert-buffer= (buffer-from-lines expected)
                    (table-buffer (make-table rows (lengths 2 column-width)) width 2))))

(test table-colspans-three-columns
  (do-cases ((width column-width rows expected)
             (17 5 (list (colspan-row '("Cell1" 2) '("Cell2" 1))
                         (colspan-row '("Cell3" 1) '("Cell4" 1) '("Cell5" 1)))
                 '("Cell1       Cell2" "Cell3 Cell4 Cell5"))
             (17 5 (list (colspan-row '("Cell1" 1) '("Cell2" 2) '("Cell3" 1))
                         (colspan-row '("Cell4" 1) '("Cell5" 1) '("Cell6" 1)))
                 '("Cell1 Cell2      " "Cell4 Cell5 Cell6"))
             (15 5 (list (colspan-row '("11111111111111111111" 2) '("22222222222222222222" 1))
                         (colspan-row '("33333333333333333333" 1) '("44444444444444444444" 2)
                                      '("55555555555555555555" 1)))
                 '("1111111111 2222" "3333 4444444444")))
    (assert-buffer= (buffer-from-lines expected)
                    (table-buffer (make-table rows (lengths 3 column-width)) width 2))))

(test table-render-with-header
  (let ((table (make-table (two-rows) (lengths 2 5) :header '("Head1" "Head2"))))
    (assert-buffer= (lines-buffer "Head1 Head2    " "Cell1 Cell2    " "Cell3 Cell4    ")
                    (table-buffer table 15 3))))

(test table-render-with-footer
  (let ((table (make-table (two-rows) (lengths 2 5) :footer '("Foot1" "Foot2"))))
    (assert-buffer= (lines-buffer "Cell1 Cell2    " "Cell3 Cell4    " "Foot1 Foot2    ")
                    (table-buffer table 15 3))))

(test table-render-with-header-and-footer
  (let ((table (make-table (list '("Cell1" "Cell2")) (lengths 2 5)
                           :header '("Head1" "Head2") :footer '("Foot1" "Foot2"))))
    (assert-buffer= (lines-buffer "Head1 Head2    " "Cell1 Cell2    " "Foot1 Foot2    ")
                    (table-buffer table 15 3))))

(test table-render-with-header-margin
  (let ((table (make-table (two-rows) (lengths 2 5)
                           :header (make-table-row '("Head1" "Head2") :bottom-margin 1))))
    (assert-buffer= (lines-buffer "Head1 Head2    " "               " "Cell1 Cell2    ")
                    (table-buffer table 15 3))))

(test table-render-with-footer-margin
  (let ((table (make-table (list '("Cell1" "Cell2")) (lengths 2 5)
                           :footer (make-table-row '("Foot1" "Foot2") :top-margin 1))))
    (assert-buffer= (lines-buffer "Cell1 Cell2    " "               " "Foot1 Foot2    ")
                    (table-buffer table 15 3))))

(test table-render-with-row-margin
  (let ((table (make-table (list (make-table-row '("Cell1" "Cell2") :bottom-margin 1)
                                 '("Cell3" "Cell4"))
                           (lengths 2 5))))
    (assert-buffer= (lines-buffer "Cell1 Cell2    " "               " "Cell3 Cell4    ")
                    (table-buffer table 15 3))))

(test table-render-with-tall-row
  (let ((table (make-table (list '("Cell1" "Cell2")
                                 (make-table-row (list (format nil "Cell3-Line1~%Cell3-Line2~%Cell3-Line3")
                                                       (format nil "Cell4-Line1~%Cell4-Line2~%Cell4-Line3"))
                                                 :height 3))
                           (lengths 2 11))))
    (assert-buffer= (lines-buffer "Cell1       Cell2      " "Cell3-Line1 Cell4-Line1"
                                  "Cell3-Line2 Cell4-Line2")
                    (table-buffer table 23 3))))

(test table-render-with-alignment
  (let ((table (make-table (list (list (line "Left" :alignment :left))
                                 (list (line "Center" :alignment :center))
                                 (list (line "Right" :alignment :right)))
                           (list (constraint-percentage 100)))))
    (assert-buffer= (lines-buffer "Left      " "  Center  " "     Right")
                    (table-buffer table 10 3))))

(test table-render-with-overflow-does-not-panic
  (let ((table (make-table '() (list (constraint-min 20))
                           :header (list (line "" :alignment :right))
                           :footer (list (line "" :alignment :right)))))
    (table-buffer table 20 3)))

(test table-render-with-selected-column-and-incorrect-width-count-does-not-panic
  (let ((table (make-table (list '("Row1" "Row2" "Row3")) (lengths 1 10)))
        (buffer (buffer (rect 0 0 20 3))))
    (render-stateful table (rect 0 0 20 3) buffer (make-table-state :selected-column 2))))

(test table-render-with-selected
  (let ((table (make-table (two-rows) (lengths 2 5) :row-highlight-style (style :fg :red)
                                                    :highlight-symbol ">>"))
        (state (make-table-state :selected 0)))
    (assert-buffer= (buffer-from-lines (list (red ">>Cell1 Cell2  ") "  Cell3 Cell4  "
                                             "               "))
                    (stateful-buffer table state 15 3))))

(test table-render-with-selected-column
  (let ((table (make-table (two-rows) (lengths 2 5) :column-highlight-style (style :fg :blue)
                                                    :highlight-symbol ">>"))
        (state (make-table-state :selected-column 1)))
    (assert-buffer= (lines-buffer (line (list "Cell1" " " (blue "Cell2") "    "))
                                  (line (list "Cell3" " " (blue "Cell4") "    "))
                                  (line (list "      " (blue "     ") "    ")))
                    (stateful-buffer table state 15 3))))

(defun nine-cells ()
  (list '("Cell1" "Cell2" "Cell3") '("Cell4" "Cell5" "Cell6") '("Cell7" "Cell8" "Cell9")))

(test table-render-with-selected-cell
  (let ((table (make-table (nine-cells) (lengths 3 5) :highlight-symbol ">>"
                                                      :cell-highlight-style (style :fg :green)))
        (state (make-table-state :selected 1 :selected-column 2)))
    (assert-buffer= (lines-buffer (line (list "  Cell1 " "Cell2 " "Cell3"))
                                  (line (list ">>Cell4 Cell5 " (green "Cell6") " "))
                                  (line (list "  Cell7 " "Cell8 " "Cell9"))
                                  (line (list "                    ")))
                    (stateful-buffer table state 20 4))))

(test table-render-with-selected-row-and-column
  (let ((table (make-table (nine-cells) (lengths 3 5) :highlight-symbol ">>"
                                                      :row-highlight-style (style :fg :red)
                                                      :column-highlight-style (style :fg :blue)))
        (state (make-table-state :selected 1 :selected-column 2)))
    (assert-buffer= (lines-buffer (line (list "  Cell1 " "Cell2 " (blue "Cell3")))
                                  (line (list (red ">>Cell4 Cell5 ") (blue "Cell6") (red " ")))
                                  (line (list "  Cell7 " "Cell8 " (blue "Cell9")))
                                  (line (list "              " (blue "     ") " ")))
                    (stateful-buffer table state 20 4))))

(test table-render-with-selected-row-and-column-and-cell
  (let ((table (make-table (nine-cells) (lengths 3 5) :highlight-symbol ">>"
                                                      :row-highlight-style (style :fg :red)
                                                      :column-highlight-style (style :fg :blue)
                                                      :cell-highlight-style (style :fg :green)))
        (state (make-table-state :selected 1 :selected-column 2)))
    (assert-buffer= (lines-buffer (line (list "  Cell1 " "Cell2 " (blue "Cell3")))
                                  (line (list (red ">>Cell4 Cell5 ") (green "Cell6") (red " ")))
                                  (line (list "  Cell7 " "Cell8 " (blue "Cell9")))
                                  (line (list "              " (blue "     ") " ")))
                    (stateful-buffer table state 20 4))))

(test table-render-with-selection-and-offset
  (do-cases ((selected-row expected-offset expected-items)
             (nil 50 '("50" "51" "52" "53" "54"))
             (20 20 '("20" "21" "22" "23" "24"))
             (49 49 '("49" "50" "51" "52" "53"))
             (50 50 '("50" "51" "52" "53" "54"))
             (54 50 '("50" "51" "52" "53" "54"))
             (55 51 '("51" "52" "53" "54" "55"))
             (80 76 '("76" "77" "78" "79" "80")))
    ;; render 100 rows offset at 50, with a selected row
    (let* ((table (make-table (loop for i below 100 collect (list (princ-to-string i)))
                              (lengths 1 2)))
           (buffer (buffer (rect 0 0 2 5)))
           (state (make-table-state :offset 50 :selected selected-row)))
      (render-stateful table (rect 0 0 5 5) buffer state)
      (assert-buffer= (buffer-from-lines expected-items) buffer)
      (is (= expected-offset (table-state-offset state))))))

(defun selection-case (highlight-spacing columns spacing selection expected &rest keys)
  "Render a table with one row, ABCDE and 12345, and the highlight symbol >>>."
  (let ((table (apply #'make-table (list '("ABCDE" "12345")) '()
                      :highlight-spacing highlight-spacing :highlight-symbol ">>>"
                      :column-spacing spacing keys)))
    (assert-buffer= (buffer-from-lines expected)
                    (stateful-buffer table (make-table-state :selected selection) columns 3))))

(test table-excess-area-highlight-symbol-and-column-spacing-allocation
  ;; no highlight symbol rendered ever
  (selection-case :never 15 0 nil '("ABCDE  12345   " "               " "               "))
  ;; as a reference, this is what happens when the widths are given
  (assert-buffer= (lines-buffer "ABCDE12345     " "               " "               ")
                  (table-buffer (make-table (list '("ABCDE" "12345")) '(5 5) :column-spacing 0) 15 3))
  (selection-case :never 15 0 0 '("ABCDE  12345   " "               " "               "))
  ;; no symbol because no selection is made
  (selection-case :when-selected 15 0 nil '("ABCDE  12345   " "               " "               "))
  ;; the symbol, because a selection is made
  (selection-case :when-selected 15 0 0 '(">>>ABCDE 12345 " "               " "               "))
  ;; the symbol always rendered, even if no selection is made
  (selection-case :always 15 0 nil '("   ABCDE 12345 " "               " "               "))
  (selection-case :always 15 0 0 '(">>>ABCDE 12345 " "               " "               ")))

(test table-insufficient-area-highlight-symbol-and-column-spacing-allocation
  ;; column spacing is prioritized over every other constraint
  (selection-case :never 10 1 nil '("ABCDE 1234" "          " "          "))
  (selection-case :when-selected 10 1 nil '("ABCDE 1234" "          " "          "))
  ;; space for the highlight symbol is always allocated before the columns
  (selection-case :always 10 1 nil '("   ABC 123" "          " "          "))
  (selection-case :always 9 1 nil '("   ABC 12" "         " "         "))
  (selection-case :always 8 1 nil '("   AB 12" "        " "        "))
  (selection-case :always 7 1 nil '("   AB 1" "       " "       "))
  (assert-buffer= (lines-buffer "   ABCDE 1" "          " "          ")
                  (table-buffer (make-table (list '("ABCDE" "12345")) '()
                                            :highlight-spacing :always :flex :legacy
                                            :highlight-symbol ">>>" :column-spacing 1)
                                10 3))
  (assert-buffer= (lines-buffer "   ABC 123" "          " "          ")
                  (table-buffer (make-table (list '("ABCDE" "12345")) '()
                                            :highlight-spacing :always :flex :start
                                            :highlight-symbol ">>>" :column-spacing 1)
                                10 3))
  (selection-case :never 10 1 0 '("ABCDE 1234" "          " "          "))
  (selection-case :when-selected 10 1 0 '(">>>ABC 123" "          " "          "))
  (selection-case :always 10 1 0 '(">>>ABC 123" "          " "          ")))

(test table-insufficient-area-highlight-symbol-allocation-with-no-column-spacing
  (selection-case :never 10 0 nil '("ABCDE12345" "          " "          "))
  (selection-case :when-selected 10 0 nil '("ABCDE12345" "          " "          "))
  ;; the highlight symbol is prioritized over all constraints, even fixed lengths
  (selection-case :always 10 0 nil '("   ABCD123" "          " "          "))
  (selection-case :never 10 0 0 '("ABCDE12345" "          " "          "))
  (selection-case :when-selected 10 0 0 '(">>>ABCD123" "          " "          "))
  (selection-case :always 10 0 0 '(">>>ABCD123" "          " "          ")))

(test table-render-in-minimal-buffer
  (let* ((buffer (buffer (rect 0 0 1 1)))
         (table (make-table (list '("Cell1" "Cell2" "Cell3") '("Cell4" "Cell5" "Cell6")) (lengths 3 10)
                            :header '("Header1" "Header2" "Header3")
                            :footer '("Footer1" "Footer2" "Footer3"))))
    ;; this does not fail, even if the buffer is too small to render the table
    (render table (buffer-area buffer) buffer)
    (assert-buffer= (lines-buffer " ") buffer)))

(test table-render-in-zero-size-buffer
  (let* ((buffer (buffer (rect-zero)))
         (table (make-table (list '("Cell1" "Cell2" "Cell3") '("Cell4" "Cell5" "Cell6")) (lengths 3 10)
                            :header '("Header1" "Header2" "Header3")
                            :footer '("Footer1" "Footer2" "Footer3"))))
    (render table (buffer-area buffer) buffer)
    (is (rect-empty-p (buffer-area buffer)))))

(test table-with-selection-and-column-spans
  (flet ((cells ()
           (list (make-table-cell "ABCDEFGHIJK" :column-span 2)
                 (make-table-cell "12345678901")
                 (make-table-cell "XYZXYZXYZXY"))))
    (do-cases ((highlight-spacing selection expected)
               (:always nil '("   ABCDEFGH 123" "               " "               "))
               (:always 0 '(">>>ABCDEFGH 123" "               " "               "))
               (:when-selected nil '("ABCDEFGHIJ 1234" "               " "               "))
               (:when-selected 0 '(">>>ABCDEFGH 123" "               " "               ")))
      (let ((table (make-table (list (make-table-row (cells))) '()
                               :highlight-spacing highlight-spacing :highlight-symbol ">>>"
                               :column-spacing 1)))
        (assert-buffer= (buffer-from-lines expected)
                        (stateful-buffer table (make-table-state :selected selection) 15 3))))))

;;; Things Ratatui does not test

(defun buffer-line-string (buffer y)
  "The symbols of the row Y of BUFFER as a string."
  (with-output-to-string (stream)
    (loop for x from (rect-left (buffer-area buffer)) below (rect-right (buffer-area buffer))
          do (write-string (cell-symbol (buffer-ref buffer x y)) stream))))

(test table-only-makes-the-rows-near-the-visible-ones
  ;; The rows that are not near the offset or the selection are not made into rows (their cells
  ;; would signal an error), so rendering a table of 100000 rows costs as much as one of 10.
  (let ((rows (make-array 100000 :initial-element '(:poison :poison))))
    (loop for i in '(0 1 2 3 4 99996 99997 99998 99999)
          do (setf (svref rows i) (list (format nil "r~D" i) "x")))
    (let ((table (make-table rows (lengths 2 6))))
      (is (= 2 (table-column-count table)))
      ;; select-last, with the state not yet corrected
      (let ((state (make-table-state)))
        (table-state-select-last state)
        (let ((buffer (stateful-buffer table state 14 3)))
          (is (= 99997 (table-state-offset state)))
          (is (= 99999 (table-state-selected state)))
          (is (string= "r99997 x" (string-right-trim " " (buffer-line-string buffer 0))))
          (is (string= "r99999 x" (string-right-trim " " (buffer-line-string buffer 2))))))
      ;; the first rows
      (let ((buffer (table-buffer table 14 3)))
        (is (string= "r0     x" (string-right-trim " " (buffer-line-string buffer 0))))
        (is (string= "r2     x" (string-right-trim " " (buffer-line-string buffer 2))))))))

(test table-with-a-selection-past-the-end-is-brought-back
  (let ((table (make-table '(("a") ("b") ("c")) (lengths 1 3)))
        (state (make-table-state :selected 10 :offset 10 :selected-column 5)))
    (stateful-buffer table state 3 2)
    (is (= 2 (table-state-selected state)))
    (is (= 0 (table-state-selected-column state)))
    (is (= 2 (table-state-offset state)))))
