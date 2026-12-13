;;;; src/table.lisp
;;;;
;;;; The table widget: rows of cells in columns, with an optional header and footer, in which a
;;;; row, a column or a cell can be selected. Port of ratatui-widgets/src/table.rs.
;;;;
;;;; A table is immutable (TABLE-WITH returns a changed copy); the selection and the scrolling are
;;;; kept in a TABLE-STATE. The column widths come from constraints (see CONSTRAINT-LENGTH and the
;;;; other constraints) and are solved with the layout of the library, so FLEX applies to them.
;;;;
;;;; The rows are kept in a vector as they were given: they are made into TABLE-ROWs (and their
;;;; cells into texts) only when they are drawn, and the table only measures the rows around the
;;;; visible ones, so rendering a table of 100000 rows costs as much as the visible rows. The
;;;; number of columns (the largest number of cells in a row) is found once, the first time it is
;;;; needed, and kept in the table.

(in-package #:tuilisp)

(defstruct (table (:constructor %make-table (rows widths header footer column-spacing block style
                                             row-highlight-style column-highlight-style
                                             cell-highlight-style highlight-symbol
                                             highlight-spacing flex))
                  (:copier nil)
                  (:predicate table-p))
  "A table: rows (a simple vector whose elements are table rows or their designators), a list
of width constraints for the columns, an optional header and footer row, the spacing between the
columns, a block, a style and the styles and symbol that show the selection. Ratatui's Table."
  (rows #() :type simple-vector :read-only t)
  (widths '() :type list :read-only t)
  (header nil :type (or null table-row) :read-only t)
  (footer nil :type (or null table-row) :read-only t)
  (column-spacing 1 :type u16 :read-only t)
  (block nil :read-only t)
  (style (style) :type style :read-only t)
  (row-highlight-style (style) :type style :read-only t)
  (column-highlight-style (style) :type style :read-only t)
  (cell-highlight-style (style) :type style :read-only t)
  (highlight-symbol (text nil) :type text :read-only t)
  (highlight-spacing :when-selected :type highlight-spacing :read-only t)
  (flex :start :type flex :read-only t)
  ;; the number of columns, found the first time it is needed
  (cached-column-count nil :type (or null usize)))

(defun ensure-widths (widths)
  "The list of constraints for the width designators WIDTHS (a list or a vector); signals an
error for a percentage over 100. Ratatui's ensure_percentages_less_than_100."
  (let ((constraints (map 'list #'ensure-constraint widths)))
    (dolist (constraint constraints constraints)
      (when (and (eq (constraint-kind constraint) :percentage) (> (second constraint) 100))
        (error "Percentages should be between 0 and 100 inclusively.")))))

(defun make-table (rows widths &key header footer (column-spacing 1) block style
                                 row-highlight-style column-highlight-style
                                 cell-highlight-style highlight-symbol
                                 (highlight-spacing :when-selected) (flex :start))
  "A table of ROWS, a vector or a list of table rows or of row designators (see
ENSURE-TABLE-ROW), with the columns WIDTHS, a list of constraints (an integer N means
(CONSTRAINT-LENGTH N); with no widths the columns share the width equally).

HEADER and FOOTER are rows shown above and below the others, COLUMN-SPACING the number of
columns between the columns of cells and BLOCK a block that goes around the table. STYLE is a
style designator for the whole area. The selected row, column and cell are shown with
ROW-HIGHLIGHT-STYLE, COLUMN-HIGHLIGHT-STYLE and CELL-HIGHLIGHT-STYLE (style designators), and the
selected row also with HIGHLIGHT-SYMBOL (a text designator) to its left; HIGHLIGHT-SPACING says
when the rows leave room for it. FLEX says where the extra width of the columns goes (see FLEX).
Ratatui's Table::new with its builder methods."
  (check-type column-spacing u16)
  (check-type highlight-spacing highlight-spacing)
  (check-type flex flex)
  (check-type block (or null block-widget))
  (%make-table (if (simple-vector-p rows) rows (coerce rows 'simple-vector))
               (ensure-widths widths) (and header (ensure-table-row header))
               (and footer (ensure-table-row footer)) column-spacing block (ensure-style style)
               (ensure-style row-highlight-style) (ensure-style column-highlight-style)
               (ensure-style cell-highlight-style) (ensure-text highlight-symbol)
               highlight-spacing flex))

(defun table-with (table &key (rows (table-rows table)) (widths (table-widths table))
                           (header (table-header table)) (footer (table-footer table))
                           (column-spacing (table-column-spacing table))
                           (block (table-block table)) (style (table-style table))
                           (row-highlight-style (table-row-highlight-style table))
                           (column-highlight-style (table-column-highlight-style table))
                           (cell-highlight-style (table-cell-highlight-style table))
                           (highlight-symbol (table-highlight-symbol table))
                           (highlight-spacing (table-highlight-spacing table))
                           (flex (table-flex table)))
  "TABLE with some of its parts replaced. The keywords are those of MAKE-TABLE, and a part that
is not given stays as it is (give NIL to remove the header, the footer or the block)."
  (make-table rows widths :header header :footer footer :column-spacing column-spacing
                          :block block :style style :row-highlight-style row-highlight-style
                          :column-highlight-style column-highlight-style
                          :cell-highlight-style cell-highlight-style
                          :highlight-symbol highlight-symbol
                          :highlight-spacing highlight-spacing :flex flex))

(defmethod style-of ((table table)) (table-style table))

(defmethod restyle ((table table) style)
  (table-with table :style style))

(defmethod print-object ((table table) stream)
  (with-debug-output (table stream)
    (format stream "~D rows" (length (table-rows table)))))

;;; Rows and columns

(defun table-row-at (table index)
  "The row number INDEX of TABLE, made into a table row."
  (ensure-table-row (svref (table-rows table) index)))

(defun row-designator-cell-count (row)
  "The number of cells of ROW, a table row or a row designator, which is not changed."
  (if (table-row-p row)
      (length (table-row-cells row))
      (length row)))

(defun table-column-count (table)
  "The number of columns of TABLE: the largest number of cells in a row, including the header
and the footer. It is computed the first time and kept. Ratatui's Table::column_count."
  (or (table-cached-column-count table)
      (setf (table-cached-column-count table)
            (max (reduce #'max (table-rows table) :key #'row-designator-cell-count
                                                   :initial-value 0)
                 (if (table-footer table) (row-designator-cell-count (table-footer table)) 0)
                 (if (table-header table) (row-designator-cell-count (table-header table)) 0)))))

(defun table-selection-width (table state)
  "The width reserved for the highlight symbol of TABLE when STATE is the state. Ratatui's
Table::selection_width."
  (if (highlight-spacing-should-add-p (table-highlight-spacing table) (table-state-selected state))
      (min +u16-max+ (text-width (table-highlight-symbol table)))
      0))

(defun table-column-widths (table max-width selection-width column-count)
  "The areas of the columns of TABLE in a row MAX-WIDTH columns wide that leaves
SELECTION-WIDTH columns at the left for the highlight symbol, as a list of rects of height 1
with the row at y 0. COLUMN-COUNT is the number of columns, used when the table has no widths.
Ratatui's Table::get_column_widths."
  (let* ((widths (or (table-widths table)
                     (make-list column-count
                                :initial-element
                                (constraint-length (floor max-width
                                                          (max 1 (ldb (byte 16 0) column-count)))))))
         (columns-area (second (split (layout-horizontal (list (constraint-length selection-width)
                                                               (constraint-fill 0)))
                                      (rect 0 0 max-width 1)))))
    (mapcar (lambda (rect) (rect (rect-x rect) 0 (rect-width rect) 1))
            (split (layout-horizontal widths :flex (table-flex table)
                                             :spacing (table-column-spacing table))
                   columns-area))))

(defun table-cell-area (columns column-span column-spacing)
  "The area of a cell that takes COLUMN-SPAN columns, when COLUMNS is the list of the areas of
the columns that are left: a rect of height 1 as wide as the columns it takes and the spacing
between them, starting at the first column. The second value is the list of the columns that
are still left. NIL (and COLUMNS) if the span is 0 or there are no columns left. Ratatui's
Table::get_cell_area."
  (if (or (zerop column-span) (null columns))
      (values nil columns)
      (let* ((first (first columns))
             (taken (min column-span (length columns)))
             (width (+ (loop for column in columns
                             repeat taken
                             sum (rect-width column))
                       (* (1- taken) column-spacing))))
        (values (rect (rect-x first) (rect-y first) width 1)
                (nthcdr taken columns)))))

(defun table-visible-rows (table state area-height)
  "The indexes of the first row that is shown and of the row after the last one when TABLE is
rendered in AREA-HEIGHT lines with STATE, which says the offset and the selected row. The
selected row is brought into view, and a partial row is added at the end if there is room for
it. Ratatui's Table::visible_rows.

Ratatui moves the bounds one row at a time until the selected row is in view; here the final
bounds are found by measuring the rows that are in view, so a selection far from the offset
(select-last on a very long table) does not cost more than one near it."
  (let* ((count (length (table-rows table)))
         (last-row (max 0 (1- count)))
         (selected (table-state-selected state))
         (start (min (table-state-offset state) last-row))
         (end start)
         (height 0))
    (when selected
      (setf start (min start selected)
            end start))
    ;; the rows that fit from the first one
    (loop for index from start below count
          do (let ((row (table-row-at table index)))
               (when (> (+ height (table-row-height row)) area-height)
                 (return))
               (incf height (table-row-height-with-margin row))
               (incf end)))
    (when selected
      (let ((selected (min selected last-row)))
        ;; scroll down until the selected row is visible: the window ends after it and starts at
        ;; the first row from which they all fit
        (when (>= selected end)
          (let ((first (1+ selected)))
            (setf end first
                  height 0)
            (loop while (> first start)
                  do (let ((above (table-row-height-with-margin (table-row-at table (1- first)))))
                       (when (> (+ height above) area-height)
                         (return))
                       (incf height above)
                       (decf first)))
            (setf start first)))))
    ;; include a partial row if there is space
    (when (and (< height area-height) (< end count))
      (incf end))
    (values start end)))

;;; Rendering

(defmethod render ((table table) area buffer)
  (render-stateful table area buffer (make-table-state)))

(defmethod render-stateful ((table table) area buffer (state table-state))
  (buffer-set-style buffer area (table-style table))
  (render (table-block table) area buffer)
  (let ((table-area (block-inner (table-block table) area))
        (row-count (length (table-rows table))))
    (unless (rect-empty-p table-area)
      (when (and (table-state-selected state) (>= (table-state-selected state) row-count))
        (table-state-select state (max 0 (1- row-count))))
      (when (zerop row-count)
        (table-state-select state nil))
      (let ((column-count (table-column-count table)))
        (when (and (table-state-selected-column state)
                   (>= (table-state-selected-column state) column-count))
          (table-state-select-column state (max 0 (1- column-count))))
        (when (zerop column-count)
          (table-state-select-column state nil))
        (let ((selection-width (table-selection-width table state))
              (column-widths nil))
          (setf column-widths (table-column-widths table (rect-width table-area) selection-width
                                                    column-count))
          (destructuring-bind (header-area rows-area footer-area) (table-areas table table-area)
            (render-table-header-row (table-header table) header-area buffer column-widths)
            (render-table-rows table rows-area buffer selection-width state column-widths)
            (render-table-header-row (table-footer table) footer-area buffer column-widths))))))
  nil)

(defun table-areas (table area)
  "The areas of the header, of the rows and of the footer of TABLE inside AREA, as a list.
Ratatui's Table::layout."
  (flet ((row-field (row accessor) (if row (funcall accessor row) 0)))
    (let* ((header (table-header table))
           (footer (table-footer table))
           (areas (split (layout-vertical
                          (list (constraint-length (row-field header #'table-row-top-margin))
                                (constraint-length (row-field header #'table-row-height))
                                (constraint-length (row-field header #'table-row-bottom-margin))
                                (constraint-min 0)
                                (constraint-length (row-field footer #'table-row-top-margin))
                                (constraint-length (row-field footer #'table-row-height))
                                (constraint-length (row-field footer #'table-row-bottom-margin))))
                         area)))
      (list (second areas) (fourth areas) (sixth areas)))))

(defun render-table-header-row (row area buffer column-widths)
  "Draw the header or footer ROW (NIL if there is none) in AREA, one cell for each column.
Ratatui's Table::render_header and render_footer: the column spans are not used here."
  (when row
    (buffer-set-style buffer area (table-row-style row))
    (loop for column in column-widths
          for cell across (table-row-cells row)
          do (render-table-cell cell (rect (+ (rect-x area) (rect-x column)) (rect-y area)
                                           (rect-width column) (rect-height area))
                                buffer))))

(defun render-table-rows (table area buffer selection-width state column-widths)
  "Draw the rows of TABLE that are in view in AREA, and the highlight of the selection."
  (unless (zerop (length (table-rows table)))
    (multiple-value-bind (start-index end-index) (table-visible-rows table state (rect-height area))
      (setf (table-state-offset state) start-index)
      (let ((y-offset 0)
            (selected-row-area nil))
        (loop for i from start-index below end-index
              do (let* ((row (table-row-at table i))
                        (y (min +u16-max+ (+ (rect-y area) y-offset (table-row-top-margin row))))
                        (height (sat- (min (+ y (table-row-height row)) (rect-bottom area)) y))
                        (row-area (rect (rect-x area) y (rect-width area) height))
                        (is-selected (eql (table-state-selected state) i)))
                   (buffer-set-style buffer row-area (table-row-style row))
                   (when (and (plusp selection-width) is-selected)
                     (let ((selection-area (rect (rect-x row-area) (rect-y row-area)
                                                 selection-width (rect-height row-area))))
                       (buffer-set-style buffer selection-area (table-row-style row))
                       (render (table-highlight-symbol table) selection-area buffer)))
                   (render-table-row-cells table buffer column-widths row row-area)
                   (when is-selected
                     (setf selected-row-area row-area))
                   (incf y-offset (table-row-height-with-margin row))))
        (render-table-highlights table buffer area state column-widths selected-row-area)))))

(defun render-table-highlights (table buffer area state column-widths selected-row-area)
  "Apply the highlight styles of the selected row, column and cell of TABLE."
  (let* ((selected-column (table-state-selected-column state))
         (column (and selected-column (nth selected-column column-widths)))
         ;; The selection is limited by the column count, but there may be fewer widths than
         ;; columns, so the column may not exist.
         (column-area (and column (rect (+ (rect-x column) (rect-x area)) (rect-y area)
                                        (rect-width column) (rect-height area)))))
    (cond ((and selected-row-area column-area)
           (buffer-set-style buffer selected-row-area (table-row-highlight-style table))
           (buffer-set-style buffer column-area (table-column-highlight-style table))
           (buffer-set-style buffer (rect-intersection selected-row-area column-area)
                             (table-cell-highlight-style table)))
          (selected-row-area
           (buffer-set-style buffer selected-row-area (table-row-highlight-style table)))
          (column-area
           (buffer-set-style buffer column-area (table-column-highlight-style table))))))

(defun render-table-row-cells (table buffer column-widths row row-area)
  "Draw the cells of ROW in ROW-AREA, each in the columns it spans."
  (let ((columns column-widths))
    (loop for cell across (table-row-cells row)
          do (multiple-value-bind (cell-area left)
                 (table-cell-area columns (table-cell-column-span cell) (table-column-spacing table))
               (setf columns left)
               (when cell-area
                 (render-table-cell cell (rect (+ (rect-x row-area) (rect-x cell-area))
                                               (rect-y row-area) (rect-width cell-area)
                                               (rect-height row-area))
                                    buffer))))))
