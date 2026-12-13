;;;; src/table-row.lisp
;;;;
;;;; The cells and the rows of a table.
;;;; Port of ratatui-widgets/src/table/{cell,row}.rs.
;;;;
;;;; CELL is the type of the cells of a buffer, so the table cell is TABLE-CELL. Cells and rows
;;;; are immutable; TABLE-CELL-WITH and TABLE-ROW-WITH return changed copies.

(in-package #:tuilisp)

;;; Cells

(defstruct (table-cell (:constructor %make-table-cell (content style column-span))
                       (:copier nil)
                       (:predicate table-cell-p))
  "The text of a cell of a table, a style for its area, and the number of columns it takes.
Ratatui's table Cell."
  (content (text nil) :type text :read-only t)
  (style (style) :type style :read-only t)
  (column-span 1 :type u16 :read-only t))

(defun make-table-cell (content &key style (column-span 1))
  "A cell with CONTENT, a text designator (see ENSURE-TEXT), and STYLE, a style designator for
the cell's area. The cell takes COLUMN-SPAN columns of its row (and the cells after it move to
the columns after those); a COLUMN-SPAN of 0 hides the cell. Ratatui's Cell::new with its
builder methods."
  (check-type column-span u16)
  (%make-table-cell (ensure-text content) (ensure-style style) column-span))

(defun ensure-table-cell (designator)
  "Turn a cell designator into a table cell: a table cell, or anything MAKE-TABLE-CELL takes
as content."
  (if (table-cell-p designator) designator (make-table-cell designator)))

(defun table-cell-with (cell &key (content (table-cell-content cell)) (style (table-cell-style cell))
                               (column-span (table-cell-column-span cell)))
  "CELL with another content, style or column span."
  (make-table-cell content :style style :column-span column-span))

(defmethod style-of ((cell table-cell)) (table-cell-style cell))

(defmethod restyle ((cell table-cell) style)
  (table-cell-with cell :style style))

(defmethod print-object ((cell table-cell) stream)
  (with-debug-output (cell stream)
    (format stream "~S" (table-cell-content cell))))

(defun render-table-cell (cell area buffer)
  "Draw CELL in AREA: its style over the area, then its content."
  (buffer-set-style buffer area (table-cell-style cell))
  (render (table-cell-content cell) area buffer))

;;; Rows

(defstruct (table-row (:constructor %make-table-row (cells height top-margin bottom-margin style))
                      (:copier nil)
                      (:predicate table-row-p))
  "The cells of a row of a table (a simple vector of table cells), its height in lines, the
empty lines above and below it, and a style for its area. Ratatui's Row."
  (cells #() :type simple-vector :read-only t)
  (height 1 :type u16 :read-only t)
  (top-margin 0 :type u16 :read-only t)
  (bottom-margin 0 :type u16 :read-only t)
  (style (style) :type style :read-only t))

(defun make-table-row (cells &key (height 1) (top-margin 0) (bottom-margin 0) style)
  "A row of CELLS, a list or vector of table cells or of their designators (see
ENSURE-TABLE-CELL). HEIGHT is the number of lines it takes, TOP-MARGIN and BOTTOM-MARGIN the
empty lines around it, and STYLE a style designator for its area. Ratatui's Row::new with its
builder methods."
  (check-type height u16)
  (check-type top-margin u16)
  (check-type bottom-margin u16)
  (%make-table-row (map 'simple-vector #'ensure-table-cell cells) height top-margin bottom-margin
                   (ensure-style style)))

(defun ensure-table-row (designator)
  "Turn a row designator into a table row: a table row, or a list or vector of cell
designators (see MAKE-TABLE-ROW)."
  (if (table-row-p designator) designator (make-table-row designator)))

(defun table-row-with (row &key (cells (table-row-cells row)) (height (table-row-height row))
                             (top-margin (table-row-top-margin row))
                             (bottom-margin (table-row-bottom-margin row))
                             (style (table-row-style row)))
  "ROW with some of its parts replaced. The keywords are those of MAKE-TABLE-ROW."
  (make-table-row cells :height height :top-margin top-margin :bottom-margin bottom-margin
                        :style style))

(defun table-row-height-with-margin (row)
  "The lines ROW takes with its margins, at most 65535. Ratatui's Row::height_with_margin."
  (sat+ (sat+ (table-row-height row) (table-row-top-margin row)) (table-row-bottom-margin row)))

(defmethod style-of ((row table-row)) (table-row-style row))

(defmethod restyle ((row table-row) style)
  (table-row-with row :style style))

(defmethod print-object ((row table-row) stream)
  (with-debug-output (row stream)
    (format stream "~D cells" (length (table-row-cells row)))))
