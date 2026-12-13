;;;; src/table-state.lisp
;;;;
;;;; The state of the table widget: the first row that is shown and the selected row, column
;;;; or cell. Port of ratatui-widgets/src/table/state.rs.
;;;;
;;;; Like LIST-STATE, a table state is a mutable object that the application keeps between
;;;; frames and that the table updates when it is rendered. Its slots can be changed with SETF.

(in-package #:tuilisp)

(defstruct (table-state (:constructor %make-table-state (offset selected selected-column))
                        (:copier copy-table-state)
                        (:predicate table-state-p))
  "The index of the first row that a table shows (OFFSET), the index of the selected row
(SELECTED) and the index of the selected column (SELECTED-COLUMN); the last two are NIL when
there is no selection. A row and a column that are both selected make the selected cell.
Ratatui's TableState."
  (offset 0 :type usize)
  (selected nil :type (or null usize))
  (selected-column nil :type (or null usize)))

(defun make-table-state (&key (offset 0) selected selected-column)
  "A table state with the first row shown at index OFFSET and the row SELECTED and the column
SELECTED-COLUMN selected (indexes or NIL). Ratatui's TableState::new with its builder methods."
  (check-type offset usize)
  (check-type selected (or null usize))
  (check-type selected-column (or null usize))
  (%make-table-state offset selected selected-column))

(defmethod print-object ((state table-state) stream)
  (with-debug-output (state stream)
    (format stream "offset=~D selected=~S selected-column=~S" (table-state-offset state)
            (table-state-selected state) (table-state-selected-column state))))

(defun table-state-selected-cell (state)
  "The selected cell as a list (ROW COLUMN), or NIL if the row or the column is not selected.
Ratatui's TableState::selected_cell."
  (let ((row (table-state-selected state))
        (column (table-state-selected-column state)))
    (and row column (list row column))))

(defun table-state-select (state index)
  "Select the row INDEX, or no row if INDEX is NIL, which also sets the offset back to 0.
Returns STATE. Ratatui's TableState::select."
  (check-type index (or null usize))
  (setf (table-state-selected state) index)
  (when (null index)
    (setf (table-state-offset state) 0))
  state)

(defun table-state-select-column (state index)
  "Select the column INDEX, or no column if INDEX is NIL. Returns STATE. Ratatui's
TableState::select_column."
  (check-type index (or null usize))
  (setf (table-state-selected-column state) index)
  state)

(defun table-state-select-cell (state indexes)
  "Select the cell INDEXES, a list (ROW COLUMN), or no cell if it is NIL, which also sets the
offset back to 0. Returns STATE. Ratatui's TableState::select_cell."
  (if indexes
      (destructuring-bind (row column) indexes
        (check-type row usize)
        (check-type column usize)
        (setf (table-state-selected state) row
              (table-state-selected-column state) column))
      (setf (table-state-offset state) 0
            (table-state-selected state) nil
            (table-state-selected-column state) nil))
  state)

(defun table-state-select-next (state)
  "Select the next row, or the first one if no row is selected. The number of rows is not
known until the table is rendered, so the index may be too large for a while and the table
brings it back inside. Ratatui's TableState::select_next."
  (let ((selected (table-state-selected state)))
    (table-state-select state (if selected (min +usize-max+ (1+ selected)) 0))))

(defun table-state-select-next-column (state)
  "Select the next column, or the first one if no column is selected. Ratatui's
TableState::select_next_column."
  (let ((selected (table-state-selected-column state)))
    (table-state-select-column state (if selected (min +usize-max+ (1+ selected)) 0))))

(defun table-state-select-previous (state)
  "Select the previous row, or the last one if no row is selected (the index is then
+USIZE-MAX+ until the table is rendered). Ratatui's TableState::select_previous."
  (let ((selected (table-state-selected state)))
    (table-state-select state (if selected (max 0 (1- selected)) +usize-max+))))

(defun table-state-select-previous-column (state)
  "Select the previous column, or the last one if no column is selected. Ratatui's
TableState::select_previous_column."
  (let ((selected (table-state-selected-column state)))
    (table-state-select-column state (if selected (max 0 (1- selected)) +usize-max+))))

(defun table-state-select-first (state)
  "Select the first row. Ratatui's TableState::select_first."
  (table-state-select state 0))

(defun table-state-select-first-column (state)
  "Select the first column. Ratatui's TableState::select_first_column."
  (table-state-select-column state 0))

(defun table-state-select-last (state)
  "Select the last row: the index is +USIZE-MAX+ until the table is rendered. Ratatui's
TableState::select_last."
  (table-state-select state +usize-max+))

(defun table-state-select-last-column (state)
  "Select the last column: the index is +USIZE-MAX+ until the table is rendered. Ratatui's
TableState::select_last_column."
  (table-state-select-column state +usize-max+))

(defun table-state-scroll-down-by (state amount)
  "Move the selected row AMOUNT rows down; it stops at the last row once the table is rendered.
With no selection it starts from the first row. Ratatui's TableState::scroll_down_by."
  (check-type amount u16)
  (table-state-select state (min +usize-max+ (+ (or (table-state-selected state) 0) amount))))

(defun table-state-scroll-up-by (state amount)
  "Move the selected row AMOUNT rows up, stopping at the first row. Ratatui's
TableState::scroll_up_by."
  (check-type amount u16)
  (table-state-select state (max 0 (- (or (table-state-selected state) 0) amount))))

(defun table-state-scroll-right-by (state amount)
  "Move the selected column AMOUNT columns to the right; it stops at the last column once the
table is rendered. Ratatui's TableState::scroll_right_by."
  (check-type amount u16)
  (table-state-select-column
   state (min +usize-max+ (+ (or (table-state-selected-column state) 0) amount))))

(defun table-state-scroll-left-by (state amount)
  "Move the selected column AMOUNT columns to the left, stopping at the first column.
Ratatui's TableState::scroll_left_by."
  (check-type amount u16)
  (table-state-select-column
   state (max 0 (- (or (table-state-selected-column state) 0) amount))))
