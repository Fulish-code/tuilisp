;;;; src/list-state.lisp
;;;;
;;;; The state of the list widget: the selected item and the first item that is shown.
;;;; Port of ratatui-widgets/src/list/state.rs.
;;;;
;;;; Unlike the widgets, a state is a mutable object that the application keeps between frames:
;;;; the list reads it and updates it when it is rendered (to scroll the selected item into
;;;; view). Its slots can be changed with SETF.

(in-package #:tuilisp)

(defstruct (list-state (:constructor %make-list-state (offset selected))
                       (:copier copy-list-state)
                       (:predicate list-state-p))
  "The index of the first item that a list shows (OFFSET) and the index of the selected item
(SELECTED, NIL if there is none). Ratatui's ListState."
  (offset 0 :type usize)
  (selected nil :type (or null usize)))

(defun make-list-state (&key (offset 0) selected)
  "A list state with the first item shown at index OFFSET and the item SELECTED (an index or
NIL) selected. Ratatui's ListState::default with with_offset and with_selected."
  (check-type offset usize)
  (check-type selected (or null usize))
  (%make-list-state offset selected))

(defmethod print-object ((state list-state) stream)
  (with-debug-output (state stream)
    (format stream "offset=~D selected=~S" (list-state-offset state) (list-state-selected state))))

(defun list-state-select (state index)
  "Select the item INDEX of the list, or no item if INDEX is NIL, which also sets the offset
back to 0. Returns STATE. Ratatui's ListState::select."
  (check-type index (or null usize))
  (setf (list-state-selected state) index)
  (when (null index)
    (setf (list-state-offset state) 0))
  state)

(defun list-state-select-next (state)
  "Select the next item, or the first one if there is no selection. The number of items is not
known until the list is rendered, so the index may be too large for a while and the list
brings it back inside. Ratatui's ListState::select_next."
  (let ((selected (list-state-selected state)))
    (list-state-select state (if selected (min +usize-max+ (1+ selected)) 0))))

(defun list-state-select-previous (state)
  "Select the previous item, or the last one if there is no selection (the index is then
+USIZE-MAX+ until the list is rendered). Ratatui's ListState::select_previous."
  (let ((selected (list-state-selected state)))
    (list-state-select state (if selected (max 0 (1- selected)) +usize-max+))))

(defun list-state-select-first (state)
  "Select the first item. Ratatui's ListState::select_first."
  (list-state-select state 0))

(defun list-state-select-last (state)
  "Select the last item: the index is +USIZE-MAX+ until the list is rendered. Ratatui's
ListState::select_last."
  (list-state-select state +usize-max+))

(defun list-state-scroll-down-by (state amount)
  "Move the selection AMOUNT items down; it stops at the last item once the list is rendered.
With no selection it starts from the first item. Ratatui's ListState::scroll_down_by."
  (check-type amount u16)
  (list-state-select state (min +usize-max+ (+ (or (list-state-selected state) 0) amount))))

(defun list-state-scroll-up-by (state amount)
  "Move the selection AMOUNT items up, stopping at the first item. With no selection it starts
from the first item. Ratatui's ListState::scroll_up_by."
  (check-type amount u16)
  (list-state-select state (max 0 (- (or (list-state-selected state) 0) amount))))
