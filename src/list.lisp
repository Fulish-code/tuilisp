;;;; src/list.lisp
;;;;
;;;; The list widget: items, one or more lines each, one of which can be selected, in a list that
;;;; scrolls to keep the selected item in view.
;;;; Port of ratatui-widgets/src/list.rs, list/item.rs and list/rendering.rs.
;;;;
;;;; LIST is a function of the CL package, so the structure is LIST-WIDGET, with the constructor
;;;; MAKE-LIST-WIDGET (MAKE-LIST is a standard function). The accessors start with LIST- (LIST-ITEMS,
;;;; LIST-STYLE...) and, as in the other widgets, the list is immutable: LIST-WIDGET-WITH returns a
;;;; changed copy. The state of the selection and of the scrolling is a LIST-STATE.
;;;;
;;;; The items are kept in a vector as they were given: they are made into LIST-ITEMs (and their
;;;; texts) only when they are measured or drawn, and the list only measures the items around the
;;;; visible ones. So rendering a list of 100000 items costs as much as the visible rows.

(in-package #:tuilisp)

(deftype list-direction ()
  "The direction in which a list shows its items: :TOP-TO-BOTTOM (the first item at the top) or
:BOTTOM-TO-TOP (the first item at the bottom). Ratatui's ListDirection."
  '(member :top-to-bottom :bottom-to-top))

;;; Items

(defstruct (list-item (:constructor %make-list-item (content style))
                      (:copier nil)
                      (:predicate list-item-p))
  "The text of one item of a list, and a style for its whole row. Ratatui's ListItem."
  (content (text nil) :type text :read-only t)
  (style (style) :type style :read-only t))

(defun make-list-item (content &key style)
  "An item with CONTENT, a text designator (see ENSURE-TEXT: a string with newlines has one line
per line), and STYLE, a style designator for the whole row, which the style of the text and of
the list combine with. Ratatui's ListItem::new."
  (%make-list-item (ensure-text content) (ensure-style style)))

(defun ensure-list-item (designator)
  "Turn a list item designator into a list item: a list item, or anything MAKE-LIST-ITEM takes
as content."
  (if (list-item-p designator) designator (make-list-item designator)))

(defun list-item-with (item &key (content (list-item-content item)) (style (list-item-style item)))
  "ITEM with another content or style."
  (make-list-item content :style style))

(defun list-item-height (item)
  "The number of lines of ITEM. Ratatui's ListItem::height."
  (text-height (list-item-content item)))

(defun list-item-width (item)
  "The width in columns of the widest line of ITEM. Ratatui's ListItem::width."
  (text-width (list-item-content item)))

(defmethod style-of ((item list-item)) (list-item-style item))

(defmethod restyle ((item list-item) style)
  (list-item-with item :style style))

(defmethod print-object ((item list-item) stream)
  (with-debug-output (item stream)
    (format stream "~S" (list-item-content item))))

;;; The list

(defstruct (list-widget (:conc-name list-)
                        (:constructor %make-list-widget (items block style direction
                                                         highlight-style highlight-symbol
                                                         repeat-highlight-symbol
                                                         highlight-spacing scroll-padding))
                        (:copier nil)
                        (:predicate list-widget-p))
  "A list of items, with a block, a style, a direction, and the way to show the selected item.
ITEMS is a simple vector whose elements are list items or their designators. Ratatui's List."
  (items #() :type simple-vector :read-only t)
  (block nil :read-only t)
  (style (style) :type style :read-only t)
  (direction :top-to-bottom :type list-direction :read-only t)
  (highlight-style (style) :type style :read-only t)
  (highlight-symbol nil :type (or null line) :read-only t)
  (repeat-highlight-symbol nil :read-only t)
  (highlight-spacing :when-selected :type highlight-spacing :read-only t)
  (scroll-padding 0 :type usize :read-only t))

(defun items-vector (items)
  "The sequence ITEMS as a simple vector. A simple vector is used as it is, so rendering a list
of it takes no time proportional to its length; do not change it while the list is in use."
  (if (simple-vector-p items) items (coerce items 'simple-vector)))

(defun make-list-widget (items &key block style (direction :top-to-bottom) highlight-style
                                 highlight-symbol repeat-highlight-symbol
                                 (highlight-spacing :when-selected) (scroll-padding 0))
  "A list of ITEMS, a vector or a list of list items or of designators of them (see
ENSURE-LIST-ITEM). BLOCK is a block that goes around the list and STYLE a style designator for
the whole area. The selected item is shown with HIGHLIGHT-STYLE, a style designator, and
HIGHLIGHT-SYMBOL, a line designator drawn to its left (on every line of the item if
REPEAT-HIGHLIGHT-SYMBOL is true); HIGHLIGHT-SPACING says when the items leave room for the symbol.
SCROLL-PADDING is the number of items that stay visible before and after the selected one.
Ratatui's List::new with its builder methods."
  (check-type direction list-direction)
  (check-type highlight-spacing highlight-spacing)
  (check-type scroll-padding usize)
  (check-type block (or null block-widget))
  (%make-list-widget (items-vector items) block (ensure-style style) direction
                     (ensure-style highlight-style)
                     (and highlight-symbol (ensure-line highlight-symbol))
                     (and repeat-highlight-symbol t) highlight-spacing scroll-padding))

(defun list-widget-with (list &key (items (list-items list)) (block (list-block list))
                                (style (list-style list)) (direction (list-direction list))
                                (highlight-style (list-highlight-style list))
                                (highlight-symbol (list-highlight-symbol list))
                                (repeat-highlight-symbol (list-repeat-highlight-symbol list))
                                (highlight-spacing (list-highlight-spacing list))
                                (scroll-padding (list-scroll-padding list)))
  "LIST with some of its parts replaced. The keywords are those of MAKE-LIST-WIDGET, and a part
that is not given stays as it is (give NIL to remove the block or the highlight symbol)."
  (make-list-widget items :block block :style style :direction direction
                          :highlight-style highlight-style :highlight-symbol highlight-symbol
                          :repeat-highlight-symbol repeat-highlight-symbol
                          :highlight-spacing highlight-spacing :scroll-padding scroll-padding))

(defun list-widget-length (list)
  "The number of items of LIST. Ratatui's List::len."
  (length (list-items list)))

(defun list-widget-empty-p (list)
  "True if LIST has no items. Ratatui's List::is_empty."
  (zerop (length (list-items list))))

(defmethod style-of ((list list-widget)) (list-style list))

(defmethod restyle ((list list-widget) style)
  (list-widget-with list :style style))

(defmethod print-object ((list list-widget) stream)
  (with-debug-output (list stream)
    (format stream "~D items" (list-widget-length list))))

;;; Rendering

(defun list-item-at (list index)
  "The item number INDEX of LIST, made into a list item."
  (ensure-list-item (svref (list-items list) index)))

(defun list-padded-index (list heights selected max-height first-visible last-visible)
  "The index that has to be in view so that the SELECTED item keeps the scroll padding of LIST
around it, or NIL if nothing is selected. HEIGHTS is a function from an item index to its
height. Ratatui's List::apply_scroll_padding_to_selected_index."
  (when selected
    (let* ((last-valid (max 0 (1- (length (list-items list)))))
           (selected (min selected last-valid))
           ;; a padding of the whole list is the same as one of its length minus one
           (padding (min (list-scroll-padding list) last-valid)))
      ;; The padding is reduced when the items around the selected one do not fit in the area.
      ;; The sum stops as soon as it is too large, so it takes as long as the visible rows.
      (loop while (> padding 0)
            do (let ((height-around 0))
                 (loop for index from (max 0 (- selected padding))
                         to (min last-valid (+ selected padding))
                       do (incf height-around (funcall heights index))
                       while (<= height-around max-height))
                 (when (<= height-around max-height)
                   (return))
                 (decf padding)))
      (min last-valid
           (cond ((>= (min (+ selected padding) last-valid) last-visible) (+ selected padding))
                 ((< (max 0 (- selected padding)) first-visible) (max 0 (- selected padding)))
                 (t selected))))))

(defun list-items-bounds (list selected offset max-height)
  "The indexes of the first item that is shown and of the item after the last one, when LIST
is rendered in MAX-HEIGHT rows, with the item SELECTED (or NIL) and the items before OFFSET
skipped if the selected one allows it. Ratatui's List::get_items_bounds.

Ratatui moves the bounds one item at a time until the selected item is in view; here the final
bounds are found by measuring the items that are in view, so a selection far from the offset
(select-last on a very long list) does not cost more than one near it."
  (let* ((items (list-items list))
         (count (length items))
         (offset (min offset (max 0 (1- count))))
         (first-visible offset)
         (last-visible offset)
         (height-from-offset 0))
    (flet ((height (index) (list-item-height (list-item-at list index))))
      ;; the last item that fits from the offset
      (loop for index from offset below count
            do (let ((height (height index)))
                 (when (> (+ height-from-offset height) max-height)
                   (return))
                 (incf height-from-offset height)
                 (incf last-visible)))
      (let ((index-to-display (or (list-padded-index list #'height selected max-height
                                                     first-visible last-visible)
                                  offset)))
        (when (>= index-to-display last-visible)
          ;; the window ends after the item to display; it starts at the first item from which
          ;; they all fit
          (setf last-visible (1+ index-to-display)
                first-visible (1+ index-to-display))
          (let ((height 0))
            (loop while (> first-visible offset)
                  do (let ((above (height (1- first-visible))))
                       (when (> (+ height above) max-height)
                         (return))
                       (incf height above)
                       (decf first-visible)))))
        (when (< index-to-display first-visible)
          ;; the window starts at the item to display; it ends after the last item that fits
          (let ((old-last last-visible)
                (height 0))
            (setf first-visible index-to-display
                  last-visible index-to-display)
            (loop while (< last-visible old-last)
                  do (let ((below (height last-visible)))
                       (when (> (+ height below) max-height)
                         (return))
                       (incf height below)
                       (incf last-visible)))))))
    (values first-visible last-visible)))

(defmethod render ((list list-widget) area buffer)
  (render-stateful list area buffer (make-list-state)))

(defmethod render-stateful ((list list-widget) area buffer (state list-state))
  (let ((items (list-items list)))
    (buffer-set-style buffer area (list-style list))
    (render (list-block list) area buffer)
    (let ((list-area (block-inner (list-block list) area)))
      (cond
        ((rect-empty-p list-area))
        ((zerop (length items))
         (list-state-select state nil))
        (t
         ;; if the selected index is out of bounds, select the last item
         (when (and (list-state-selected state) (>= (list-state-selected state) (length items)))
           (list-state-select state (1- (length items))))
         (multiple-value-bind (first-visible last-visible)
             (list-items-bounds list (list-state-selected state) (list-state-offset state)
                                (rect-height list-area))
           ;; the offset becomes the first item that is in view
           (setf (list-state-offset state) first-visible)
           (render-list-items list list-area buffer state first-visible last-visible)))))
    nil))

(defun render-list-items (list list-area buffer state first-visible last-visible)
  "Draw the items from FIRST-VISIBLE up to LAST-VISIBLE (excluded) of LIST in LIST-AREA."
  (let* ((highlight-symbol (or (list-highlight-symbol list) (line nil)))
         (highlight-symbol-width (line-width highlight-symbol))
         (empty-symbol (line (make-string highlight-symbol-width :initial-element #\Space)))
         (selected (list-state-selected state))
         (selection-spacing (highlight-spacing-should-add-p (list-highlight-spacing list)
                                                            selected))
         (bottom-to-top (eq (list-direction list) :bottom-to-top))
         (current-height 0))
    (loop for index from first-visible below last-visible
          do (let* ((item (list-item-at list index))
                    (height (list-item-height item))
                    (x (rect-left list-area))
                    (y (if bottom-to-top
                           (progn (incf current-height height)
                                  (max 0 (- (rect-bottom list-area) current-height)))
                           (prog1 (+ (rect-top list-area) current-height)
                             (incf current-height height))))
                    (row-area (rect x y (rect-width list-area) height))
                    (is-selected (eql selected index))
                    (item-area (if selection-spacing
                                   (rect (+ (rect-x row-area) highlight-symbol-width)
                                         (rect-y row-area)
                                         (sat- (rect-width row-area) highlight-symbol-width)
                                         (rect-height row-area))
                                   row-area)))
               (buffer-set-style buffer row-area (patch-style (list-style list)
                                                              (list-item-style item)))
               (render (list-item-content item) item-area buffer)
               (when is-selected
                 (buffer-set-style buffer row-area (list-highlight-style list)))
               (when selection-spacing
                 (dotimes (j height)
                   ;; the highlight symbol goes on the first line of the selected item, or on
                   ;; every line of it if it is repeated
                   (render (if (and is-selected (or (zerop j) (list-repeat-highlight-symbol list)))
                               highlight-symbol
                               empty-symbol)
                           (rect x (+ y j) highlight-symbol-width 1)
                           buffer)))))))
