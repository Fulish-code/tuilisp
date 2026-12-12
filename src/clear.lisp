;;;; src/clear.lisp
;;;;
;;;; The clear widget, which resets every cell of an area. It is drawn under popups, so that
;;;; what was there before does not show through them.
;;;; Port of ratatui-widgets/src/clear.rs.
;;;;
;;;; CLEAR is already the function that clears a backend, so the structure is CLEAR-WIDGET
;;;; and its constructor MAKE-CLEAR.

(in-package #:tuilisp)

(defstruct (clear-widget (:constructor make-clear ())
                         (:copier nil)
                         (:predicate clear-widget-p))
  "A widget that resets the cells of its area to empty cells. Ratatui's Clear.")

(defmethod print-object ((widget clear-widget) stream)
  (with-debug-output (widget stream)))

(defmethod render ((widget clear-widget) area buffer)
  (let ((area (rect-intersection area (buffer-area buffer))))
    (unless (rect-empty-p area)
      (loop for x from (rect-left area) below (rect-right area)
            do (loop for y from (rect-top area) below (rect-bottom area)
                     do (cell-reset (buffer-ref buffer x y)))))
    nil))
