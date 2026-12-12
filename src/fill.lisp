;;;; src/fill.lisp
;;;;
;;;; The fill widget, which draws the same symbol with the same style in every cell of an area.
;;;; Port of ratatui-widgets/src/fill.rs.
;;;;
;;;; FILL is a function of the CL package, so the structure is FILL-WIDGET, with the constructor
;;;; MAKE-FILL and the accessors FILL-SYMBOL and FILL-STYLE.

(in-package #:tuilisp)

(defstruct (fill-widget (:conc-name fill-)
                        (:constructor %make-fill (symbol style))
                        (:copier nil)
                        (:predicate fill-widget-p))
  "A symbol (a string) and a style that fill an area. Ratatui's Fill."
  (symbol "" :type string :read-only t)
  (style (style) :type style :read-only t))

(defun make-fill (symbol &key style)
  "A widget that draws the string SYMBOL, with STYLE (a style designator), in every cell of
its area."
  (check-type symbol string)
  (%make-fill symbol (ensure-style style)))

(defun fill-with (fill &key (symbol (fill-symbol fill)) (style (fill-style fill)))
  "FILL with another symbol or style."
  (make-fill symbol :style style))

(defmethod style-of ((fill fill-widget)) (fill-style fill))

(defmethod restyle ((fill fill-widget) style)
  (fill-with fill :style style))

(defmethod print-object ((fill fill-widget) stream)
  (with-debug-output (fill stream)
    (format stream "~S" (fill-symbol fill))))

(defmethod render ((fill fill-widget) area buffer)
  (let ((area (rect-intersection area (buffer-area buffer))))
    (unless (rect-empty-p area)
      (do-rect-positions ((x y) area)
        (cell-set-style (cell-set-symbol (buffer-ref buffer x y) (fill-symbol fill))
                        (fill-style fill))))
    nil))
