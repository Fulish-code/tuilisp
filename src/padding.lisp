;;;; src/padding.lisp
;;;;
;;;; The space between the border of a block and its content.
;;;; Port of ratatui-widgets/src/block/padding.rs.

(in-package #:tuilisp)

(defstruct (padding (:constructor padding (left right top bottom))
                    (:copier nil)
                    (:predicate padding-p))
  "The padding of a block, in cells, on each side. Ratatui's Padding. Compare with EQUALP."
  (left 0 :type u16 :read-only t)
  (right 0 :type u16 :read-only t)
  (top 0 :type u16 :read-only t)
  (bottom 0 :type u16 :read-only t))

(defmethod print-object ((padding padding) stream)
  (with-debug-output (padding stream)
    (format stream "~D ~D ~D ~D" (padding-left padding) (padding-right padding)
            (padding-top padding) (padding-bottom padding))))

(defun padding-zero ()
  "No padding. Ratatui's Padding::ZERO."
  (padding 0 0 0 0))

(defun padding-horizontal (value)
  "VALUE cells of padding on the left and on the right."
  (padding value value 0 0))

(defun padding-vertical (value)
  "VALUE cells of padding at the top and at the bottom."
  (padding 0 0 value value))

(defun padding-uniform (value)
  "VALUE cells of padding on every side."
  (padding value value value value))

(defun padding-proportional (value)
  "VALUE cells at the top and bottom and twice as many on the left and right, which looks
even because cells are about twice as tall as they are wide."
  (padding (* 2 value) (* 2 value) value value))

(defun padding-symmetric (x y)
  "X cells of padding on the left and right, and Y at the top and bottom."
  (padding x x y y))

(defun padding-side (side value)
  "VALUE cells of padding on one SIDE only, one of :LEFT, :RIGHT, :TOP or :BOTTOM. Ratatui's
Padding::left, Padding::right, Padding::top and Padding::bottom."
  (ecase side
    (:left (padding value 0 0 0))
    (:right (padding 0 value 0 0))
    (:top (padding 0 0 value 0))
    (:bottom (padding 0 0 0 value))))

(defun ensure-padding (designator)
  "The padding for DESIGNATOR: a padding, or an integer for that much padding on every side."
  (etypecase designator
    (padding designator)
    (u16 (padding-uniform designator))))
