;;;; src/shadow.lisp
;;;;
;;;; The shadow of a block: the cells just below and to the right of it.
;;;; Port of ratatui-widgets/src/block/shadow.rs.
;;;;
;;;; SHADOW is a function of the CL package, so the structure is SHADOW-WIDGET. Its constructors
;;;; are SHADOW-OVERLAY, SHADOW-BLOCK, SHADOW-LIGHT-SHADE, SHADOW-MEDIUM-SHADE,
;;;; SHADOW-DARK-SHADE, SHADOW-SYMBOL and SHADOW-CUSTOM; give one to MAKE-BLOCK as :SHADOW, or
;;;; render it by itself over the area of any widget.
;;;;
;;;; An effect is :OVERLAY (only the style is applied), a string (the symbol drawn in the cells of
;;;; the shadow) or a function of three arguments: the area of the shadow, the area of the widget
;;;; that casts it and the buffer, which changes the cells of the shadow as it likes. Ratatui's
;;;; CellEffect trait. FOR-EACH-SHADOW-CELL helps to write one, and DIMMED is one.

(in-package #:tuilisp)

(defstruct (shadow-widget (:conc-name shadow-)
                          (:constructor %make-shadow (effect style offset))
                          (:copier nil)
                          (:predicate shadow-p))
  "A shadow: an effect, the style applied to its cells and the offset of the shadow from the
area that casts it. Ratatui's Shadow."
  (effect :overlay :read-only t)
  (style (style) :type style :read-only t)
  (offset (offset 1 1) :type offset :read-only t))

(defun shadow-overlay ()
  "A shadow that only applies a style to its cells, and keeps their symbols."
  (%make-shadow :overlay (style) (offset 1 1)))

(defun shadow-symbol (symbol)
  "A shadow that draws the string SYMBOL in its cells."
  (check-type symbol string)
  (%make-shadow symbol (style) (offset 1 1)))

(defun shadow-block ()
  "A shadow of full blocks."
  (shadow-symbol +shade-full+))

(defun shadow-light-shade ()
  "A shadow of light shade characters."
  (shadow-symbol +shade-light+))

(defun shadow-medium-shade ()
  "A shadow of medium shade characters."
  (shadow-symbol +shade-medium+))

(defun shadow-dark-shade ()
  "A shadow of dark shade characters."
  (shadow-symbol +shade-dark+))

(defun shadow-custom (effect)
  "A shadow with a custom EFFECT, a function of the area of the shadow, the area that casts it
and the buffer."
  (check-type effect function)
  (%make-shadow effect (style) (offset 1 1)))

(defun shadow-with (shadow &key (style (shadow-style shadow)) (offset (shadow-offset shadow)))
  "SHADOW with another style (a style designator) or offset."
  (%make-shadow (shadow-effect shadow) (ensure-style style) offset))

(defmethod style-of ((shadow shadow-widget)) (shadow-style shadow))

(defmethod restyle ((shadow shadow-widget) style)
  (shadow-with shadow :style style))

(defmethod print-object ((shadow shadow-widget) stream)
  (with-debug-output (shadow stream)
    (let ((effect (shadow-effect shadow)))
      (format stream "~S" (if (functionp effect) :custom effect)))))

(defun for-each-shadow-cell (shadow-area base-area function)
  "Call FUNCTION with the column and row of every cell of SHADOW-AREA that is not in BASE-AREA."
  (loop for y from (rect-top shadow-area) below (rect-bottom shadow-area)
        do (loop for x from (rect-left shadow-area) below (rect-right shadow-area)
                 unless (rect-contains-p base-area (pos x y))
                   do (funcall function x y))))

(defmethod render ((shadow shadow-widget) area buffer)
  (let ((shadow-area (rect-intersection (rect-offset area (shadow-offset shadow))
                                        (buffer-area buffer)))
        (effect (shadow-effect shadow)))
    (for-each-shadow-cell shadow-area area
                          (lambda (x y)
                            (cell-set-style (buffer-ref buffer x y) (shadow-style shadow))))
    (cond ((eq effect :overlay))
          ((stringp effect)
           (for-each-shadow-cell shadow-area area
                                 (lambda (x y)
                                   (cell-set-symbol (buffer-ref buffer x y) effect))))
          (t (funcall effect shadow-area area buffer)))
    nil))

(defun dimmed-effect (shadow-area base-area buffer)
  "The effect of DIMMED: the cells of the shadow become dim, and their background color is
halved, or black if it is not an RGB color."
  (for-each-shadow-cell
   shadow-area base-area
   (lambda (x y)
     (let ((cell (buffer-ref buffer x y)))
       (setf (cell-modifier cell) (logior (cell-modifier cell) (ensure-modifier :dim)))
       (setf (cell-bg cell)
             (let ((bg (cell-bg cell)))
               (if (rgb-p bg)
                   (rgb (floor (rgb-r bg) 2) (floor (rgb-g bg) 2) (floor (rgb-b bg) 2))
                   :black)))))))

(defun dimmed ()
  "An effect for SHADOW-CUSTOM that dims the cells of the shadow and darkens their background."
  #'dimmed-effect)
