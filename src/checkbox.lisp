;;;; src/checkbox.lisp
;;;;
;;;; A box that is checked or not, with a label. The application keeps the value and changes it.

(in-package #:tuilisp)

(define-widget checkbox
    ((label "" :doc "The text after the box.")
     (checked nil :doc "Whether the box is checked.")
     (focused nil :doc "Whether the keys go to this box.")
     (style (style) :doc "The style of the box and the label.")
     (focused-style (style :add-modifier :reversed) :doc "The style while it has the focus."))
  (:documentation "A check box, on one line.")
  (:render (area buffer)
    (unless (rect-empty-p area)
      (buffer-set-stringn buffer (rect-x area) (rect-y area)
                          (format nil "[~A] ~A" (if checked "x" " ") label)
                          (rect-width area)
                          (if focused focused-style style)))))

(setf (documentation 'checkbox-label 'function) "The label of a CHECKBOX."
      (documentation 'checkbox-checked 'function) "Whether a CHECKBOX is checked."
      (documentation 'checkbox-focused 'function) "Whether a CHECKBOX has the focus."
      (documentation 'checkbox-style 'function) "The style of a CHECKBOX."
      (documentation 'checkbox-focused-style 'function) "The style of a focused CHECKBOX.")
