;;;; src/button.lisp
;;;;
;;;; A label that can be pressed: Enter or Space while it has the focus.

(in-package #:tuilisp)

(define-widget button
    ((label "" :doc "The text of the button.")
     (focused nil :doc "Whether the keys go to this button.")
     (style (style) :doc "The style of the button.")
     (focused-style (style :add-modifier :reversed) :doc "The style while it has the focus."))
  (:documentation "A button on one line, drawn as < label >.")
  (:render (area buffer)
    (unless (rect-empty-p area)
      (buffer-set-stringn buffer (rect-x area) (rect-y area)
                          (format nil "< ~A >" label)
                          (rect-width area)
                          (if focused focused-style style)))))

(defun button-pressed-p (event)
  "True if EVENT presses a focused button: Enter or Space."
  (and (key-event-p event)
       (not (eq (key-event-kind event) :release))
       (key-case event
         ((:enter #\Space) t))))

(setf (documentation 'button-label 'function) "The label of a BUTTON."
      (documentation 'button-focused 'function) "Whether a BUTTON has the focus."
      (documentation 'button-style 'function) "The style of a BUTTON."
      (documentation 'button-focused-style 'function) "The style of a focused BUTTON.")
