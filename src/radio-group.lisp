;;;; src/radio-group.lisp
;;;;
;;;; One choice out of a few, one per line.

(in-package #:tuilisp)

(define-widget radio-group
    ((items '() :doc "The choices, as strings.")
     (selected 0 :doc "The index of the chosen one.")
     (focused nil :doc "Whether the keys go to this group.")
     (style (style) :doc "The style of the choices.")
     (selected-style (style :add-modifier :bold) :doc "The style of the chosen one.")
     (focused-style (style :add-modifier :reversed)
                    :doc "The style of the chosen one while the group has the focus."))
  (:documentation "Choices of which one is taken, one per line.")
  (:render (area buffer)
    ;; when they do not all fit, the chosen one is the last shown, if it is past the first ones
    (let ((first (if selected (max 0 (- selected (rect-height area) -1)) 0)))
      (loop for item in (nthcdr first items)
            for index from first
            for y from (rect-y area) below (+ (rect-y area) (rect-height area))
            for chosen = (eql index selected)
            do (buffer-set-stringn buffer (rect-x area) y
                                   (format nil "(~A) ~A" (if chosen "*" " ") item)
                                   (rect-width area)
                                   (cond ((not chosen) style)
                                         (focused focused-style)
                                         (t selected-style)))))))

(setf (documentation 'radio-group-items 'function) "The choices of a RADIO-GROUP."
      (documentation 'radio-group-selected 'function) "The index of the choice of a RADIO-GROUP."
      (documentation 'radio-group-focused 'function) "Whether a RADIO-GROUP has the focus."
      (documentation 'radio-group-style 'function) "The style of the choices."
      (documentation 'radio-group-selected-style 'function) "The style of the chosen one."
      (documentation 'radio-group-focused-style 'function) "The style of the chosen one with the focus.")
(defun radio-group-handle-event (selected count event)
  "The index that EVENT, Up or Down (or k or j), moves the choice to, out of COUNT choices whose
SELECTED one is chosen, going round at the ends; NIL if EVENT is not one of those keys."
  (when (and (plusp count) (key-event-p event) (not (eq (key-event-kind event) :release)))
    (key-case event
      ((:up #\k) (mod (1- selected) count))
      ((:down #\j) (mod (1+ selected) count)))))
