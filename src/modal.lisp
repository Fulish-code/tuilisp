;;;; src/modal.lisp
;;;;
;;;; A window drawn over the rest of the screen: it clears its place, frames it and wraps a text
;;;; inside, which may be scrolled.

(in-package #:tuilisp)

(define-widget modal
    ((text "" :doc "The text inside, wrapped to the width.")
     (title "" :doc "The title on the border.")
     (width '(:percentage 60) :doc "The width, as a constraint.")
     (height '(:percentage 50) :doc "The height, as a constraint.")
     (scroll 0 :doc "The first wrapped line shown.")
     (style (style) :doc "The style of the text.")
     (border-style (style :fg :cyan) :doc "The style of the border."))
  (:documentation "A centered window over the area it is drawn in. Draw it after the rest.")
  (:render (area buffer)
    (let ((place (rect-centered area width height)))
      (unless (rect-empty-p place)
        (render (make-clear) place buffer)
        (render (paragraph text
                           :wrap :no-trim
                           :style style
                           :scroll (list scroll 0)
                           :block (bordered-block :titles (if (string= title "") nil (list title))
                                                  :border-type :rounded
                                                  :border-style border-style))
                place buffer)))))

(defun modal-area (modal area)
  "Where MODAL is drawn when it is drawn in AREA."
  (rect-centered area (modal-width modal) (modal-height modal)))

(defun modal-max-scroll (modal area)
  "The largest scroll that still fills MODAL, drawn in AREA, with its text."
  (let* ((place (modal-area modal area))
         (width (- (rect-width place) 2))
         (page (- (rect-height place) 2)))
    (if (and (plusp width) (plusp page))
        (max 0 (- (paragraph-line-count (paragraph (modal-text modal) :wrap :no-trim) width) page))
        0)))

(setf (documentation 'modal-text 'function) "The text of a MODAL."
      (documentation 'modal-title 'function) "The title of a MODAL."
      (documentation 'modal-width 'function) "The width constraint of a MODAL."
      (documentation 'modal-height 'function) "The height constraint of a MODAL."
      (documentation 'modal-scroll 'function) "The first line a MODAL shows."
      (documentation 'modal-style 'function) "The style of the text of a MODAL."
      (documentation 'modal-border-style 'function) "The style of the border of a MODAL.")
