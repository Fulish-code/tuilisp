;;;; examples/gallery/popup.lisp
;;;;
;;;; Port of Ratatui's examples/apps/popup: a bordered content area with a popup in the middle that
;;;; p shows and hides, and q quits. The popup is drawn over the content after a Clear widget has
;;;; reset its cells, so that the blue background does not show through.
;;;;
;;;; What differs: the state lives in a DEFINE-APP instead of a local variable and a loop, and the
;;;; centred area comes from nested WITH-LAYOUT forms with :FLEX :CENTER, because there is no
;;;; Rect::centered. The popup also closes with Escape.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-app")' --load examples/gallery/popup.lisp \
;;;;        --eval '(tuilisp-gallery-popup:main)' --eval '(quit)'

(defpackage #:tuilisp-gallery-popup
  (:use #:cl #:tuilisp)
  (:export #:main #:popup))

(in-package #:tuilisp-gallery-popup)

(defun centered-area (area percent-x percent-y)
  "The rectangle in the middle of AREA that is PERCENT-X of its width and PERCENT-Y of its height."
  (with-layout (:vertical (:percentage percent-y) :in area :flex :center) (row)
    (with-layout (:horizontal (:percentage percent-x) :in row :flex :center) (cell)
      cell)))

(define-app popup
    ((show-popup nil))
  (:minimum-size 30 8)
  (:update (state message)
    (key-case message
      (#\q :quit)
      (#\p (setf show-popup (not show-popup)))
      (:escape (setf show-popup nil))))
  (:view (state frame)
    (with-layout (:vertical 1 (:fill 1) :in frame) (instructions content)
      (render-widget frame
                     (line "Press 'p' to toggle popup, 'q' to quit" :alignment :center)
                     instructions)
      (render-widget frame (on-blue (bordered-block :titles '("Content"))) content)
      (when show-popup
        (let ((area (centered-area (frame-area frame) 60 20)))
          ;; Clear first: what was drawn under the popup must not show through it.
          (render-widget frame (make-clear) area)
          (render-widget frame (paragraph "Lorem ipsum"
                                          :block (bordered-block :titles '("Popup")))
                         area))))))

(defun main ()
  "Run the popup example on the terminal."
  (tuilisp-app:run-app 'popup))
