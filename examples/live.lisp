;;;; examples/live.lisp
;;;;
;;;; A REPL beside the interface it is building. PANEL draws the right half of the screen, and
;;;; redefining it, or the variables it reads, at the prompt on the left changes that half at
;;;; once: the program is never restarted.
;;;;
;;;;   (ql:quickload "tuilisp-repl")
;;;;   (load "examples/live.lisp")
;;;;   (tuilisp-live:main)

(defpackage #:tuilisp-live
  (:nicknames #:live)
  (:use #:cl #:tuilisp)
  (:export #:main))

(in-package #:tuilisp-live)

(defvar *value* 30 "What the gauge shows.")
(defvar *color* :green "The color of the panel.")
(defvar *data* (loop for x below 60 collect (+ 2 (mod (* x x) 23)))
  "Numbers to draw, for a PANEL that wants some.")

(defun panel (frame area)
  "Draw the right half of the screen. Redefine it at the prompt."
  (render-widget frame
                 (make-gauge :percent *value* :gauge-style (style :fg *color*))
                 area))

(define-app live
    ((repl (tuilisp-repl:make-repl :package "TUILISP-LIVE" :greeting nil)))
  (:update (state message)
    (when (eq (tuilisp-repl:repl-handle-event repl message) :quit)
      :quit))
  (:view (state frame)
    (with-layout (:horizontal (:fill 3) (:fill 2) :in (frame-area frame)) (left right)
      (let ((prompt (make-block :borders :all :border-type :rounded :titles '(" REPL ")))
            (preview (make-block :borders :all :border-type :rounded :titles '(" (panel) ")
                                 :border-style (style :fg *color*))))
        (render-widget frame prompt left)
        (render-widget frame (tuilisp-repl:make-repl-view :repl repl) (block-inner prompt left))
        (when (tuilisp-repl:repl-cursor repl)
          (set-cursor-position frame (tuilisp-repl:repl-cursor repl)))
        (render-widget frame preview right)
        ;; A mistake in PANEL is shown where the panel was, and the prompt stays.
        (handler-case (panel frame (block-inner preview right))
          (error (condition)
            (render-widget frame
                           (make-paragraph (princ-to-string condition)
                                           :style (style :fg :red) :wrap :trim)
                           (block-inner preview right))))))))

(defun main ()
  (tuilisp-app:run-app 'live))
