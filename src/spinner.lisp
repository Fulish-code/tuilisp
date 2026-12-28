;;;; src/spinner.lisp
;;;;
;;;; A small sign that something is happening: one frame of an animation, chosen by a tick that the
;;;; application advances, and a label.

(in-package #:tuilisp)

(defun spinner-frame-set (frames)
  "The frames that FRAMES stands for, as a sequence of strings: :BRAILLE, :LINE, :DOTS, or a
sequence of strings of your own."
  (case frames
    (:braille (map 'list (lambda (code) (string (code-char code)))
                   '(#x280B #x2819 #x2839 #x2838 #x283C #x2834 #x2826 #x2827 #x2807 #x280F)))
    (:line '("-" "\\" "|" "/"))
    (:dots '("   " ".  " ".. " "..."))
    (t frames)))

(define-widget spinner
    ((tick 0 :doc "Which frame is shown; add one to it to move the spinner.")
     (frames :braille :doc "The animation; see SPINNER-FRAME-SET.")
     (label "" :doc "Text after the spinner.")
     (style (style) :doc "The style of the frame.")
     (label-style (style) :doc "The style of the label."))
  (:documentation "One frame of an animation followed by a label.")
  (:render (area buffer)
    (unless (rect-empty-p area)
      (let* ((all (spinner-frame-set frames))
             (frame (elt all (mod tick (length all))))
             (width (rect-width area)))
        (buffer-set-stringn buffer (rect-x area) (rect-y area) frame width style)
        (let ((used (1+ (string-width frame))))
          (when (< used width)
            (buffer-set-stringn buffer (+ (rect-x area) used) (rect-y area) label
                                (- width used) label-style)))))))

(setf (documentation 'spinner-tick 'function) "Which frame of a SPINNER is shown."
      (documentation 'spinner-label 'function) "The text after a SPINNER."
      (documentation 'spinner-style 'function) "The style of the frame of a SPINNER."
      (documentation 'spinner-label-style 'function) "The style of the label of a SPINNER.")
(setf (documentation 'spinner-frames 'function) "The animation of a SPINNER.")
