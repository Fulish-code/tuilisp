;;;; tests/button.lisp

(in-package #:tuilisp/tests)

(def-suite button :in tuilisp)
(in-suite button)

(test enter-and-space-press-a-button
  (is (button-pressed-p (key-event :enter)))
  (is (button-pressed-p (key-event #\Space)))
  (is (not (button-pressed-p (key-event #\x)))))

(test a-button-is-drawn-between-angle-brackets
  (let ((buffer (buffer (rect 0 0 8 1))))
    (render (make-button :label "OK") (buffer-area buffer) buffer)
    (is (equal "< OK >  " (first (buffer-row-strings buffer))))))
