;;;; tests/radio-group.lisp

(in-package #:tuilisp/tests)

(def-suite radio-group :in tuilisp)
(in-suite radio-group)

(test one-radio-button-is-filled
  (let ((buffer (buffer (rect 0 0 9 2))))
    (render (make-radio-group :items '("red" "blue" "green") :selected 1)
            (buffer-area buffer) buffer)
    (is (equal '("( ) red  " "(*) blue ") (buffer-row-strings buffer)))))
