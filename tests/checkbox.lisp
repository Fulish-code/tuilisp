;;;; tests/checkbox.lisp

(in-package #:tuilisp/tests)

(def-suite checkbox :in tuilisp)
(in-suite checkbox)

(test a-checkbox-shows-its-value
  (flet ((row (checked)
           (let ((buffer (buffer (rect 0 0 10 1))))
             (render (make-checkbox :label "Wrap" :checked checked) (buffer-area buffer) buffer)
             (first (buffer-row-strings buffer)))))
    (is (equal "[ ] Wrap  " (row nil)))
    (is (equal "[x] Wrap  " (row t)))))
