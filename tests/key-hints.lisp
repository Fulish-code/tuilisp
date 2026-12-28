;;;; tests/key-hints.lisp

(in-package #:tuilisp/tests)

(def-suite key-hints :in tuilisp)
(in-suite key-hints)

(test hints-that-do-not-fit-whole-are-left-out
  (flet ((row (width)
           (let ((buffer (buffer (rect 0 0 width 1))))
             (render (make-key-hints :hints '(("q" "quit") ("Tab" "focus")))
                     (buffer-area buffer) buffer)
             (first (buffer-row-strings buffer)))))
    (is (equal "q quit  Tab focus " (row 18)))
    (is (equal "q quit          " (row 16)))
    (is (equal "     " (row 5)))))
