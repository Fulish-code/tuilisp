;;;; tests/spinner.lisp

(in-package #:tuilisp/tests)

(def-suite spinner :in tuilisp)
(in-suite spinner)

(defun spinner-row (spinner width)
  (let ((buffer (buffer (rect 0 0 width 1))))
    (render spinner (buffer-area buffer) buffer)
    (first (buffer-row-strings buffer))))

(test the-tick-chooses-the-frame-and-wraps-around
  (flet ((row (tick) (spinner-row (make-spinner :frames :line :tick tick :label "wait") 8)))
    (is (equal "- wait  " (row 0)))
    (is (equal "| wait  " (row 2)))
    (is (equal "- wait  " (row 4)))))

(test a-spinner-takes-frames-of-its-own-and-fits-a-narrow-area
  (is (equal "b l" (spinner-row (make-spinner :frames #("a" "b") :tick 1 :label "label") 3)))
  (is (equal "a" (spinner-row (make-spinner :frames '("a")) 1))))
