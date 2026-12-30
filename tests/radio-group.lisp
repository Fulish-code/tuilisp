;;;; tests/radio-group.lisp

(in-package #:tuilisp/tests)

(def-suite radio-group :in tuilisp)
(in-suite radio-group)

(test one-radio-button-is-filled
  (let ((buffer (buffer (rect 0 0 9 2))))
    (render (make-radio-group :items '("red" "blue" "green") :selected 1)
            (buffer-area buffer) buffer)
    (is (equal '("( ) red  " "(*) blue ") (buffer-row-strings buffer)))))

(test the-arrows-go-round-the-choices
  (is (= 2 (radio-group-handle-event 0 3 (key-event :up))))
  (is (= 0 (radio-group-handle-event 2 3 (key-event #\j))))
  (is (null (radio-group-handle-event 0 3 (key-event :enter))))
  (is (null (radio-group-handle-event 0 0 (key-event :down)))))

(test the-chosen-one-is-seen-when-they-do-not-all-fit
  (let ((buffer (buffer (rect 0 0 9 2))))
    (render (make-radio-group :items '("red" "blue" "green") :selected 2)
            (buffer-area buffer) buffer)
    (is (equal '("( ) blue " "(*) green") (buffer-row-strings buffer)))))
