;;;; tests/confirm.lisp

(in-package #:tuilisp/tests)

(def-suite confirm :in tuilisp)
(in-suite confirm)

(test the-choice-starts-at-no-and-enter-takes-it
  (let ((state (make-confirm-state)))
    (is (eq :no (confirm-handle-event state (key-event :enter))))
    (is (eq t (confirm-handle-event state (key-event :left))))
    (is (eq :yes (confirm-handle-event state (key-event :enter))))
    (is (eq :yes (confirm-handle-event state (key-event #\y))))
    (is (eq :no (confirm-handle-event state (key-event :escape))))
    (is (null (confirm-handle-event state (key-event #\x))))))

(test a-confirm-shows-the-question-and-both-answers
  (let ((buffer (buffer (rect 0 0 30 7))))
    (render-stateful (make-confirm :question "Delete the file?") (buffer-area buffer) buffer
                     (make-confirm-state))
    (let ((screen (format nil "~{~A~%~}" (buffer-row-strings buffer))))
      (is (search "Delete the file?" screen))
      (is (search "Yes    No" screen)))))
