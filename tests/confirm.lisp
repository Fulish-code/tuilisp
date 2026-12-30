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

(test a-click-on-an-answer-gives-it
  (let ((state (make-confirm-state))
        (buffer (buffer (rect 0 0 30 7))))
    (render-stateful (make-confirm :question "Sure?") (buffer-area buffer) buffer state)
    (let* ((rows (buffer-row-strings buffer))
           (row (position-if (lambda (line) (search "Yes" line)) rows)))
      (flet ((click (column)
               (confirm-handle-event state (mouse-event :down :left column row))))
        (is (eq :yes (click (search "Yes" (nth row rows)))))
        (is (eq :no (click (search "No" (nth row rows)))))
        (is (null (click 0)))))))

(test shift-tab-moves-the-choice
  (let ((state (make-confirm-state)))
    (is (eq t (confirm-handle-event state (key-event :backtab :modifiers :shift))))
    (is (eq :yes (confirm-state-choice state)))))

(test a-long-question-takes-the-lines-it-needs
  (let ((buffer (buffer (rect 0 0 26 8))))
    (render-stateful (make-confirm :question "Delete every file of the folder? There is no undo.")
                     (buffer-area buffer) buffer (make-confirm-state))
    (let ((shown (format nil "~{~A~%~}" (buffer-row-strings buffer))))
      (is (search "Delete every file" shown))
      (is (search "undo." shown))
      (is (search "Yes" shown)))))
