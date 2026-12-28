;;;; tests/command-palette.lisp

(in-package #:tuilisp/tests)

(def-suite command-palette :in tuilisp)
(in-suite command-palette)

(test typing-narrows-the-commands-and-enter-chooses
  (let ((state (make-palette-state '("open file" "save file" "quit"))))
    (flet ((press (key) (palette-handle-event state (key-event key))))
      (press :down)
      (press :down)
      (is (equal "quit" (nth-value 1 (press :enter))))
      (press #\s)
      (is (equal '("save file") (palette-matches state)))
      (is (equal "save file" (nth-value 1 (press :enter))))
      (press #\z)
      (is (eq t (press :enter)))
      (is (eq :cancel (press :escape))))))

(test a-palette-shows-what-matches
  (let ((state (make-palette-state '("open" "quit")))
        (buffer (buffer (rect 0 0 24 8))))
    (palette-handle-event state (key-event #\q))
    (render-stateful (make-command-palette :width '(:length 20) :height '(:length 6))
                     (buffer-area buffer) buffer state)
    (let ((screen (format nil "~{~A~%~}" (buffer-row-strings buffer))))
      (is (search "quit" screen))
      (is (not (search "open" screen))))))
