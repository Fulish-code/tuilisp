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

(test a-click-on-a-match-chooses-it
  (let ((state (make-palette-state '("open" "quit")))
        (buffer (buffer (rect 0 0 24 8))))
    (render-stateful (make-command-palette :width '(:length 20) :height '(:length 6))
                     (buffer-area buffer) buffer state)
    (let ((row (position-if (lambda (line) (search "quit" line)) (buffer-row-strings buffer))))
      (is (equal "quit" (nth-value 1 (palette-handle-event
                                      state (mouse-event :down :left 4 row)))))
      (is (null (palette-handle-event state (mouse-event :down :left 0 0)))))))

(test the-window-says-that-nothing-matches
  (let ((state (make-palette-state '("open" "close")))
        (buffer (buffer (rect 0 0 30 10))))
    (palette-handle-event state (key-event #\z))
    (render-stateful (make-command-palette) (buffer-area buffer) buffer state)
    (is (search "No matches" (format nil "~{~A~}" (buffer-row-strings buffer))))))

(test control-keys-and-pages-move-in-the-matches
  (let ((state (make-palette-state (loop for i below 30 collect (format nil "item ~D" i)))))
    (flet ((selected () (list-state-selected (tuilisp::palette-state-list state))))
      (palette-handle-event state (key-event #\n :modifiers '(:control)))
      (palette-handle-event state (key-event #\n :modifiers '(:control)))
      (palette-handle-event state (key-event #\p :modifiers '(:control)))
      (is (= 1 (selected)))
      (palette-handle-event state (key-event :page-down))
      (is (= 11 (selected)))
      (palette-handle-event state (key-event :page-up))
      (palette-handle-event state (key-event :page-up))
      (is (= 0 (selected))))))

(test the-wheel-moves-the-selection-and-stops-at-the-ends
  (let ((state (make-palette-state '("one" "two" "three"))))
    (flet ((turn (kind) (palette-handle-event state (mouse-event kind nil 0 0)))
           (chosen () (nth-value 1 (palette-handle-event state (key-event :enter)))))
      (turn :scroll-up)
      (is (equal "one" (chosen)))
      (turn :scroll-down)
      (turn :scroll-down)
      (turn :scroll-down)
      (is (equal "three" (chosen))))))
