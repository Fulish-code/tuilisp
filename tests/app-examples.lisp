;;;; tests/app-examples.lisp
;;;;
;;;; The idiomatic examples are loaded and driven on the test backend.

(in-package #:tuilisp-app/tests)

(def-suite example-tests :in tuilisp-app)
(in-suite example-tests)

(defun load-example (name)
  (handler-bind ((warning #'muffle-warning))
    (load (asdf:system-relative-pathname "tuilisp-app" (format nil "examples/~A.lisp" name)))))

(defun screen-contains (app text)
  (some (lambda (line) (search text line)) (app-screen app)))

(test counter-example
  (load-example "counter-idiomatic")
  (let ((class (find-symbol "COUNTER" "TUILISP-COUNTER-IDIOMATIC")))
    (with-test-app (app class :width 40 :height 9 :refresh nil)
      (app-send app (key #\+))
      (app-send app (key :up))
      (app-send app (key :down))
      (app-send app (key #\+) :wait t)
      (is (screen-contains app "Counter: 2"))
      (is (screen-contains app "Click anywhere"))
      (is (screen-contains app "40 x 9"))
      (app-send app (mouse-event :down :left 7 3) :wait t)
      (is (screen-contains app "Last click at column 7, row 3"))
      (app-send app (key #\r) :wait t)
      (is (screen-contains app "Counter: 0"))
      (app-send app (key #\q) :wait t)
      (is (wait-for (lambda () (not (app-running-p app))))))))

(test counter-example-in-a-small-terminal
  (load-example "counter-idiomatic")
  (with-test-app (app (find-symbol "COUNTER" "TUILISP-COUNTER-IDIOMATIC") :width 10 :height 3)
    (is (wait-for (lambda () (screen-contains app "Terminal t"))))))

(test data-widgets-example
  (load-example "data-widgets-idiomatic")
  (let ((class (find-symbol "DATA-WIDGETS" "TUILISP-DATA-WIDGETS-IDIOMATIC")))
    (with-test-app (app class :width 60 :height 16 :refresh nil)
      (app-redraw app :wait t)
      (is (screen-contains app "Data widgets"))
      (is (screen-contains app "Item number 0"))
      (app-send app (key :down))
      (app-send app (key :down) :wait t)
      (is (= 2 (list-state-selected (slot-value (app-state app)
                                                (find-symbol "LIST-STATE" "TUILISP-DATA-WIDGETS-IDIOMATIC")))))
      (app-send app (key :right) :wait t)
      (is (screen-contains app "host-00"))
      (is (screen-contains app "Latency"))
      (app-send app (key :right) :wait t)
      (is (screen-contains app "Line gauge"))
      (app-send app (key #\+) :wait t)
      (is (screen-contains app "45%"))
      (app-send app (key :right) :wait t)
      (is (screen-contains app "Week 2"))
      (is (screen-contains app "Sparkline"))
      (is (app-running-p app))
      (is (null (app-errors app))))))

(test todo-example
  (load-example "todo")
  (let ((class (find-symbol "TODO" "TUILISP-TODO")))
    (with-test-app (app class :width 40 :height 10 :refresh nil)
      (app-redraw app :wait t)
      (is (screen-contains app "To do"))
      (is (screen-contains app "> [x] Read the tutorial"))
      (is (screen-contains app "[ ] Write a to-do list"))
      ;; Move down and toggle the second task.
      (app-send app (key :down))
      (app-send app (key #\space) :wait t)
      (is (screen-contains app "> [x] Write a to-do list"))
      ;; Add a task: the keys go to the entry line until Enter.
      (app-send app (key #\a))
      (app-send app (key #\w))
      (app-send app (key #\x))
      (app-send app (key :backspace))
      (app-send app (key #\i) :wait t)
      (is (screen-contains app "wi"))
      (app-send app (key :enter) :wait t)
      (is (screen-contains app "> [ ] wi"))
      ;; Delete it.
      (app-send app (key #\d) :wait t)
      (is (not (screen-contains app "[ ] wi")))
      (is (screen-contains app "> [ ] Redefine its view from the REPL"))
      ;; Escape gives up a new task.
      (app-send app (key #\a))
      (app-send app (key #\z))
      (app-send app (key :escape) :wait t)
      (is (screen-contains app "up/down move"))
      (is (not (screen-contains app "[ ] z")))
      (app-send app (key #\q) :wait t)
      (is (wait-for (lambda () (not (app-running-p app)))))
      (is (null (app-errors app))))))
