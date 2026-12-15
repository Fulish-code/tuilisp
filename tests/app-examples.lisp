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
