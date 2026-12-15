;;;; tests/layout-dsl.lisp
;;;;
;;;; Tests for WITH-LAYOUT.

(in-package #:tuilisp/tests)

(def-suite layout-dsl-tests :in tuilisp)
(in-suite layout-dsl-tests)

(test with-layout-matches-split
  (let ((area (rect 0 0 80 24)))
    (with-layout (:vertical 3 (:fill 1) 1 :in area) (header body footer)
      (destructuring-bind (h b f)
          (split (layout-vertical (list 3 (constraint-fill 1) 1)) area)
        (is (equalp h header))
        (is (equalp b body))
        (is (equalp f footer))))))

(test with-layout-horizontal-with-options
  (let ((area (rect 2 1 60 10)))
    (with-layout (:horizontal (:percentage 25) (:fill 2) (:min 5) :in area :margin 1 :spacing 2)
        (left middle right)
      (destructuring-bind (l m r)
          (split (layout :horizontal (list (constraint-percentage 25) (constraint-fill 2)
                                           (constraint-min 5))
                         :margin 1 :spacing 2)
                 area)
        (is (equalp l left))
        (is (equalp m middle))
        (is (equalp r right))))))

(test with-layout-arguments-are-evaluated
  (let ((area (rect 0 0 10 20))
        (n 4))
    (with-layout (:vertical (:length (+ n 1)) (:length (* n 2)) :fill :in area) (a b c)
      (is (= 5 (rect-height a)))
      (is (= 8 (rect-height b)))
      (is (= 7 (rect-height c))))))

(test with-layout-ignored-names
  (with-layout (:vertical 1 2 3 :in (rect 0 0 5 10)) (nil body _)
    (is (= 2 (rect-height body)))))

(test with-layout-takes-a-frame
  (let ((terminal (make-terminal (make-test-backend 20 6))))
    (draw terminal
          (lambda (frame)
            (with-layout (:vertical 1 (:fill 1) :in frame) (top rest)
              (is (= 1 (rect-height top)))
              (is (= 5 (rect-height rest))))))))

(test with-layout-nests
  (with-layout (:vertical 2 (:fill 1) :in (rect 0 0 20 10)) (top bottom)
    (with-layout (:horizontal (:fill 1) (:fill 1) :in bottom) (left right)
      (is (= 10 (rect-width left)))
      (is (= 10 (rect-width right)))
      (is (= 2 (rect-y left))))
    (is (= 2 (rect-height top)))))

(test with-layout-constraint-from-a-variable
  (let ((constraint (constraint-length 3)))
    (with-layout (:vertical constraint (:fill 1) :in (rect 0 0 5 9)) (a b)
      (is (= 3 (rect-height a)))
      (is (= 6 (rect-height b))))))

(test with-layout-is-checked-when-expanded
  (signals error (macroexpand '(with-layout (:vertical 1 2 :in area) (a) nil)))
  (signals error (macroexpand '(with-layout (:diagonal 1 :in area) (a) nil)))
  (signals error (macroexpand '(with-layout (:vertical 1 :in area :bogus 2) (a) nil)))
  (signals error (macroexpand '(with-layout (:vertical 1) (a) nil))))
