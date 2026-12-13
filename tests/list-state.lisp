;;;; tests/list-state.lisp
;;;;
;;;; Ported from ratatui-widgets/src/list/state.rs.

(in-package #:tuilisp/tests)

(def-suite list-state :in tuilisp)
(in-suite list-state)

(test list-state-selected
  (let ((state (make-list-state)))
    (is (null (list-state-selected state)))
    (list-state-select state 1)
    (is (eql 1 (list-state-selected state)))
    (list-state-select state nil)
    (is (null (list-state-selected state)))))

(test list-state-select
  (let ((state (make-list-state)))
    (is (null (list-state-selected state)))
    (is (= 0 (list-state-offset state)))
    (list-state-select state 2)
    (is (eql 2 (list-state-selected state)))
    (is (= 0 (list-state-offset state)))
    (list-state-select state nil)
    (is (null (list-state-selected state)))
    (is (= 0 (list-state-offset state)))))

(test list-state-select-nil-resets-the-offset
  (let ((state (make-list-state :offset 5 :selected 6)))
    (list-state-select state nil)
    (is (= 0 (list-state-offset state)))))

(test list-state-constructor-and-copy
  (let ((state (make-list-state :offset 3 :selected 4)))
    (is (= 3 (list-state-offset state)))
    (is (eql 4 (list-state-selected state)))
    (let ((copy (copy-list-state state)))
      (list-state-select copy 9)
      (is (eql 4 (list-state-selected state))))
    (setf (list-state-offset state) 7)
    (is (= 7 (list-state-offset state)))
    (is (string= "#<LIST-STATE offset=7 selected=4>" (prin1-to-string state)))))

(test list-state-navigation
  (let ((state (make-list-state)))
    (list-state-select-first state)
    (is (eql 0 (list-state-selected state)))
    (list-state-select-previous state)  ; does not go below 0
    (is (eql 0 (list-state-selected state)))
    (list-state-select-next state)
    (is (eql 1 (list-state-selected state)))
    (list-state-select-previous state)
    (is (eql 0 (list-state-selected state)))
    (list-state-select-last state)
    (is (eql +usize-max+ (list-state-selected state)))
    (list-state-select-next state)      ; does not go above usize::MAX
    (is (eql +usize-max+ (list-state-selected state)))
    (list-state-select-previous state)
    (is (eql (1- +usize-max+) (list-state-selected state)))
    (list-state-select-next state)
    (is (eql +usize-max+ (list-state-selected state))))
  (let ((state (make-list-state)))
    (list-state-select-next state)
    (is (eql 0 (list-state-selected state))))
  (let ((state (make-list-state)))
    (list-state-select-previous state)
    (is (eql +usize-max+ (list-state-selected state))))
  (let ((state (make-list-state :selected 2)))
    (list-state-scroll-down-by state 4)
    (is (eql 6 (list-state-selected state))))
  (let ((state (make-list-state)))
    (list-state-scroll-up-by state 3)
    (is (eql 0 (list-state-selected state)))
    (list-state-select state 6)
    (list-state-scroll-up-by state 4)
    (is (eql 2 (list-state-selected state)))
    (list-state-scroll-up-by state 4)
    (is (eql 0 (list-state-selected state)))))

(test list-state-scroll-down-saturates
  (let ((state (make-list-state :selected (- +usize-max+ 2))))
    (list-state-scroll-down-by state 10)
    (is (eql +usize-max+ (list-state-selected state)))))
