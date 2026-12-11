;;;; tests/layout.lisp
;;;;
;;;; Ported from ratatui-core/src/layout/{constraint,layout}.rs. The parameterised tests of the
;;;; `split` module are the acceptance test for the solver: every #[case] of layout.rs (679 of
;;;; them) appears below as a plain list, in the same order as in the Rust source. The cases are
;;;; written as (:min 3) style constraints; the letters tests compare a string with one letter per
;;;; segment, exactly like Ratatui's `letters` helper, instead of a Buffer.

(in-package #:tuilisp/tests)

(def-suite layout :in tuilisp)
(in-suite layout)

;;; Constraints

(test constraint-default
  (is (equal '(:percentage 100) (constraint-default))))

(test constraint-to-string
  (is (string= "Percentage(50)" (constraint-string (constraint-percentage 50))))
  (is (string= "Ratio(1, 2)" (constraint-string (constraint-ratio 1 2))))
  (is (string= "Length(10)" (constraint-string (constraint-length 10))))
  (is (string= "Fill(1)" (constraint-string (constraint-fill 1))))
  (is (string= "Max(10)" (constraint-string (constraint-max 10))))
  (is (string= "Min(10)" (constraint-string (constraint-min 10)))))

(test constraint-from-lengths
  (is (equal '((:length 1) (:length 2) (:length 3)) (constraints-from-lengths '(1 2 3)))))

(test constraint-from-ratios
  (is (equal '((:ratio 1 4) (:ratio 1 2) (:ratio 1 4))
             (constraints-from-ratios '((1 4) (1 2) (1 4))))))

(test constraint-from-percentages
  (is (equal '((:percentage 25) (:percentage 50) (:percentage 25))
             (constraints-from-percentages '(25 50 25)))))

(test constraint-from-maxes
  (is (equal '((:max 1) (:max 2) (:max 3)) (constraints-from-maxes '(1 2 3)))))

(test constraint-from-mins
  (is (equal '((:min 1) (:min 2) (:min 3)) (constraints-from-mins '(1 2 3)))))

(test constraint-from-fills
  (is (equal '((:fill 1) (:fill 2) (:fill 3)) (constraints-from-fills '(1 2 3)))))

(test constraint-designators
  (is (equal '(:length 7) (ensure-constraint 7)))
  (is (equal '(:ratio 1 3) (ensure-constraint '(:ratio 1 3))))
  (signals error (ensure-constraint :min))
  (signals error (ensure-constraint '(:min 70000)))
  (signals error (ensure-constraint '(:frobnicate 1)))
  (signals error (ensure-constraint -1)))

;;; Layout structure

(test layout-strength-is-valid
  ;; the constants are in order of priority
  (is (> tuilisp::*spacer-size-eq* tuilisp::*max-size-le*))
  (is (> tuilisp::*max-size-le* tuilisp::*max-size-eq*))
  (is (= tuilisp::*min-size-ge* tuilisp::*max-size-le*))
  (is (> tuilisp::*max-size-le* tuilisp::*length-size-eq*))
  (is (> tuilisp::*length-size-eq* tuilisp::*percentage-size-eq*))
  (is (> tuilisp::*percentage-size-eq* tuilisp::*ratio-size-eq*))
  (is (> tuilisp::*ratio-size-eq* tuilisp::*max-size-eq*))
  (is (> tuilisp::*min-size-ge* tuilisp::*fill-grow*))
  (is (> tuilisp::*fill-grow* tuilisp::*grow*))
  (is (> tuilisp::*grow* tuilisp::*space-grow*))
  (is (> tuilisp::*space-grow* tuilisp::*all-segment-grow*)))

(test layout-cache-size
  (let ((original (layout-cache-size)))
    (unwind-protect
         (progn
           (is (= +default-layout-cache-size+ 500))
           (setf (layout-cache-size) 10)
           (is (= 10 (layout-cache-size))))
      (setf (layout-cache-size) original))))

(test layout-default
  (let ((layout (layout-default)))
    (is (eq :vertical (layout-direction layout)))
    (is (null (layout-constraints layout)))
    (is (equalp (margin 0 0) (layout-margin layout)))
    (is (eq :start (layout-flex layout)))
    (is (equal '(:space 0) (layout-spacing layout)))))

(test layout-new
  (let ((layout (layout :horizontal (list (constraint-min 0)))))
    (is (eq :horizontal (layout-direction layout)))
    (is (equal '((:min 0)) (layout-constraints layout))))
  (let ((layout (layout :horizontal '((:min 0) 5))))
    (is (equal '((:min 0) (:length 5)) (layout-constraints layout))))
  (signals error (layout :diagonal '()))
  (signals error (layout :vertical '() :flex :middle)))

(test layout-vertical
  (is (equalp (layout :vertical (list (constraint-min 0)))
              (layout-vertical (list (constraint-min 0)))))
  (is (eq :vertical (layout-direction (layout-vertical (list (constraint-min 0)))))))

(test layout-horizontal
  (is (equalp (layout :horizontal (list (constraint-min 0)))
              (layout-horizontal (list (constraint-min 0)))))
  (is (eq :horizontal (layout-direction (layout-horizontal (list (constraint-min 0)))))))

(test layout-constraints-can-be-replaced
  (let ((constraints (list (constraint-min 0) (constraint-max 10))))
    (is (equal constraints (layout-constraints (layout-with (layout-default)
                                                            :constraints constraints))))
    (is (equal constraints (layout-constraints (layout :vertical constraints))))))

(test layout-direction
  (is (eq :horizontal (layout-direction (layout-with (layout-default) :direction :horizontal))))
  (is (eq :vertical (layout-direction (layout-with (layout-default) :direction :vertical)))))

(test layout-margins
  (is (equalp (margin 10 10) (layout-margin (layout :vertical '() :margin 10))))
  (is (equalp (margin 10 0) (layout-margin (layout :vertical '() :horizontal-margin 10))))
  (is (equalp (margin 0 10) (layout-margin (layout :vertical '() :vertical-margin 10))))
  (is (equalp (margin 10 20) (layout-margin (layout :vertical '() :horizontal-margin 10
                                                                   :vertical-margin 20))))
  (is (equalp (margin 10 10) (layout-margin (layout-with (layout-default) :margin 10))))
  (is (equalp (margin 10 0) (layout-margin (layout-with (layout-default) :horizontal-margin 10))))
  (is (equalp (margin 3 4) (layout-margin (layout :vertical '() :margin (margin 3 4)))))
  (is (equalp (margin 3 9) (layout-margin (layout :vertical '() :margin (margin 3 4)
                                                                 :vertical-margin 9)))))

(test layout-flex
  (is (eq :start (layout-flex (layout-default))))
  (is (eq :center (layout-flex (layout-with (layout-default) :flex :center)))))

(test layout-spacing
  (is (equal '(:space 10) (layout-spacing (layout-with (layout-default) :spacing 10))))
  (is (equal '(:space 0) (layout-spacing (layout-with (layout-default) :spacing 0))))
  (is (equal '(:overlap 10) (layout-spacing (layout-with (layout-default) :spacing -10))))
  (is (equal '(:overlap 10) (layout-spacing (layout-with (layout-default)
                                                         :spacing '(:overlap 10)))))
  (is (equal '(:space 4) (ensure-spacing '(:space 4))))
  (is (equal '(:space 32767) (ensure-spacing 100000)))
  (is (equal '(:overlap 32768) (ensure-spacing -100000))))

(test layout-with-keeps-the-rest
  (let* ((original (layout :horizontal (list 1 2) :margin 3 :flex :end :spacing -1))
         (copy (layout-with original :flex :center)))
    (is (eq :center (layout-flex copy)))
    (is (eq :end (layout-flex original)))
    (is (equalp (layout-with original :flex :end) original))
    (is (equal (layout-constraints original) (layout-constraints copy)))
    (is (equalp (layout-margin original) (layout-margin copy)))
    (is (equal (layout-spacing original) (layout-spacing copy)))))

(test layout-structure-is-compared-with-equalp
  (is (equalp (layout :horizontal '((:min 1))) (layout :horizontal '((:min 1)))))
  (is (not (equalp (layout :horizontal '((:min 1))) (layout :vertical '((:min 1)))))))

;;; Helpers for the split tests

(defun split-rects (flex constraints width &key (spacing 0))
  "The rects of a horizontal layout over an area WIDTH cells wide and 1 high."
  (split (layout :horizontal constraints :flex flex :spacing spacing) (rect 0 0 width 1)))

(defun ranges (flex constraints width &key (spacing 0))
  "The (left right) pair of every rect of the split."
  (mapcar (lambda (r) (list (rect-left r) (rect-right r)))
          (split-rects flex constraints width :spacing spacing)))

(defun widths (flex constraints width)
  (mapcar #'rect-width (split-rects flex constraints width)))

(defun x-widths (flex constraints width spacing)
  "The (x width) pair of every rect of the split."
  (mapcar (lambda (r) (list (rect-x r) (rect-width r)))
          (split-rects flex constraints width :spacing spacing)))

(defun spacer-x-widths (flex constraints width spacing)
  "The (x width) pair of every spacer of the split. Also checks that there is one spacer more
than there are constraints."
  (let ((spacers (nth-value 1 (split-with-spacers
                               (layout :horizontal constraints :flex flex :spacing spacing)
                               (rect 0 0 width 1)))))
    (is (= (length spacers) (1+ (length constraints))))
    (mapcar (lambda (r) (list (rect-x r) (rect-width r))) spacers)))

(defun letters (flex constraints width)
  "A string WIDTH characters long where the cells of the nth segment are the nth letter, as
Ratatui's `letters` helper renders it into a one-line buffer."
  (let ((line (make-string width :initial-element #\Space)))
    (loop for letter across "abcdefghijklmnopqrstuvwxyz"
          for r in (split-rects flex constraints width)
          do (loop for x from (rect-left r) below (min width (rect-right r))
                   do (setf (char line x) letter)))
    line))

;;; The `split` tests that are not parameterised

(test split-vertical-split-by-height
  (let* ((target (rect 2 2 10 10))
         (chunks (split (layout :vertical '((:percentage 10) (:max 5) (:min 1))) target)))
    (is (= (rect-height target) (reduce #'+ chunks :key #'rect-height)))
    (loop for (a b) on chunks
          while b
          do (is (<= (rect-y a) (rect-y b))))))

(test split-edge-cases
  ;; stretches into last
  (is (equalp (list (rect 0 0 1 1) (rect 0 1 1 0) (rect 0 1 1 0))
              (split (layout :vertical '((:percentage 50) (:percentage 50) (:min 0)))
                     (rect 0 0 1 1))))
  ;; stretches into last
  (is (equalp (list (rect 0 0 1 0) (rect 0 0 1 1) (rect 0 1 1 0))
              (split (layout :vertical '((:max 1) (:percentage 99) (:min 0)))
                     (rect 0 0 1 1))))
  ;; minimal bug from https://github.com/ratatui/ratatui/pull/404#issuecomment-1681850644
  (is (equalp (list (rect 0 0 1 1) (rect 1 0 0 1) (rect 1 0 0 1))
              (split (layout :horizontal '((:min 1) (:length 0) (:min 1))) (rect 0 0 1 1))))
  ;; This stretches the 2nd last length instead of the last min based on ranking
  (is (equalp (list (rect 0 0 0 1) (rect 0 0 4 1) (rect 4 0 0 1) (rect 4 0 3 1))
              (split (layout :horizontal '((:length 3) (:min 4) (:length 1) (:min 4)))
                     (rect 0 0 7 1)))))

;;; The parameterised `split` tests, generated from layout.rs

(test split-letters-length
  (dolist (case '(
                  (:legacy 1 ((:length 0)) "a")
                  (:legacy 1 ((:length 1)) "a")
                  (:legacy 1 ((:length 2)) "a")
                  (:legacy 2 ((:length 0)) "aa")
                  (:legacy 2 ((:length 1)) "aa")
                  (:legacy 2 ((:length 2)) "aa")
                  (:legacy 2 ((:length 3)) "aa")
                  (:legacy 1 ((:length 0) (:length 0)) "b")
                  (:legacy 1 ((:length 0) (:length 1)) "b")
                  (:legacy 1 ((:length 0) (:length 2)) "b")
                  (:legacy 1 ((:length 1) (:length 0)) "a")
                  (:legacy 1 ((:length 1) (:length 1)) "a")
                  (:legacy 1 ((:length 1) (:length 2)) "a")
                  (:legacy 1 ((:length 2) (:length 0)) "a")
                  (:legacy 1 ((:length 2) (:length 1)) "a")
                  (:legacy 1 ((:length 2) (:length 2)) "a")
                  (:legacy 2 ((:length 0) (:length 0)) "bb")
                  (:legacy 2 ((:length 0) (:length 1)) "bb")
                  (:legacy 2 ((:length 0) (:length 2)) "bb")
                  (:legacy 2 ((:length 0) (:length 3)) "bb")
                  (:legacy 2 ((:length 1) (:length 0)) "ab")
                  (:legacy 2 ((:length 1) (:length 1)) "ab")
                  (:legacy 2 ((:length 1) (:length 2)) "ab")
                  (:legacy 2 ((:length 1) (:length 3)) "ab")
                  (:legacy 2 ((:length 2) (:length 0)) "aa")
                  (:legacy 2 ((:length 2) (:length 1)) "aa")
                  (:legacy 2 ((:length 2) (:length 2)) "aa")
                  (:legacy 2 ((:length 2) (:length 3)) "aa")
                  (:legacy 2 ((:length 3) (:length 0)) "aa")
                  (:legacy 2 ((:length 3) (:length 1)) "aa")
                  (:legacy 2 ((:length 3) (:length 2)) "aa")
                  (:legacy 2 ((:length 3) (:length 3)) "aa")
                  (:legacy 3 ((:length 2) (:length 2)) "aab")
                  ))
    (destructuring-bind (flex width constraints expected) case
      (is (string= expected (letters flex constraints width)) "~S" case))))

(test split-letters-max
  (dolist (case '(
                  (:legacy 1 ((:max 0)) "a")
                  (:legacy 1 ((:max 1)) "a")
                  (:legacy 1 ((:max 2)) "a")
                  (:legacy 2 ((:max 0)) "aa")
                  (:legacy 2 ((:max 1)) "aa")
                  (:legacy 2 ((:max 2)) "aa")
                  (:legacy 2 ((:max 3)) "aa")
                  (:legacy 1 ((:max 0) (:max 0)) "b")
                  (:legacy 1 ((:max 0) (:max 1)) "b")
                  (:legacy 1 ((:max 0) (:max 2)) "b")
                  (:legacy 1 ((:max 1) (:max 0)) "a")
                  (:legacy 1 ((:max 1) (:max 1)) "a")
                  (:legacy 1 ((:max 1) (:max 2)) "a")
                  (:legacy 1 ((:max 2) (:max 0)) "a")
                  (:legacy 1 ((:max 2) (:max 1)) "a")
                  (:legacy 1 ((:max 2) (:max 2)) "a")
                  (:legacy 2 ((:max 0) (:max 0)) "bb")
                  (:legacy 2 ((:max 0) (:max 1)) "bb")
                  (:legacy 2 ((:max 0) (:max 2)) "bb")
                  (:legacy 2 ((:max 0) (:max 3)) "bb")
                  (:legacy 2 ((:max 1) (:max 0)) "ab")
                  (:legacy 2 ((:max 1) (:max 1)) "ab")
                  (:legacy 2 ((:max 1) (:max 2)) "ab")
                  (:legacy 2 ((:max 1) (:max 3)) "ab")
                  (:legacy 2 ((:max 2) (:max 0)) "aa")
                  (:legacy 2 ((:max 2) (:max 1)) "aa")
                  (:legacy 2 ((:max 2) (:max 2)) "aa")
                  (:legacy 2 ((:max 2) (:max 3)) "aa")
                  (:legacy 2 ((:max 3) (:max 0)) "aa")
                  (:legacy 2 ((:max 3) (:max 1)) "aa")
                  (:legacy 2 ((:max 3) (:max 2)) "aa")
                  (:legacy 2 ((:max 3) (:max 3)) "aa")
                  (:legacy 3 ((:max 2) (:max 2)) "aab")
                  ))
    (destructuring-bind (flex width constraints expected) case
      (is (string= expected (letters flex constraints width)) "~S" case))))

(test split-letters-min
  (dolist (case '(
                  (:legacy 1 ((:min 0) (:min 0)) "b")
                  (:legacy 1 ((:min 0) (:min 1)) "b")
                  (:legacy 1 ((:min 0) (:min 2)) "b")
                  (:legacy 1 ((:min 1) (:min 0)) "a")
                  (:legacy 1 ((:min 1) (:min 1)) "a")
                  (:legacy 1 ((:min 1) (:min 2)) "a")
                  (:legacy 1 ((:min 2) (:min 0)) "a")
                  (:legacy 1 ((:min 2) (:min 1)) "a")
                  (:legacy 1 ((:min 2) (:min 2)) "a")
                  (:legacy 2 ((:min 0) (:min 0)) "bb")
                  (:legacy 2 ((:min 0) (:min 1)) "bb")
                  (:legacy 2 ((:min 0) (:min 2)) "bb")
                  (:legacy 2 ((:min 0) (:min 3)) "bb")
                  (:legacy 2 ((:min 1) (:min 0)) "ab")
                  (:legacy 2 ((:min 1) (:min 1)) "ab")
                  (:legacy 2 ((:min 1) (:min 2)) "ab")
                  (:legacy 2 ((:min 1) (:min 3)) "ab")
                  (:legacy 2 ((:min 2) (:min 0)) "aa")
                  (:legacy 2 ((:min 2) (:min 1)) "aa")
                  (:legacy 2 ((:min 2) (:min 2)) "aa")
                  (:legacy 2 ((:min 2) (:min 3)) "aa")
                  (:legacy 2 ((:min 3) (:min 0)) "aa")
                  (:legacy 2 ((:min 3) (:min 1)) "aa")
                  (:legacy 2 ((:min 3) (:min 2)) "aa")
                  (:legacy 2 ((:min 3) (:min 3)) "aa")
                  (:legacy 3 ((:min 2) (:min 2)) "aab")
                  ))
    (destructuring-bind (flex width constraints expected) case
      (is (string= expected (letters flex constraints width)) "~S" case))))

(test split-letters-percentage
  (dolist (case '(
                  (:legacy 1 ((:percentage 0)) "a")
                  (:legacy 1 ((:percentage 25)) "a")
                  (:legacy 1 ((:percentage 50)) "a")
                  (:legacy 1 ((:percentage 90)) "a")
                  (:legacy 1 ((:percentage 100)) "a")
                  (:legacy 1 ((:percentage 200)) "a")
                  (:legacy 2 ((:percentage 0)) "aa")
                  (:legacy 2 ((:percentage 10)) "aa")
                  (:legacy 2 ((:percentage 25)) "aa")
                  (:legacy 2 ((:percentage 50)) "aa")
                  (:legacy 2 ((:percentage 66)) "aa")
                  (:legacy 2 ((:percentage 100)) "aa")
                  (:legacy 2 ((:percentage 200)) "aa")
                  (:legacy 10 ((:percentage 0)) "aaaaaaaaaa")
                  (:legacy 10 ((:percentage 10)) "aaaaaaaaaa")
                  (:legacy 10 ((:percentage 25)) "aaaaaaaaaa")
                  (:legacy 10 ((:percentage 50)) "aaaaaaaaaa")
                  (:legacy 10 ((:percentage 66)) "aaaaaaaaaa")
                  (:legacy 10 ((:percentage 100)) "aaaaaaaaaa")
                  (:legacy 10 ((:percentage 200)) "aaaaaaaaaa")
                  (:legacy 1 ((:percentage 0) (:percentage 0)) "b")
                  (:legacy 1 ((:percentage 0) (:percentage 10)) "b")
                  (:legacy 1 ((:percentage 0) (:percentage 50)) "b")
                  (:legacy 1 ((:percentage 0) (:percentage 90)) "b")
                  (:legacy 1 ((:percentage 0) (:percentage 100)) "b")
                  (:legacy 1 ((:percentage 0) (:percentage 200)) "b")
                  (:legacy 1 ((:percentage 10) (:percentage 0)) "b")
                  (:legacy 1 ((:percentage 10) (:percentage 10)) "b")
                  (:legacy 1 ((:percentage 10) (:percentage 50)) "b")
                  (:legacy 1 ((:percentage 10) (:percentage 90)) "b")
                  (:legacy 1 ((:percentage 10) (:percentage 100)) "b")
                  (:legacy 1 ((:percentage 10) (:percentage 200)) "b")
                  (:legacy 1 ((:percentage 50) (:percentage 0)) "a")
                  (:legacy 1 ((:percentage 50) (:percentage 50)) "a")
                  (:legacy 1 ((:percentage 50) (:percentage 100)) "a")
                  (:legacy 1 ((:percentage 50) (:percentage 200)) "a")
                  (:legacy 1 ((:percentage 90) (:percentage 0)) "a")
                  (:legacy 1 ((:percentage 90) (:percentage 50)) "a")
                  (:legacy 1 ((:percentage 90) (:percentage 100)) "a")
                  (:legacy 1 ((:percentage 90) (:percentage 200)) "a")
                  (:legacy 1 ((:percentage 100) (:percentage 0)) "a")
                  (:legacy 1 ((:percentage 100) (:percentage 50)) "a")
                  (:legacy 1 ((:percentage 100) (:percentage 100)) "a")
                  (:legacy 1 ((:percentage 100) (:percentage 200)) "a")
                  (:legacy 2 ((:percentage 0) (:percentage 0)) "bb")
                  (:legacy 2 ((:percentage 0) (:percentage 25)) "bb")
                  (:legacy 2 ((:percentage 0) (:percentage 50)) "bb")
                  (:legacy 2 ((:percentage 0) (:percentage 100)) "bb")
                  (:legacy 2 ((:percentage 0) (:percentage 200)) "bb")
                  (:legacy 2 ((:percentage 10) (:percentage 0)) "bb")
                  (:legacy 2 ((:percentage 10) (:percentage 25)) "bb")
                  (:legacy 2 ((:percentage 10) (:percentage 50)) "bb")
                  (:legacy 2 ((:percentage 10) (:percentage 100)) "bb")
                  (:legacy 2 ((:percentage 10) (:percentage 200)) "bb")
                  (:legacy 2 ((:percentage 25) (:percentage 0)) "ab")
                  (:legacy 2 ((:percentage 25) (:percentage 25)) "ab")
                  (:legacy 2 ((:percentage 25) (:percentage 50)) "ab")
                  (:legacy 2 ((:percentage 25) (:percentage 100)) "ab")
                  (:legacy 2 ((:percentage 25) (:percentage 200)) "ab")
                  (:legacy 2 ((:percentage 33) (:percentage 0)) "ab")
                  (:legacy 2 ((:percentage 33) (:percentage 25)) "ab")
                  (:legacy 2 ((:percentage 33) (:percentage 50)) "ab")
                  (:legacy 2 ((:percentage 33) (:percentage 100)) "ab")
                  (:legacy 2 ((:percentage 33) (:percentage 200)) "ab")
                  (:legacy 2 ((:percentage 50) (:percentage 0)) "ab")
                  (:legacy 2 ((:percentage 50) (:percentage 50)) "ab")
                  (:legacy 2 ((:percentage 50) (:percentage 100)) "ab")
                  (:legacy 2 ((:percentage 100) (:percentage 0)) "aa")
                  (:legacy 2 ((:percentage 100) (:percentage 50)) "aa")
                  (:legacy 2 ((:percentage 100) (:percentage 100)) "aa")
                  (:legacy 3 ((:percentage 33) (:percentage 33)) "abb")
                  (:legacy 3 ((:percentage 33) (:percentage 66)) "abb")
                  (:legacy 4 ((:percentage 33) (:percentage 33)) "abbb")
                  (:legacy 4 ((:percentage 33) (:percentage 66)) "abbb")
                  (:legacy 10 ((:percentage 0) (:percentage 0)) "bbbbbbbbbb")
                  (:legacy 10 ((:percentage 0) (:percentage 25)) "bbbbbbbbbb")
                  (:legacy 10 ((:percentage 0) (:percentage 50)) "bbbbbbbbbb")
                  (:legacy 10 ((:percentage 0) (:percentage 100)) "bbbbbbbbbb")
                  (:legacy 10 ((:percentage 0) (:percentage 200)) "bbbbbbbbbb")
                  (:legacy 10 ((:percentage 10) (:percentage 0)) "abbbbbbbbb")
                  (:legacy 10 ((:percentage 10) (:percentage 25)) "abbbbbbbbb")
                  (:legacy 10 ((:percentage 10) (:percentage 50)) "abbbbbbbbb")
                  (:legacy 10 ((:percentage 10) (:percentage 100)) "abbbbbbbbb")
                  (:legacy 10 ((:percentage 10) (:percentage 200)) "abbbbbbbbb")
                  (:legacy 10 ((:percentage 25) (:percentage 0)) "aaabbbbbbb")
                  (:legacy 10 ((:percentage 25) (:percentage 25)) "aaabbbbbbb")
                  (:legacy 10 ((:percentage 25) (:percentage 50)) "aaabbbbbbb")
                  (:legacy 10 ((:percentage 25) (:percentage 100)) "aaabbbbbbb")
                  (:legacy 10 ((:percentage 25) (:percentage 200)) "aaabbbbbbb")
                  (:legacy 10 ((:percentage 33) (:percentage 0)) "aaabbbbbbb")
                  (:legacy 10 ((:percentage 33) (:percentage 25)) "aaabbbbbbb")
                  (:legacy 10 ((:percentage 33) (:percentage 50)) "aaabbbbbbb")
                  (:legacy 10 ((:percentage 33) (:percentage 100)) "aaabbbbbbb")
                  (:legacy 10 ((:percentage 33) (:percentage 200)) "aaabbbbbbb")
                  (:legacy 10 ((:percentage 50) (:percentage 0)) "aaaaabbbbb")
                  (:legacy 10 ((:percentage 50) (:percentage 50)) "aaaaabbbbb")
                  (:legacy 10 ((:percentage 50) (:percentage 100)) "aaaaabbbbb")
                  (:legacy 10 ((:percentage 100) (:percentage 0)) "aaaaaaaaaa")
                  (:legacy 10 ((:percentage 100) (:percentage 50)) "aaaaaaaaaa")
                  (:legacy 10 ((:percentage 100) (:percentage 100)) "aaaaaaaaaa")
                  ))
    (destructuring-bind (flex width constraints expected) case
      (is (string= expected (letters flex constraints width)) "~S" case))))

(test split-letters-percentage-start
  (dolist (case '(
                  (:start 10 ((:percentage 0) (:percentage 0)) "          ")
                  (:start 10 ((:percentage 0) (:percentage 25)) "bbb       ")
                  (:start 10 ((:percentage 0) (:percentage 50)) "bbbbb     ")
                  (:start 10 ((:percentage 0) (:percentage 100)) "bbbbbbbbbb")
                  (:start 10 ((:percentage 0) (:percentage 200)) "bbbbbbbbbb")
                  (:start 10 ((:percentage 10) (:percentage 0)) "a         ")
                  (:start 10 ((:percentage 10) (:percentage 25)) "abbb      ")
                  (:start 10 ((:percentage 10) (:percentage 50)) "abbbbb    ")
                  (:start 10 ((:percentage 10) (:percentage 100)) "abbbbbbbbb")
                  (:start 10 ((:percentage 10) (:percentage 200)) "abbbbbbbbb")
                  (:start 10 ((:percentage 25) (:percentage 0)) "aaa       ")
                  (:start 10 ((:percentage 25) (:percentage 25)) "aaabb     ")
                  (:start 10 ((:percentage 25) (:percentage 50)) "aaabbbbb  ")
                  (:start 10 ((:percentage 25) (:percentage 100)) "aaabbbbbbb")
                  (:start 10 ((:percentage 25) (:percentage 200)) "aaabbbbbbb")
                  (:start 10 ((:percentage 33) (:percentage 0)) "aaa       ")
                  (:start 10 ((:percentage 33) (:percentage 25)) "aaabbb    ")
                  (:start 10 ((:percentage 33) (:percentage 50)) "aaabbbbb  ")
                  (:start 10 ((:percentage 33) (:percentage 100)) "aaabbbbbbb")
                  (:start 10 ((:percentage 33) (:percentage 200)) "aaabbbbbbb")
                  (:start 10 ((:percentage 50) (:percentage 0)) "aaaaa     ")
                  (:start 10 ((:percentage 50) (:percentage 50)) "aaaaabbbbb")
                  (:start 10 ((:percentage 50) (:percentage 100)) "aaaaabbbbb")
                  (:start 10 ((:percentage 100) (:percentage 0)) "aaaaaaaaaa")
                  (:start 10 ((:percentage 100) (:percentage 50)) "aaaaabbbbb")
                  (:start 10 ((:percentage 100) (:percentage 100)) "aaaaabbbbb")
                  (:start 10 ((:percentage 100) (:percentage 200)) "aaaaabbbbb")
                  ))
    (destructuring-bind (flex width constraints expected) case
      (is (string= expected (letters flex constraints width)) "~S" case))))

(test split-letters-percentage-spacebetween
  (dolist (case '(
                  (:space-between 10 ((:percentage 0) (:percentage 0)) "          ")
                  (:space-between 10 ((:percentage 0) (:percentage 25)) "        bb")
                  (:space-between 10 ((:percentage 0) (:percentage 50)) "     bbbbb")
                  (:space-between 10 ((:percentage 0) (:percentage 100)) "bbbbbbbbbb")
                  (:space-between 10 ((:percentage 0) (:percentage 200)) "bbbbbbbbbb")
                  (:space-between 10 ((:percentage 10) (:percentage 0)) "a         ")
                  (:space-between 10 ((:percentage 10) (:percentage 25)) "a       bb")
                  (:space-between 10 ((:percentage 10) (:percentage 50)) "a    bbbbb")
                  (:space-between 10 ((:percentage 10) (:percentage 100)) "abbbbbbbbb")
                  (:space-between 10 ((:percentage 10) (:percentage 200)) "abbbbbbbbb")
                  (:space-between 10 ((:percentage 25) (:percentage 0)) "aaa       ")
                  (:space-between 10 ((:percentage 25) (:percentage 25)) "aaa     bb")
                  (:space-between 10 ((:percentage 25) (:percentage 50)) "aaa  bbbbb")
                  (:space-between 10 ((:percentage 25) (:percentage 100)) "aaabbbbbbb")
                  (:space-between 10 ((:percentage 25) (:percentage 200)) "aaabbbbbbb")
                  (:space-between 10 ((:percentage 33) (:percentage 0)) "aaa       ")
                  (:space-between 10 ((:percentage 33) (:percentage 25)) "aaa     bb")
                  (:space-between 10 ((:percentage 33) (:percentage 50)) "aaa  bbbbb")
                  (:space-between 10 ((:percentage 33) (:percentage 100)) "aaabbbbbbb")
                  (:space-between 10 ((:percentage 33) (:percentage 200)) "aaabbbbbbb")
                  (:space-between 10 ((:percentage 50) (:percentage 0)) "aaaaa     ")
                  (:space-between 10 ((:percentage 50) (:percentage 50)) "aaaaabbbbb")
                  (:space-between 10 ((:percentage 50) (:percentage 100)) "aaaaabbbbb")
                  (:space-between 10 ((:percentage 100) (:percentage 0)) "aaaaaaaaaa")
                  (:space-between 10 ((:percentage 100) (:percentage 50)) "aaaaabbbbb")
                  (:space-between 10 ((:percentage 100) (:percentage 100)) "aaaaabbbbb")
                  (:space-between 10 ((:percentage 100) (:percentage 200)) "aaaaabbbbb")
                  ))
    (destructuring-bind (flex width constraints expected) case
      (is (string= expected (letters flex constraints width)) "~S" case))))

(test split-letters-ratio
  (dolist (case '(
                  (:legacy 1 ((:ratio 0 1)) "a")
                  (:legacy 1 ((:ratio 1 4)) "a")
                  (:legacy 1 ((:ratio 1 2)) "a")
                  (:legacy 1 ((:ratio 9 10)) "a")
                  (:legacy 1 ((:ratio 1 1)) "a")
                  (:legacy 1 ((:ratio 2 1)) "a")
                  (:legacy 2 ((:ratio 0 1)) "aa")
                  (:legacy 2 ((:ratio 1 10)) "aa")
                  (:legacy 2 ((:ratio 1 4)) "aa")
                  (:legacy 2 ((:ratio 1 2)) "aa")
                  (:legacy 2 ((:ratio 2 3)) "aa")
                  (:legacy 2 ((:ratio 1 1)) "aa")
                  (:legacy 2 ((:ratio 2 1)) "aa")
                  (:legacy 1 ((:ratio 0 1) (:ratio 0 1)) "b")
                  (:legacy 1 ((:ratio 0 1) (:ratio 1 10)) "b")
                  (:legacy 1 ((:ratio 0 1) (:ratio 1 2)) "b")
                  (:legacy 1 ((:ratio 0 1) (:ratio 9 10)) "b")
                  (:legacy 1 ((:ratio 0 1) (:ratio 1 1)) "b")
                  (:legacy 1 ((:ratio 0 1) (:ratio 2 1)) "b")
                  (:legacy 1 ((:ratio 1 10) (:ratio 0 1)) "b")
                  (:legacy 1 ((:ratio 1 10) (:ratio 1 10)) "b")
                  (:legacy 1 ((:ratio 1 10) (:ratio 1 2)) "b")
                  (:legacy 1 ((:ratio 1 10) (:ratio 9 10)) "b")
                  (:legacy 1 ((:ratio 1 10) (:ratio 1 1)) "b")
                  (:legacy 1 ((:ratio 1 10) (:ratio 2 1)) "b")
                  (:legacy 1 ((:ratio 1 2) (:ratio 0 1)) "a")
                  (:legacy 1 ((:ratio 1 2) (:ratio 1 2)) "a")
                  (:legacy 1 ((:ratio 1 2) (:ratio 1 1)) "a")
                  (:legacy 1 ((:ratio 1 2) (:ratio 2 1)) "a")
                  (:legacy 1 ((:ratio 9 10) (:ratio 0 1)) "a")
                  (:legacy 1 ((:ratio 9 10) (:ratio 1 2)) "a")
                  (:legacy 1 ((:ratio 9 10) (:ratio 1 1)) "a")
                  (:legacy 1 ((:ratio 9 10) (:ratio 2 1)) "a")
                  (:legacy 1 ((:ratio 1 1) (:ratio 0 1)) "a")
                  (:legacy 1 ((:ratio 1 1) (:ratio 1 2)) "a")
                  (:legacy 1 ((:ratio 1 1) (:ratio 1 1)) "a")
                  (:legacy 1 ((:ratio 1 1) (:ratio 2 1)) "a")
                  (:legacy 2 ((:ratio 0 1) (:ratio 0 1)) "bb")
                  (:legacy 2 ((:ratio 0 1) (:ratio 1 4)) "bb")
                  (:legacy 2 ((:ratio 0 1) (:ratio 1 2)) "bb")
                  (:legacy 2 ((:ratio 0 1) (:ratio 1 1)) "bb")
                  (:legacy 2 ((:ratio 0 1) (:ratio 2 1)) "bb")
                  (:legacy 2 ((:ratio 1 10) (:ratio 0 1)) "bb")
                  (:legacy 2 ((:ratio 1 10) (:ratio 1 4)) "bb")
                  (:legacy 2 ((:ratio 1 10) (:ratio 1 2)) "bb")
                  (:legacy 2 ((:ratio 1 10) (:ratio 1 1)) "bb")
                  (:legacy 2 ((:ratio 1 10) (:ratio 2 1)) "bb")
                  (:legacy 2 ((:ratio 1 4) (:ratio 0 1)) "ab")
                  (:legacy 2 ((:ratio 1 4) (:ratio 1 4)) "ab")
                  (:legacy 2 ((:ratio 1 4) (:ratio 1 2)) "ab")
                  (:legacy 2 ((:ratio 1 4) (:ratio 1 1)) "ab")
                  (:legacy 2 ((:ratio 1 4) (:ratio 2 1)) "ab")
                  (:legacy 2 ((:ratio 1 3) (:ratio 0 1)) "ab")
                  (:legacy 2 ((:ratio 1 3) (:ratio 1 4)) "ab")
                  (:legacy 2 ((:ratio 1 3) (:ratio 1 2)) "ab")
                  (:legacy 2 ((:ratio 1 3) (:ratio 1 1)) "ab")
                  (:legacy 2 ((:ratio 1 3) (:ratio 2 1)) "ab")
                  (:legacy 2 ((:ratio 1 2) (:ratio 0 1)) "ab")
                  (:legacy 2 ((:ratio 1 2) (:ratio 1 2)) "ab")
                  (:legacy 2 ((:ratio 1 2) (:ratio 1 1)) "ab")
                  (:legacy 2 ((:ratio 1 1) (:ratio 0 1)) "aa")
                  (:legacy 2 ((:ratio 1 1) (:ratio 1 2)) "aa")
                  (:legacy 2 ((:ratio 1 1) (:ratio 1 1)) "aa")
                  (:legacy 3 ((:ratio 1 3) (:ratio 1 3)) "abb")
                  (:legacy 3 ((:ratio 1 3) (:ratio 2 3)) "abb")
                  (:legacy 10 ((:ratio 0 1) (:ratio 0 1)) "bbbbbbbbbb")
                  (:legacy 10 ((:ratio 0 1) (:ratio 1 4)) "bbbbbbbbbb")
                  (:legacy 10 ((:ratio 0 1) (:ratio 1 2)) "bbbbbbbbbb")
                  (:legacy 10 ((:ratio 0 1) (:ratio 1 1)) "bbbbbbbbbb")
                  (:legacy 10 ((:ratio 0 1) (:ratio 2 1)) "bbbbbbbbbb")
                  (:legacy 10 ((:ratio 1 10) (:ratio 0 1)) "abbbbbbbbb")
                  (:legacy 10 ((:ratio 1 10) (:ratio 1 4)) "abbbbbbbbb")
                  (:legacy 10 ((:ratio 1 10) (:ratio 1 2)) "abbbbbbbbb")
                  (:legacy 10 ((:ratio 1 10) (:ratio 1 1)) "abbbbbbbbb")
                  (:legacy 10 ((:ratio 1 10) (:ratio 2 1)) "abbbbbbbbb")
                  (:legacy 10 ((:ratio 1 4) (:ratio 0 1)) "aaabbbbbbb")
                  (:legacy 10 ((:ratio 1 4) (:ratio 1 4)) "aaabbbbbbb")
                  (:legacy 10 ((:ratio 1 4) (:ratio 1 2)) "aaabbbbbbb")
                  (:legacy 10 ((:ratio 1 4) (:ratio 1 1)) "aaabbbbbbb")
                  (:legacy 10 ((:ratio 1 4) (:ratio 2 1)) "aaabbbbbbb")
                  (:legacy 10 ((:ratio 1 3) (:ratio 0 1)) "aaabbbbbbb")
                  (:legacy 10 ((:ratio 1 3) (:ratio 1 4)) "aaabbbbbbb")
                  (:legacy 10 ((:ratio 1 3) (:ratio 1 2)) "aaabbbbbbb")
                  (:legacy 10 ((:ratio 1 3) (:ratio 1 1)) "aaabbbbbbb")
                  (:legacy 10 ((:ratio 1 3) (:ratio 2 1)) "aaabbbbbbb")
                  (:legacy 10 ((:ratio 1 2) (:ratio 0 1)) "aaaaabbbbb")
                  (:legacy 10 ((:ratio 1 2) (:ratio 1 2)) "aaaaabbbbb")
                  (:legacy 10 ((:ratio 1 2) (:ratio 1 1)) "aaaaabbbbb")
                  (:legacy 10 ((:ratio 1 1) (:ratio 0 1)) "aaaaaaaaaa")
                  (:legacy 10 ((:ratio 1 1) (:ratio 1 2)) "aaaaaaaaaa")
                  (:legacy 10 ((:ratio 1 1) (:ratio 1 1)) "aaaaaaaaaa")
                  ))
    (destructuring-bind (flex width constraints expected) case
      (is (string= expected (letters flex constraints width)) "~S" case))))

(test split-letters-ratio-start
  (dolist (case '(
                  (:start 10 ((:ratio 0 1) (:ratio 0 1)) "          ")
                  (:start 10 ((:ratio 0 1) (:ratio 1 4)) "bbb       ")
                  (:start 10 ((:ratio 0 1) (:ratio 1 2)) "bbbbb     ")
                  (:start 10 ((:ratio 0 1) (:ratio 1 1)) "bbbbbbbbbb")
                  (:start 10 ((:ratio 0 1) (:ratio 2 1)) "bbbbbbbbbb")
                  (:start 10 ((:ratio 1 10) (:ratio 0 1)) "a         ")
                  (:start 10 ((:ratio 1 10) (:ratio 1 4)) "abbb      ")
                  (:start 10 ((:ratio 1 10) (:ratio 1 2)) "abbbbb    ")
                  (:start 10 ((:ratio 1 10) (:ratio 1 1)) "abbbbbbbbb")
                  (:start 10 ((:ratio 1 10) (:ratio 2 1)) "abbbbbbbbb")
                  (:start 10 ((:ratio 1 4) (:ratio 0 1)) "aaa       ")
                  (:start 10 ((:ratio 1 4) (:ratio 1 4)) "aaabb     ")
                  (:start 10 ((:ratio 1 4) (:ratio 1 2)) "aaabbbbb  ")
                  (:start 10 ((:ratio 1 4) (:ratio 1 1)) "aaabbbbbbb")
                  (:start 10 ((:ratio 1 4) (:ratio 2 1)) "aaabbbbbbb")
                  (:start 10 ((:ratio 1 3) (:ratio 0 1)) "aaa       ")
                  (:start 10 ((:ratio 1 3) (:ratio 1 4)) "aaabbb    ")
                  (:start 10 ((:ratio 1 3) (:ratio 1 2)) "aaabbbbb  ")
                  (:start 10 ((:ratio 1 3) (:ratio 1 1)) "aaabbbbbbb")
                  (:start 10 ((:ratio 1 3) (:ratio 2 1)) "aaabbbbbbb")
                  (:start 10 ((:ratio 1 2) (:ratio 0 1)) "aaaaa     ")
                  (:start 10 ((:ratio 1 2) (:ratio 1 2)) "aaaaabbbbb")
                  (:start 10 ((:ratio 1 2) (:ratio 1 1)) "aaaaabbbbb")
                  (:start 10 ((:ratio 1 1) (:ratio 0 1)) "aaaaaaaaaa")
                  (:start 10 ((:ratio 1 1) (:ratio 1 2)) "aaaaabbbbb")
                  (:start 10 ((:ratio 1 1) (:ratio 1 1)) "aaaaabbbbb")
                  (:start 10 ((:ratio 1 1) (:ratio 2 1)) "aaaaabbbbb")
                  ))
    (destructuring-bind (flex width constraints expected) case
      (is (string= expected (letters flex constraints width)) "~S" case))))

(test split-letters-ratio-spacebetween
  (dolist (case '(
                  (:space-between 10 ((:ratio 0 1) (:ratio 0 1)) "          ")
                  (:space-between 10 ((:ratio 0 1) (:ratio 1 4)) "        bb")
                  (:space-between 10 ((:ratio 0 1) (:ratio 1 2)) "     bbbbb")
                  (:space-between 10 ((:ratio 0 1) (:ratio 1 1)) "bbbbbbbbbb")
                  (:space-between 10 ((:ratio 0 1) (:ratio 2 1)) "bbbbbbbbbb")
                  (:space-between 10 ((:ratio 1 10) (:ratio 0 1)) "a         ")
                  (:space-between 10 ((:ratio 1 10) (:ratio 1 4)) "a       bb")
                  (:space-between 10 ((:ratio 1 10) (:ratio 1 2)) "a    bbbbb")
                  (:space-between 10 ((:ratio 1 10) (:ratio 1 1)) "abbbbbbbbb")
                  (:space-between 10 ((:ratio 1 10) (:ratio 2 1)) "abbbbbbbbb")
                  (:space-between 10 ((:ratio 1 4) (:ratio 0 1)) "aaa       ")
                  (:space-between 10 ((:ratio 1 4) (:ratio 1 4)) "aaa     bb")
                  (:space-between 10 ((:ratio 1 4) (:ratio 1 2)) "aaa  bbbbb")
                  (:space-between 10 ((:ratio 1 4) (:ratio 1 1)) "aaabbbbbbb")
                  (:space-between 10 ((:ratio 1 4) (:ratio 2 1)) "aaabbbbbbb")
                  (:space-between 10 ((:ratio 1 3) (:ratio 0 1)) "aaa       ")
                  (:space-between 10 ((:ratio 1 3) (:ratio 1 4)) "aaa     bb")
                  (:space-between 10 ((:ratio 1 3) (:ratio 1 2)) "aaa  bbbbb")
                  (:space-between 10 ((:ratio 1 3) (:ratio 1 1)) "aaabbbbbbb")
                  (:space-between 10 ((:ratio 1 3) (:ratio 2 1)) "aaabbbbbbb")
                  (:space-between 10 ((:ratio 1 2) (:ratio 0 1)) "aaaaa     ")
                  (:space-between 10 ((:ratio 1 2) (:ratio 1 2)) "aaaaabbbbb")
                  (:space-between 10 ((:ratio 1 2) (:ratio 1 1)) "aaaaabbbbb")
                  (:space-between 10 ((:ratio 1 1) (:ratio 0 1)) "aaaaaaaaaa")
                  (:space-between 10 ((:ratio 1 1) (:ratio 1 2)) "aaaaabbbbb")
                  (:space-between 10 ((:ratio 1 1) (:ratio 1 1)) "aaaaabbbbb")
                  (:space-between 10 ((:ratio 1 1) (:ratio 2 1)) "aaaaabbbbb")
                  ))
    (destructuring-bind (flex width constraints expected) case
      (is (string= expected (letters flex constraints width)) "~S" case))))

(test split-constraint-length
  (dolist (case '(
                  (((:length 25) (:min 100)) ((0 0) (0 100)))
                  (((:length 25) (:min 0)) ((0 25) (25 100)))
                  (((:length 25) (:max 0)) ((0 100) (100 100)))
                  (((:length 25) (:max 100)) ((0 25) (25 100)))
                  (((:length 25) (:percentage 25)) ((0 25) (25 100)))
                  (((:percentage 25) (:length 25)) ((0 75) (75 100)))
                  (((:length 25) (:ratio 1 4)) ((0 25) (25 100)))
                  (((:ratio 1 4) (:length 25)) ((0 75) (75 100)))
                  (((:length 25) (:length 25)) ((0 25) (25 100)))
                  (((:length 25) (:length 25) (:length 25)) ((0 25) (25 50) (50 100)))
                  (((:length 15) (:length 35) (:length 25)) ((0 15) (15 50) (50 100)))
                  (((:length 25) (:length 25) (:length 25)) ((0 25) (25 50) (50 100)))
                  ))
    (destructuring-bind (constraints expected) case
      (is (equal expected (ranges :legacy constraints 100)) "~S" case))))

(test split-table-length
  (dolist (case '(
                  (7 ((:length 4) (:length 4)) ((0 3) (4 7)))
                  (4 ((:length 4) (:length 4)) ((0 2) (3 4)))
                  ))
    (destructuring-bind (width constraints expected) case
      (is (equal expected (ranges :start constraints width :spacing 1)) "~S" case))))

(test split-length-is-higher-priority
  (dolist (case '(
                  (((:min 25) (:length 25) (:max 25)) ((0 50) (50 75) (75 100)))
                  (((:max 25) (:length 25) (:min 25)) ((0 25) (25 50) (50 100)))
                  (((:length 33) (:length 33) (:length 33)) ((0 33) (33 66) (66 100)))
                  (((:length 25) (:length 25) (:length 25)) ((0 25) (25 50) (50 100)))
                  (((:percentage 25) (:length 25) (:ratio 1 4)) ((0 25) (25 50) (50 100)))
                  (((:length 25) (:ratio 1 4) (:percentage 25)) ((0 25) (25 75) (75 100)))
                  (((:ratio 1 4) (:length 25) (:percentage 25)) ((0 50) (50 75) (75 100)))
                  (((:ratio 1 4) (:percentage 25) (:length 25)) ((0 50) (50 75) (75 100)))
                  (((:length 100) (:length 1) (:min 20)) ((0 80) (80 80) (80 100)))
                  (((:min 20) (:length 1) (:length 100)) ((0 20) (20 21) (21 100)))
                  (((:fill 1) (:length 10) (:fill 1)) ((0 45) (45 55) (55 100)))
                  (((:fill 1) (:length 10) (:fill 2)) ((0 30) (30 40) (40 100)))
                  (((:fill 1) (:length 10) (:fill 4)) ((0 18) (18 28) (28 100)))
                  (((:fill 1) (:length 10) (:fill 5)) ((0 15) (15 25) (25 100)))
                  (((:length 25) (:length 25) (:length 25)) ((0 25) (25 50) (50 100)))
                  (((:length 25) (:length 25) (:length 25)) ((0 25) (25 50) (50 100)))
                  ))
    (destructuring-bind (constraints expected) case
      (is (equal expected (ranges :legacy constraints 100)) "~S" case))))

(test split-length-is-higher-priority-in-flex
  (dolist (case '(
                  (((:min 25) (:length 25) (:max 25)) (50 25 25))
                  (((:max 25) (:length 25) (:min 25)) (25 25 50))
                  (((:length 33) (:length 33) (:length 33)) (33 33 33))
                  (((:length 25) (:length 25) (:length 25)) (25 25 25))
                  (((:percentage 25) (:length 25) (:ratio 1 4)) (25 25 25))
                  (((:length 25) (:ratio 1 4) (:percentage 25)) (25 25 25))
                  (((:ratio 1 4) (:length 25) (:percentage 25)) (25 25 25))
                  (((:ratio 1 4) (:percentage 25) (:length 25)) (25 25 25))
                  (((:length 100) (:length 1) (:min 20)) (79 1 20))
                  (((:min 20) (:length 1) (:length 100)) (20 1 79))
                  (((:fill 1) (:length 10) (:fill 1)) (45 10 45))
                  (((:fill 1) (:length 10) (:fill 2)) (30 10 60))
                  (((:fill 1) (:length 10) (:fill 4)) (18 10 72))
                  (((:fill 1) (:length 10) (:fill 5)) (15 10 75))
                  (((:length 25) (:length 25) (:length 25)) (25 25 25))
                  ))
    (destructuring-bind (constraints expected) case
      (dolist (flex '(:start :end :center :space-around :space-evenly :space-between))
        (is (equal expected (widths flex constraints 100)) "~S ~S" flex case)))))

(test split-fixed-with-50-width
  (dolist (case '(
                  (((:fill 1) (:length 10) (:fill 2)) ((0 13) (13 23) (23 50)))
                  (((:length 10) (:fill 2) (:fill 1)) ((0 10) (10 37) (37 50)))
                  ))
    (destructuring-bind (constraints expected) case
      (is (equal expected (ranges :legacy constraints 50)) "~S" case))))

(test split-fill
  (dolist (case '(
                  (((:fill 1) (:fill 2) (:fill 1) (:fill 1)) ((0 20) (20 60) (60 80) (80 100)))
                  (((:fill 1) (:fill 2) (:fill 3) (:fill 4)) ((0 10) (10 30) (30 60) (60 100)))
                  (((:fill 4) (:fill 3) (:fill 2) (:fill 1)) ((0 40) (40 70) (70 90) (90 100)))
                  (((:fill 1) (:fill 3) (:fill 2) (:fill 4)) ((0 10) (10 40) (40 60) (60 100)))
                  (((:fill 1) (:fill 3) (:length 50) (:fill 2) (:fill 4)) ((0 5) (5 20) (20 70) (70 80) (80 100)))
                  (((:fill 1) (:fill 3) (:percentage 50) (:fill 2) (:fill 4)) ((0 5) (5 20) (20 70) (70 80) (80 100)))
                  (((:fill 1) (:fill 3) (:min 50) (:fill 2) (:fill 4)) ((0 5) (5 20) (20 70) (70 80) (80 100)))
                  (((:fill 1) (:fill 3) (:max 50) (:fill 2) (:fill 4)) ((0 5) (5 20) (20 70) (70 80) (80 100)))
                  (((:fill 0) (:fill 1) (:fill 0)) ((0 0) (0 100) (100 100)))
                  (((:fill 0) (:length 1) (:fill 0)) ((0 50) (50 51) (51 100)))
                  (((:fill 0) (:percentage 1) (:fill 0)) ((0 50) (50 51) (51 100)))
                  (((:fill 0) (:min 1) (:fill 0)) ((0 50) (50 51) (51 100)))
                  (((:fill 0) (:max 1) (:fill 0)) ((0 50) (50 51) (51 100)))
                  (((:fill 0) (:fill 2) (:fill 0) (:fill 1)) ((0 0) (0 67) (67 67) (67 100)))
                  (((:fill 0) (:fill 2) (:percentage 20)) ((0 0) (0 80) (80 100)))
                  (((:fill 0) (:fill 0) (:percentage 20)) ((0 40) (40 80) (80 100)))
                  (((:fill 0) (:ratio 1 5)) ((0 80) (80 100)))
                  (((:fill 0) (:fill 65535)) ((0 0) (0 100)))
                  (((:fill 65535) (:fill 0)) ((0 100) (100 100)))
                  (((:fill 0) (:percentage 20)) ((0 80) (80 100)))
                  (((:fill 1) (:percentage 20)) ((0 80) (80 100)))
                  (((:fill 65535) (:percentage 20)) ((0 80) (80 100)))
                  (((:fill 65535) (:fill 0) (:percentage 20)) ((0 80) (80 80) (80 100)))
                  (((:fill 0) (:length 20)) ((0 80) (80 100)))
                  (((:fill 0) (:min 20)) ((0 80) (80 100)))
                  (((:fill 0) (:max 20)) ((0 80) (80 100)))
                  (((:fill 1) (:fill 1) (:fill 1) (:min 30) (:length 50)) ((0 7) (7 13) (13 20) (20 50) (50 100)))
                  (((:fill 1) (:fill 1) (:fill 1) (:length 50) (:length 50)) ((0 0) (0 0) (0 0) (0 50) (50 100)))
                  (((:fill 1) (:fill 1) (:fill 1) (:length 75) (:length 50)) ((0 0) (0 0) (0 0) (0 75) (75 100)))
                  (((:fill 1) (:fill 1) (:fill 1) (:min 50) (:max 50)) ((0 0) (0 0) (0 0) (0 50) (50 100)))
                  (((:fill 1) (:fill 1) (:fill 1) (:ratio 1 1)) ((0 0) (0 0) (0 0) (0 100)))
                  (((:fill 1) (:fill 1) (:fill 1) (:percentage 100)) ((0 0) (0 0) (0 0) (0 100)))
                  ))
    (destructuring-bind (constraints expected) case
      (is (equal expected (ranges :legacy constraints 100)) "~S" case))))

(test split-percentage-parameterized
  (dolist (case '(
                  (((:min 0) (:percentage 20)) ((0 80) (80 100)))
                  (((:max 0) (:percentage 20)) ((0 0) (0 100)))
                  ))
    (destructuring-bind (constraints expected) case
      (is (equal expected (ranges :legacy constraints 100)) "~S" case))))

(test split-min-max
  (dolist (case '(
                  (((:max 100) (:min 0)) ((0 100) (100 100)))
                  (((:min 0) (:max 100)) ((0 0) (0 100)))
                  (((:length 65535) (:min 10)) ((0 90) (90 100)))
                  (((:min 10) (:length 65535)) ((0 10) (10 100)))
                  (((:length 0) (:max 10)) ((0 90) (90 100)))
                  (((:max 10) (:length 0)) ((0 10) (10 100)))
                  ))
    (destructuring-bind (constraints expected) case
      (is (equal expected (ranges :legacy constraints 100)) "~S" case))))

(test split-flex-constraint
  (dolist (case '(
                  (((:length 50)) ((0 100)) :legacy)
                  (((:length 50)) ((0 50)) :start)
                  (((:length 50)) ((50 100)) :end)
                  (((:length 50)) ((25 75)) :center)
                  (((:ratio 1 2)) ((0 100)) :legacy)
                  (((:ratio 1 2)) ((0 50)) :start)
                  (((:ratio 1 2)) ((50 100)) :end)
                  (((:ratio 1 2)) ((25 75)) :center)
                  (((:percentage 50)) ((0 100)) :legacy)
                  (((:percentage 50)) ((0 50)) :start)
                  (((:percentage 50)) ((50 100)) :end)
                  (((:percentage 50)) ((25 75)) :center)
                  (((:min 50)) ((0 100)) :legacy)
                  (((:min 50)) ((0 100)) :start)
                  (((:min 50)) ((0 100)) :end)
                  (((:min 50)) ((0 100)) :center)
                  (((:max 50)) ((0 100)) :legacy)
                  (((:max 50)) ((0 50)) :start)
                  (((:max 50)) ((50 100)) :end)
                  (((:max 50)) ((25 75)) :center)
                  (((:min 1)) ((0 100)) :space-between)
                  (((:max 20)) ((0 100)) :space-between)
                  (((:length 20)) ((0 100)) :space-between)
                  (((:length 25) (:length 25)) ((0 25) (25 100)) :legacy)
                  (((:length 25) (:length 25)) ((0 25) (25 50)) :start)
                  (((:length 25) (:length 25)) ((25 50) (50 75)) :center)
                  (((:length 25) (:length 25)) ((50 75) (75 100)) :end)
                  (((:length 25) (:length 25)) ((0 25) (75 100)) :space-between)
                  (((:length 25) (:length 25)) ((17 42) (58 83)) :space-evenly)
                  (((:length 25) (:length 25)) ((13 38) (63 88)) :space-around)
                  (((:percentage 25) (:percentage 25)) ((0 25) (25 100)) :legacy)
                  (((:percentage 25) (:percentage 25)) ((0 25) (25 50)) :start)
                  (((:percentage 25) (:percentage 25)) ((25 50) (50 75)) :center)
                  (((:percentage 25) (:percentage 25)) ((50 75) (75 100)) :end)
                  (((:percentage 25) (:percentage 25)) ((0 25) (75 100)) :space-between)
                  (((:percentage 25) (:percentage 25)) ((17 42) (58 83)) :space-evenly)
                  (((:percentage 25) (:percentage 25)) ((13 38) (63 88)) :space-around)
                  (((:min 25) (:min 25)) ((0 25) (25 100)) :legacy)
                  (((:min 25) (:min 25)) ((0 50) (50 100)) :start)
                  (((:min 25) (:min 25)) ((0 50) (50 100)) :center)
                  (((:min 25) (:min 25)) ((0 50) (50 100)) :end)
                  (((:min 25) (:min 25)) ((0 50) (50 100)) :space-between)
                  (((:min 25) (:min 25)) ((0 50) (50 100)) :space-evenly)
                  (((:min 25) (:min 25)) ((0 50) (50 100)) :space-around)
                  (((:max 25) (:max 25)) ((0 25) (25 100)) :legacy)
                  (((:max 25) (:max 25)) ((0 25) (25 50)) :start)
                  (((:max 25) (:max 25)) ((25 50) (50 75)) :center)
                  (((:max 25) (:max 25)) ((50 75) (75 100)) :end)
                  (((:max 25) (:max 25)) ((0 25) (75 100)) :space-between)
                  (((:max 25) (:max 25)) ((17 42) (58 83)) :space-evenly)
                  (((:max 25) (:max 25)) ((13 38) (63 88)) :space-around)
                  (((:length 25) (:length 25) (:length 25)) ((0 25) (38 63) (75 100)) :space-between)
                  (((:length 50)) ((0 100)) :legacy)
                  (((:length 50)) ((0 50)) :start)
                  (((:length 50)) ((50 100)) :end)
                  (((:length 50)) ((25 75)) :center)
                  (((:length 50)) ((0 100)) :space-between)
                  (((:length 50)) ((25 75)) :space-evenly)
                  (((:length 50)) ((25 75)) :space-around)
                  ))
    (destructuring-bind (constraints expected flex) case
      (is (equal expected (ranges flex constraints 100)) "~S" case))))

(test split-flex-overlap
  (dolist (case '(
                  (((0 20) (20 20) (40 20)) ((:length 20) (:length 20) (:length 20)) :start 0)
                  (((0 20) (19 20) (38 20)) ((:length 20) (:length 20) (:length 20)) :start -1)
                  (((21 20) (40 20) (59 20)) ((:length 20) (:length 20) (:length 20)) :center -1)
                  (((42 20) (61 20) (80 20)) ((:length 20) (:length 20) (:length 20)) :end -1)
                  (((0 20) (19 20) (38 62)) ((:length 20) (:length 20) (:length 20)) :legacy -1)
                  (((0 20) (40 20) (80 20)) ((:length 20) (:length 20) (:length 20)) :space-between -1)
                  (((10 20) (40 20) (70 20)) ((:length 20) (:length 20) (:length 20)) :space-evenly -1)
                  (((7 20) (40 20) (73 20)) ((:length 20) (:length 20) (:length 20)) :space-around -1)
                  ))
    (destructuring-bind (expected constraints flex spacing) case
      (is (equal expected (x-widths flex constraints 100 spacing)) "~S" case))))

(test split-flex-spacing
  (dolist (case '(
                  (((0 20) (20 20) (40 20)) ((:length 20) (:length 20) (:length 20)) :start 0)
                  (((0 20) (22 20) (44 20)) ((:length 20) (:length 20) (:length 20)) :start 2)
                  (((18 20) (40 20) (62 20)) ((:length 20) (:length 20) (:length 20)) :center 2)
                  (((36 20) (58 20) (80 20)) ((:length 20) (:length 20) (:length 20)) :end 2)
                  (((0 20) (22 20) (44 56)) ((:length 20) (:length 20) (:length 20)) :legacy 2)
                  (((0 20) (40 20) (80 20)) ((:length 20) (:length 20) (:length 20)) :space-between 2)
                  (((10 20) (40 20) (70 20)) ((:length 20) (:length 20) (:length 20)) :space-evenly 2)
                  (((7 20) (40 20) (73 20)) ((:length 20) (:length 20) (:length 20)) :space-around 2)
                  ))
    (destructuring-bind (expected constraints flex spacing) case
      (is (equal expected (x-widths flex constraints 100 spacing)) "~S" case))))

(test split-constraint-specification-tests-for-priority-with-spacing
  (dolist (case '(
                  (((0 20) (20 20) (40 20)) ((:length 20) (:length 20) (:length 20)) :start 0)
                  (((18 20) (40 20) (62 20)) ((:length 20) (:length 20) (:length 20)) :center 2)
                  (((36 20) (58 20) (80 20)) ((:length 20) (:length 20) (:length 20)) :end 2)
                  (((0 20) (22 20) (44 56)) ((:length 20) (:length 20) (:length 20)) :legacy 2)
                  (((0 20) (22 20) (44 56)) ((:length 20) (:length 20) (:length 20)) :legacy 2)
                  (((10 20) (40 20) (70 20)) ((:length 20) (:length 20) (:length 20)) :space-evenly 2)
                  (((7 20) (40 20) (73 20)) ((:length 20) (:length 20) (:length 20)) :space-around 2)
                  ))
    (destructuring-bind (expected constraints flex spacing) case
      (is (equal expected (x-widths flex constraints 100 spacing)) "~S" case))))

(test split-fill-spacing
  (dolist (case '(
                  (((0 50) (50 50)) ((:fill 1) (:fill 1)) :legacy 0)
                  (((0 50) (50 50)) ((:fill 1) (:fill 1)) :space-evenly 0)
                  (((0 50) (50 50)) ((:fill 1) (:fill 1)) :space-between 0)
                  (((0 50) (50 50)) ((:fill 1) (:fill 1)) :space-around 0)
                  (((0 50) (50 50)) ((:fill 1) (:fill 1)) :start 0)
                  (((0 50) (50 50)) ((:fill 1) (:fill 1)) :center 0)
                  (((0 50) (50 50)) ((:fill 1) (:fill 1)) :end 0)
                  (((0 45) (55 45)) ((:fill 1) (:fill 1)) :legacy 10)
                  (((0 45) (55 45)) ((:fill 1) (:fill 1)) :start 10)
                  (((0 45) (55 45)) ((:fill 1) (:fill 1)) :center 10)
                  (((0 45) (55 45)) ((:fill 1) (:fill 1)) :end 10)
                  (((10 35) (55 35)) ((:fill 1) (:fill 1)) :space-evenly 10)
                  (((0 45) (55 45)) ((:fill 1) (:fill 1)) :space-between 10)
                  (((10 30) (60 30)) ((:fill 1) (:fill 1)) :space-around 10)
                  (((0 45) (45 10) (55 45)) ((:fill 1) (:length 10) (:fill 1)) :legacy 0)
                  (((0 45) (45 10) (55 45)) ((:fill 1) (:length 10) (:fill 1)) :space-evenly 0)
                  (((0 45) (45 10) (55 45)) ((:fill 1) (:length 10) (:fill 1)) :space-between 0)
                  (((0 45) (45 10) (55 45)) ((:fill 1) (:length 10) (:fill 1)) :space-around 0)
                  (((0 45) (45 10) (55 45)) ((:fill 1) (:length 10) (:fill 1)) :start 0)
                  (((0 45) (45 10) (55 45)) ((:fill 1) (:length 10) (:fill 1)) :center 0)
                  (((0 45) (45 10) (55 45)) ((:fill 1) (:length 10) (:fill 1)) :end 0)
                  (((0 35) (45 10) (65 35)) ((:fill 1) (:length 10) (:fill 1)) :legacy 10)
                  (((0 35) (45 10) (65 35)) ((:fill 1) (:length 10) (:fill 1)) :start 10)
                  (((0 35) (45 10) (65 35)) ((:fill 1) (:length 10) (:fill 1)) :center 10)
                  (((0 35) (45 10) (65 35)) ((:fill 1) (:length 10) (:fill 1)) :end 10)
                  (((10 25) (45 10) (65 25)) ((:fill 1) (:length 10) (:fill 1)) :space-evenly 10)
                  (((0 35) (45 10) (65 35)) ((:fill 1) (:length 10) (:fill 1)) :space-between 10)
                  (((10 15) (45 10) (75 15)) ((:fill 1) (:length 10) (:fill 1)) :space-around 10)
                  ))
    (destructuring-bind (expected constraints flex spacing) case
      (is (equal expected (x-widths flex constraints 100 spacing)) "~S" case))))

(test split-fill-overlap
  (dolist (case '(
                  (((0 55) (45 55)) ((:fill 1) (:fill 1)) :legacy -10)
                  (((0 50) (50 50)) ((:fill 1) (:fill 1)) :space-around -10)
                  (((0 55) (45 55)) ((:fill 1) (:fill 1)) :space-between -10)
                  (((0 55) (45 55)) ((:fill 1) (:fill 1)) :start -10)
                  (((0 55) (45 55)) ((:fill 1) (:fill 1)) :center -10)
                  (((0 55) (45 55)) ((:fill 1) (:fill 1)) :end -10)
                  (((0 50) (50 50)) ((:fill 1) (:fill 1)) :space-evenly -10)
                  (((0 51) (50 50)) ((:fill 1) (:fill 1)) :legacy -1)
                  (((0 51) (50 50)) ((:fill 1) (:fill 1)) :start -1)
                  (((0 51) (50 50)) ((:fill 1) (:fill 1)) :center -1)
                  (((0 51) (50 50)) ((:fill 1) (:fill 1)) :end -1)
                  (((0 50) (50 50)) ((:fill 1) (:fill 1)) :space-around -1)
                  (((0 51) (50 50)) ((:fill 1) (:fill 1)) :space-between -1)
                  (((0 50) (50 50)) ((:fill 1) (:fill 1)) :space-evenly -1)
                  (((0 55) (45 10) (45 55)) ((:fill 1) (:length 10) (:fill 1)) :legacy -10)
                  (((0 45) (45 10) (55 45)) ((:fill 1) (:length 10) (:fill 1)) :space-around -10)
                  (((0 55) (45 10) (45 55)) ((:fill 1) (:length 10) (:fill 1)) :space-between -10)
                  (((0 55) (45 10) (45 55)) ((:fill 1) (:length 10) (:fill 1)) :start -10)
                  (((0 55) (45 10) (45 55)) ((:fill 1) (:length 10) (:fill 1)) :center -10)
                  (((0 55) (45 10) (45 55)) ((:fill 1) (:length 10) (:fill 1)) :end -10)
                  (((0 45) (45 10) (55 45)) ((:fill 1) (:length 10) (:fill 1)) :space-evenly -10)
                  (((0 46) (45 10) (54 46)) ((:fill 1) (:length 10) (:fill 1)) :legacy -1)
                  (((0 46) (45 10) (54 46)) ((:fill 1) (:length 10) (:fill 1)) :start -1)
                  (((0 46) (45 10) (54 46)) ((:fill 1) (:length 10) (:fill 1)) :center -1)
                  (((0 46) (45 10) (54 46)) ((:fill 1) (:length 10) (:fill 1)) :end -1)
                  (((0 45) (45 10) (55 45)) ((:fill 1) (:length 10) (:fill 1)) :space-around -1)
                  (((0 46) (45 10) (54 46)) ((:fill 1) (:length 10) (:fill 1)) :space-between -1)
                  (((0 45) (45 10) (55 45)) ((:fill 1) (:length 10) (:fill 1)) :space-evenly -1)
                  ))
    (destructuring-bind (expected constraints flex spacing) case
      (is (equal expected (x-widths flex constraints 100 spacing)) "~S" case))))

(test split-flex-spacing-lower-priority-than-user-spacing
  (dolist (case '(
                  (((0 10) (90 10)) ((:length 10) (:length 10)) :center 80)
                  ))
    (destructuring-bind (expected constraints flex spacing) case
      (is (equal expected (x-widths flex constraints 100 spacing)) "~S" case))))

(test split-constraint-specification-tests-for-priority
  (dolist (case '(
                  (((0 25) (25 75)) ((:length 25) (:length 25)))
                  (((0 25) (25 75)) ((:length 25) (:percentage 25)))
                  (((0 75) (75 25)) ((:percentage 25) (:length 25)))
                  (((0 75) (75 25)) ((:min 25) (:percentage 25)))
                  (((0 25) (25 75)) ((:percentage 25) (:min 25)))
                  (((0 25) (25 75)) ((:min 25) (:percentage 100)))
                  (((0 75) (75 25)) ((:percentage 100) (:min 25)))
                  (((0 25) (25 75)) ((:max 75) (:percentage 75)))
                  (((0 75) (75 25)) ((:percentage 75) (:max 75)))
                  (((0 25) (25 75)) ((:max 25) (:percentage 25)))
                  (((0 75) (75 25)) ((:percentage 25) (:max 25)))
                  (((0 25) (25 75)) ((:length 25) (:ratio 1 4)))
                  (((0 75) (75 25)) ((:ratio 1 4) (:length 25)))
                  (((0 25) (25 75)) ((:percentage 25) (:ratio 1 4)))
                  (((0 75) (75 25)) ((:ratio 1 4) (:percentage 25)))
                  (((0 25) (25 75)) ((:ratio 1 4) (:fill 25)))
                  (((0 75) (75 25)) ((:fill 25) (:ratio 1 4)))
                  ))
    (destructuring-bind (expected constraints) case
      (is (equal expected (x-widths :legacy constraints 100 0)) "~S" case))))

(test split-fill-vs-flex
  (dolist (case '(
                  (((0 10) (10 80) (90 10)) ((:length 10) (:fill 1) (:length 10)) :legacy)
                  (((0 10) (90 10)) ((:length 10) (:length 10)) :space-between)
                  (((0 27) (27 10) (37 26) (63 10) (73 27)) ((:fill 1) (:length 10) (:fill 1) (:length 10) (:fill 1)) :legacy)
                  (((27 10) (63 10)) ((:length 10) (:length 10)) :space-evenly)
                  (((0 10) (10 10) (20 80)) ((:length 10) (:length 10) (:fill 1)) :legacy)
                  (((0 10) (10 10)) ((:length 10) (:length 10)) :start)
                  (((0 80) (80 10) (90 10)) ((:fill 1) (:length 10) (:length 10)) :legacy)
                  (((80 10) (90 10)) ((:length 10) (:length 10)) :end)
                  (((0 40) (40 10) (50 10) (60 40)) ((:fill 1) (:length 10) (:length 10) (:fill 1)) :legacy)
                  (((40 10) (50 10)) ((:length 10) (:length 10)) :center)
                  (((20 10) (70 10)) ((:length 10) (:length 10)) :space-around)
                  ))
    (destructuring-bind (expected constraints flex) case
      (is (equal expected (x-widths flex constraints 100 0)) "~S" case))))

(test split-legacy-vs-default
  (dolist (case '(
                  (((0 90) (90 10)) ((:min 10) (:length 10)) :legacy)
                  (((0 90) (90 10)) ((:min 10) (:length 10)) :start)
                  (((0 10) (10 90)) ((:min 10) (:percentage 100)) :legacy)
                  (((0 10) (10 90)) ((:min 10) (:percentage 100)) :start)
                  (((0 50) (50 50)) ((:percentage 50) (:percentage 50)) :legacy)
                  (((0 50) (50 50)) ((:percentage 50) (:percentage 50)) :start)
                  ))
    (destructuring-bind (expected constraints flex) case
      (is (equal expected (x-widths flex constraints 100 0)) "~S" case))))

(test split-with-spacers-no-spacing
  (dolist (case '(
                  (((0 0) (10 0) (100 0)) ((:length 10) (:length 10)) :legacy)
                  (((0 0) (10 80) (100 0)) ((:length 10) (:length 10)) :space-between)
                  (((0 27) (37 26) (73 27)) ((:length 10) (:length 10)) :space-evenly)
                  (((0 20) (30 40) (80 20)) ((:length 10) (:length 10)) :space-around)
                  (((0 0) (10 0) (20 80)) ((:length 10) (:length 10)) :start)
                  (((0 40) (50 0) (60 40)) ((:length 10) (:length 10)) :center)
                  (((0 80) (90 0) (100 0)) ((:length 10) (:length 10)) :end)
                  ))
    (destructuring-bind (expected constraints flex) case
      (is (equal expected (spacer-x-widths flex constraints 100 0)) "~S" case))))

(test split-with-spacers-and-spacing
  (dolist (case '(
                  (((0 0) (10 5) (100 0)) ((:length 10) (:length 10)) :legacy 5)
                  (((0 0) (10 80) (100 0)) ((:length 10) (:length 10)) :space-between 5)
                  (((0 27) (37 26) (73 27)) ((:length 10) (:length 10)) :space-evenly 5)
                  (((0 20) (30 40) (80 20)) ((:length 10) (:length 10)) :space-around 5)
                  (((0 0) (10 5) (25 75)) ((:length 10) (:length 10)) :start 5)
                  (((0 38) (48 5) (63 37)) ((:length 10) (:length 10)) :center 5)
                  (((0 75) (85 5) (100 0)) ((:length 10) (:length 10)) :end 5)
                  ))
    (destructuring-bind (expected constraints flex spacing) case
      (is (equal expected (spacer-x-widths flex constraints 100 spacing)) "~S" case))))

(test split-with-spacers-and-overlap
  (dolist (case '(
                  (((0 0) (10 0) (100 0)) ((:length 10) (:length 10)) :legacy -1)
                  (((0 0) (10 80) (100 0)) ((:length 10) (:length 10)) :space-between -1)
                  (((0 27) (37 26) (73 27)) ((:length 10) (:length 10)) :space-evenly -1)
                  (((0 20) (30 40) (80 20)) ((:length 10) (:length 10)) :space-around -1)
                  (((0 0) (10 0) (19 81)) ((:length 10) (:length 10)) :start -1)
                  (((0 41) (51 0) (60 40)) ((:length 10) (:length 10)) :center -1)
                  (((0 81) (91 0) (100 0)) ((:length 10) (:length 10)) :end -1)
                  ))
    (destructuring-bind (expected constraints flex spacing) case
      (is (equal expected (spacer-x-widths flex constraints 100 spacing)) "~S" case))))

(test split-with-spacers-and-too-much-spacing
  (dolist (case '(
                  (((0 0) (0 100) (100 0)) ((:length 10) (:length 10)) :legacy 200)
                  (((0 0) (0 100) (100 0)) ((:length 10) (:length 10)) :space-between 200)
                  (((0 33) (33 34) (67 33)) ((:length 10) (:length 10)) :space-evenly 200)
                  (((0 25) (25 50) (75 25)) ((:length 10) (:length 10)) :space-around 200)
                  (((0 0) (0 100) (100 0)) ((:length 10) (:length 10)) :start 200)
                  (((0 0) (0 100) (100 0)) ((:length 10) (:length 10)) :center 200)
                  (((0 0) (0 100) (100 0)) ((:length 10) (:length 10)) :end 200)
                  ))
    (destructuring-bind (expected constraints flex spacing) case
      (is (equal expected (spacer-x-widths flex constraints 100 spacing)) "~S" case))))

;;; Cache, areas and margins

(defun call-with-fresh-layout-cache (size function)
  "Call FUNCTION with an empty layout cache of SIZE entries, restoring the cache size after."
  (let ((original (layout-cache-size)))
    (unwind-protect
         (progn (clear-layout-cache)
                (setf (layout-cache-size) size)
                (funcall function))
      (setf (layout-cache-size) original)
      (clear-layout-cache))))

(test layout-cache-returns-same-results
  (call-with-fresh-layout-cache 4 (lambda ()
    (let* ((layout (layout :horizontal '((:fill 1) (:length 10) (:fill 2))))
           (area (rect 0 0 100 1))
           (first (split layout area))
           (second (split layout area)))
      (is (equalp first second))
      (is (equalp (list (rect 0 0 30 1) (rect 30 0 10 1) (rect 40 0 60 1)) first))))))

(test layout-cache-results-can-be-modified-freely
  (call-with-fresh-layout-cache 4 (lambda ()
    (let* ((layout (layout :horizontal '((:length 3) (:min 0))))
           (area (rect 0 0 10 1))
           (first (split layout area)))
      (setf (first first) nil)
      (is (equalp (list (rect 0 0 3 1) (rect 3 0 7 1)) (split layout area)))))))

(test layout-cache-evicts-least-recently-used
  (call-with-fresh-layout-cache 2 (lambda ()
    (let ((layout (layout :horizontal '((:length 3) (:min 0)))))
      (dolist (width '(10 11 12 13))
        (is (equalp (list (rect 0 0 3 1) (rect 3 0 (- width 3) 1))
                    (split layout (rect 0 0 width 1)))))
      ;; Results stay right whether they come from the cache or from the solver.
      (dolist (width '(10 13 12 11 10))
        (is (equalp (list (rect 0 0 3 1) (rect 3 0 (- width 3) 1))
                    (split layout (rect 0 0 width 1)))))))))

(test layout-cache-off
  (call-with-fresh-layout-cache 0 (lambda ()
    (is (= 0 (layout-cache-size)))
    (let ((layout (layout :vertical '((:length 1) (:min 0)))))
      (is (equalp (list (rect 0 0 5 1) (rect 0 1 5 4)) (split layout (rect 0 0 5 5))))
      (is (equalp (list (rect 0 0 5 1) (rect 0 1 5 4)) (split layout (rect 0 0 5 5)))))
    (clear-layout-cache))))

(test layout-cache-distinguishes-layouts
  (call-with-fresh-layout-cache 8 (lambda ()
    (let ((area (rect 0 0 100 1)))
      (flet ((xs (layout) (mapcar #'rect-x (split layout area))))
        (is (equal '(0 20) (xs (layout :horizontal '(20 20)))))
        (is (equal '(60 80) (xs (layout :horizontal '(20 20) :flex :end))))
        (is (equal '(0 21) (xs (layout :horizontal '(20 20) :spacing 1))))
        (is (equal '(0 19) (xs (layout :horizontal '(20 20) :spacing -1))))
        (is (equal '(1 21) (xs (layout :horizontal '(20 20) :horizontal-margin 1))))
        (is (equal '(0 20) (xs (layout :horizontal '(20 20))))))))))

(test layout-areas
  (let ((areas (layout-areas (layout :horizontal '((:percentage 50) (:percentage 50)))
                             (rect 0 0 2 1))))
    (destructuring-bind (a b) areas
      (is (equalp (rect 0 0 1 1) a))
      (is (equalp (rect 1 0 1 1) b)))))

(test layout-areas-invalid-number-of-rects
  (let ((layout (layout :horizontal '((:percentage 50) (:percentage 50)))))
    (signals error (layout-areas layout (rect 0 0 2 1) 3))
    (is (= 2 (length (layout-areas layout (rect 0 0 2 1) 2))))
    (is (null (layout-try-areas layout (rect 0 0 2 1) 3)))
    (is (= 2 (length (layout-try-areas layout (rect 0 0 2 1) 2))))
    (is (search "expected 3, found 2"
                (handler-case (layout-areas layout (rect 0 0 2 1) 3)
                  (error (condition) (princ-to-string condition)))))))

(test layout-spacers
  (let ((layout (layout :horizontal '(10 10) :flex :space-between)))
    (is (equalp (list (rect 0 0 0 1) (rect 10 0 80 1) (rect 100 0 0 1))
                (layout-spacers layout (rect 0 0 100 1) 3)))
    (signals error (layout-spacers layout (rect 0 0 100 1) 2))))

(test layout-margin-shrinks-the-area
  (is (equalp (list (rect 2 3 6 1) (rect 2 4 6 5))
              (split (layout :vertical '((:length 1) (:min 0)) :margin (margin 2 3))
                     (rect 0 0 10 12))))
  (is (equalp (list (rect 4 0 2 10))
              (split (layout :horizontal '((:length 2)) :horizontal-margin 1 :flex :center)
                     (rect 3 0 4 10)))))

(test layout-vertical-direction
  (is (equalp (list (rect 0 0 10 3) (rect 0 3 10 2) (rect 0 5 10 5))
              (split (layout :vertical '((:length 3) (:length 2) (:fill 1))) (rect 0 0 10 10))))
  (is (equalp (list (rect 7 2 10 3) (rect 7 5 10 7))
              (split (layout :vertical '((:length 3) (:fill 1))) (rect 7 2 10 10)))))

(test layout-no-constraints
  (multiple-value-bind (segments spacers)
      (split-with-spacers (layout :horizontal '()) (rect 0 0 10 1))
    (is (null segments))
    (is (equalp (list (rect 0 0 10 1)) spacers))))

(test layout-ratio-with-zero-denominator
  (is (equalp (list (rect 0 0 10 1)) (split (layout :horizontal '((:ratio 1 0))) (rect 0 0 10 1))))
  (is (equalp (list (rect 0 0 0 1)) (split (layout :horizontal '((:ratio 0 0))) (rect 0 0 10 1)))))

(test layout-fill-with-huge-area
  (let ((rects (split (layout :horizontal '((:fill 1) (:fill 1))) (rect 0 0 +u16-max+ 1))))
    (is (= +u16-max+ (reduce #'+ rects :key #'rect-width)))))
