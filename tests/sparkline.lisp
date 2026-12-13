;;;; tests/sparkline.lisp
;;;;
;;;; Ported from ratatui-widgets/src/sparkline.rs. The tests of the conversions from Rust's
;;;; slices, arrays and vectors (u64 and Option<u64>) become tests of lists and vectors with
;;;; integers and NIL.

(in-package #:tuilisp/tests)

(def-suite sparkline :in tuilisp)
(in-suite sparkline)

(test render-direction-strings
  (is (string= "LeftToRight" (render-direction-string :left-to-right)))
  (is (string= "RightToLeft" (render-direction-string :right-to-left)))
  (is (eq :left-to-right (parse-render-direction "LeftToRight")))
  (is (eq :right-to-left (parse-render-direction "RightToLeft")))
  (is (null (parse-render-direction ""))))

(defun sparkline-values (sparkline)
  (map 'list (lambda (item) (sparkline-bar-value (ensure-sparkline-bar item)))
       (sparkline-data sparkline)))

(test sparkline-can-be-created-from-lists-and-vectors
  (is (equal '(1 2 3) (sparkline-values (make-sparkline :data '(1 2 3)))))
  (is (equal '(1 2 3) (sparkline-values (make-sparkline :data (vector 1 2 3)))))
  (is (equal '(1 nil 3) (sparkline-values (make-sparkline :data '(1 nil 3)))))
  (is (equal '(1 nil 3) (sparkline-values (make-sparkline :data (vector 1 nil 3)))))
  (is (equal '(1 nil 3) (sparkline-values (sparkline-with (make-sparkline) :data '(1 nil 3))))))

(test sparkline-bar
  (let ((bar (make-sparkline-bar 5 :style (style :fg :red))))
    (is (eql 5 (sparkline-bar-value bar)))
    (is (equalp (style :fg :red) (sparkline-bar-style bar)))
    (is (eq bar (ensure-sparkline-bar bar))))
  (is (null (sparkline-bar-value (ensure-sparkline-bar nil))))
  (is (null (sparkline-bar-style (ensure-sparkline-bar 3))))
  (signals type-error (make-sparkline-bar -1)))

(defun render-sparkline-row (sparkline width &optional (height 1))
  "Render SPARKLINE in a buffer WIDTH by HEIGHT filled with x symbols."
  (let* ((area (rect 0 0 width height))
         (buffer (buffer-filled area (cell "x"))))
    (render sparkline area buffer)
    buffer))

(test sparkline-does-not-fail-if-max-is-zero
  (assert-buffer= (lines-buffer "   xxx")
                  (render-sparkline-row (make-sparkline :data '(0 0 0)) 6)))

(test sparkline-does-not-fail-if-max-is-set-to-zero
  (assert-buffer= (lines-buffer "   xxx")
                  (render-sparkline-row (make-sparkline :data '(0 1 2) :max 0) 6)))

(test sparkline-draws
  (assert-buffer= (lines-buffer (u " " #x2581 #x2582 #x2583 #x2584 #x2585 #x2586 #x2587 #x2588 "xxx"))
                  (render-sparkline-row (make-sparkline :data '(0 1 2 3 4 5 6 7 8)) 12)))

(test sparkline-draws-double-height
  (assert-buffer= (lines-buffer (u "     " #x2582 #x2584 #x2586 #x2588 "xxx")
                                (u " " #x2582 #x2584 #x2586 (rep #x2588 5) "xxx"))
                  (render-sparkline-row (make-sparkline :data '(0 1 2 3 4 5 6 7 8)) 12 2)))

(test sparkline-renders-the-largest-value
  (let ((buffer (buffer (rect 0 0 1 3))))
    (render (make-sparkline :data (list (1- (expt 2 64))) :max (1- (expt 2 64)))
            (buffer-area buffer) buffer)
    (assert-buffer= (lines-buffer (u #x2588) (u #x2588) (u #x2588)) buffer)))

(test sparkline-keeps-integer-precision-for-large-values
  (let ((buffer (buffer (rect 0 0 1 1))))
    (render (make-sparkline :data (list (- (expt 2 64) 2)) :max (1- (expt 2 64)))
            (buffer-area buffer) buffer)
    (assert-buffer= (lines-buffer (u #x2587)) buffer)))

(test sparkline-renders-left-to-right
  (assert-buffer= (lines-buffer (u " " #x2581 #x2582 #x2583 #x2584 #x2585 #x2586 #x2587 #x2588 "xxx"))
                  (render-sparkline-row (make-sparkline :data '(0 1 2 3 4 5 6 7 8)
                                                        :direction :left-to-right)
                                       12)))

(test sparkline-renders-right-to-left
  (assert-buffer= (lines-buffer (u "xxx" #x2588 #x2587 #x2586 #x2585 #x2584 #x2583 #x2582 #x2581 " "))
                  (render-sparkline-row (make-sparkline :data '(0 1 2 3 4 5 6 7 8)
                                                        :direction :right-to-left)
                                       12)))

(defparameter *with-absent-data* '(nil 1 2 3 4 5 6 7 8))

(test sparkline-renders-with-absent-value-style
  (let ((expected (buffer-from-lines (list (u #x2588 #x2581 #x2582 #x2583 #x2584 #x2585 #x2586 #x2587
                                                #x2588 "xxx")))))
    (buffer-set-style expected (rect 0 0 1 1) (style :fg :red))
    (assert-buffer= expected
                    (render-sparkline-row (make-sparkline :absent-value-style (style :fg :red)
                                                          :absent-value-symbol +shade-full+
                                                          :data *with-absent-data*)
                                          12))))

(test sparkline-renders-with-absent-value-style-double-height
  (let ((expected (buffer-from-lines (list (u #x2588 "    " #x2582 #x2584 #x2586 #x2588 "xxx")
                                           (u #x2588 #x2582 #x2584 #x2586 (rep #x2588 5) "xxx")))))
    (buffer-set-style expected (rect 0 0 1 2) (style :fg :red))
    (assert-buffer= expected
                    (render-sparkline-row (make-sparkline :absent-value-style (style :fg :red)
                                                          :absent-value-symbol +shade-full+
                                                          :data *with-absent-data*)
                                          12 2))))

(test sparkline-renders-with-custom-absent-value-symbol
  (assert-buffer= (lines-buffer (u "*" #x2581 #x2582 #x2583 #x2584 #x2585 #x2586 #x2587 #x2588 "xxx"))
                  (render-sparkline-row (make-sparkline :absent-value-symbol "*"
                                                        :data *with-absent-data*)
                                        12)))

(test sparkline-renders-with-custom-bar-styles
  (let ((sparkline (make-sparkline
                    :data (loop for value from 0 to 8
                                collect (make-sparkline-bar
                                         value :style (style :fg (cond ((< value 3) :red)
                                                                       ((< value 6) :green)
                                                                       (t :blue)))))))
        (expected (buffer-from-lines (list (u " " #x2581 #x2582 #x2583 #x2584 #x2585 #x2586 #x2587
                                              #x2588 "xxx")))))
    (buffer-set-style expected (rect 0 0 3 1) (style :fg :red))
    (buffer-set-style expected (rect 3 0 3 1) (style :fg :green))
    (buffer-set-style expected (rect 6 0 3 1) (style :fg :blue))
    (assert-buffer= expected (render-sparkline-row sparkline 12))))

(test sparkline-can-be-stylized
  (is (equalp (style :fg :black :bg :white :add-modifier :bold :sub-modifier :dim)
              (sparkline-style (not-dim (bold (on-white (black (make-sparkline)))))))))

(test sparkline-render-in-minimal-buffer
  (let ((buffer (buffer (rect 0 0 1 1)))
        (sparkline (make-sparkline :data '(1 2 3 4 5 6 7 8 9 10) :max 10)))
    ;; this does not fail, even if the buffer is too small to render the sparkline
    (render sparkline (buffer-area buffer) buffer)
    (assert-buffer= (lines-buffer " ") buffer)))

(test sparkline-render-in-zero-size-buffer
  (let ((buffer (buffer (rect-zero)))
        (sparkline (make-sparkline :data '(1 2 3 4 5 6 7 8 9 10) :max 10)))
    (render sparkline (buffer-area buffer) buffer)
    (is (rect-empty-p (buffer-area buffer)))))

;;; Things Ratatui does not test

(test sparkline-with-a-block-and-three-levels
  (let ((buffer (buffer (rect 0 0 6 3))))
    (render (make-sparkline :block (bordered-block) :data '(0 4 8 8) :bar-set +bar-three-levels+)
            (buffer-area buffer) buffer)
    (assert-buffer= (lines-buffer (u #x250C (rep #x2500 4) #x2510)
                                  (u #x2502 " " #x2584 #x2588 #x2588 #x2502)
                                  (u #x2514 (rep #x2500 4) #x2518))
                    buffer)))

(test sparkline-only-draws-the-values-that-fit
  ;; with a MAX, a long data vector costs nothing more than the width of the area
  (let ((data (make-array 1000000 :initial-element 5))
        (buffer (buffer (rect 0 0 3 1))))
    (setf (svref data 2) 8)
    (render (make-sparkline :data data :max 8) (buffer-area buffer) buffer)
    (assert-buffer= (lines-buffer (u #x2585 #x2585 #x2588)) buffer)))
