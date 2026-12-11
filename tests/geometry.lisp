;;;; tests/geometry.lisp
;;;;
;;;; Ported from ratatui-core/src/layout/{position,size,margin,offset,direction,rect}.rs
;;;; and rect/{iter,ops}.rs. The tests that use layouts (centered, layout, split) are at the end.

(in-package #:tuilisp/tests)

(def-suite geometry :in tuilisp)
(in-suite geometry)

;;; Position

(test position-new
  (let ((p (pos 1 2)))
    (is (= 1 (pos-x p)))
    (is (= 2 (pos-y p)))
    (is (equalp (pos 1 2) p))))

(test position-from-rect
  (is (equalp (pos 1 2) (pos-from-rect (rect 1 2 3 4)))))

(test position-to-string
  (is (string= "(1, 2)" (princ-to-string (pos 1 2)))))

(test position-offset-moves-position
  (is (equalp (pos 7 10) (pos-offset (pos 2 3) (offset 5 7)))))

(test position-offset-clamps-to-bounds
  (is (equalp (pos-max) (pos-offset (pos 1 1) (offset-max)))))

(test position-add-and-subtract-offset
  (is (equalp (pos 2 0)
              (pos-subtract-offset (pos-offset (pos 10 10) (offset -3 4)) (offset 5 20)))))

(test position-add-assign-and-sub-assign-offset
  (let ((p (pos 5 5)))
    (setf p (pos-offset p (offset 2 3)))
    (setf p (pos-subtract-offset p (offset 10 1)))
    (is (equalp (pos 0 7) p))))

;;; Size

(test size-new
  (let ((s (size 10 20)))
    (is (= 10 (size-width s)))
    (is (= 20 (size-height s)))))

(test size-from-rect
  (let ((s (size-from-rect (rect 0 0 10 20))))
    (is (= 10 (size-width s)))
    (is (= 20 (size-height s)))))

(test size-display
  (is (string= "10x20" (princ-to-string (size 10 20)))))

(test size-area
  (is (= 200 (size-area (size 10 20))))
  (is (= 0 (size-area (size 0 0))))
  (is (= 4294836225 (size-area (size +u16-max+ +u16-max+)))))

;;; Margin

(test margin-to-string
  (is (string= "1x2" (princ-to-string (margin 1 2)))))

(test margin-new
  (let ((m (margin 1 2)))
    (is (= 1 (margin-horizontal m)))
    (is (= 2 (margin-vertical m)))))

(test margin-from-one-value
  (is (equalp (margin 5 5) (margin 5))))

;;; Offset

(test offset-new-sets-components
  (let ((o (offset -3 7)))
    (is (= -3 (offset-x o)))
    (is (= 7 (offset-y o)))))

(test offset-constants-match-expected-values
  (is (equalp (offset 0 0) (offset-zero)))
  (is (equalp (offset (- (expt 2 31)) (- (expt 2 31))) (offset-min)))
  (is (equalp (offset (1- (expt 2 31)) (1- (expt 2 31))) (offset-max))))

(test offset-from-position-converts-coordinates
  (is (equalp (offset 4 9) (pos-to-offset (pos 4 9)))))

;;; Direction

(test direction-perpendicular
  (is (eq :vertical (direction-perpendicular :horizontal)))
  (is (eq :horizontal (direction-perpendicular :vertical))))

;;; Rect

(test rect-to-string
  (is (string= "3x4+1+2" (princ-to-string (rect 1 2 3 4)))))

(test rect-new
  (let ((r (rect 1 2 3 4)))
    (is (equal '(1 2 3 4) (list (rect-x r) (rect-y r) (rect-width r) (rect-height r))))))

(test rect-area
  (is (= 12 (rect-area (rect 1 2 3 4)))))

(test rect-is-empty
  (is (not (rect-empty-p (rect 1 2 3 4))))
  (is (rect-empty-p (rect 1 2 0 4)))
  (is (rect-empty-p (rect 1 2 3 0))))

(test rect-edges
  (is (= 1 (rect-left (rect 1 2 3 4))))
  (is (= 4 (rect-right (rect 1 2 3 4))))
  (is (= 2 (rect-top (rect 1 2 3 4))))
  (is (= 6 (rect-bottom (rect 1 2 3 4)))))

(test rect-inner
  (is (equalp (rect 2 4 1 0) (rect-inner (rect 1 2 3 4) (margin 1 2)))))

(test rect-outer
  ;; enough space to grow on all sides
  (is (equalp (rect 80 170 50 80) (rect-outer (rect 100 200 10 20) (margin 20 30))))
  ;; left / top saturation truncates the size
  (is (equalp (rect 0 0 40 70) (rect-outer (rect 10 20 10 20) (margin 20 30))))
  ;; right / bottom saturation truncates the size
  (is (equalp (rect (- +u16-max+ 40) (- +u16-max+ 70) 40 70)
              (rect-outer (rect (- +u16-max+ 20) (- +u16-max+ 40) 10 20) (margin 20 30)))))

(test rect-offset
  (is (equalp (rect 6 8 3 4) (rect-offset (rect 1 2 3 4) (offset 5 6)))))

(test rect-negative-offset
  (is (equalp (rect 2 2 3 4) (rect-offset (rect 4 3 3 4) (offset -2 -1)))))

(test rect-negative-offset-saturate
  (is (equalp (rect 0 0 3 4) (rect-offset (rect 1 2 3 4) (offset -5 -6)))))

(test rect-offset-saturate-max
  ;; going past +U16-MAX+ keeps the size
  (is (equalp (rect (- +u16-max+ 100) (- +u16-max+ 100) 100 100)
              (rect-offset (rect (- +u16-max+ 500) (- +u16-max+ 500) 100 100)
                           (offset 1000 1000)))))

(test rect-union
  (is (equalp (rect 1 2 5 6) (rect-union (rect 1 2 3 4) (rect 2 3 4 5)))))

(test rect-intersection
  (is (equalp (rect 2 3 2 3) (rect-intersection (rect 1 2 3 4) (rect 2 3 4 5)))))

(test rect-intersection-underflow
  (is (equalp (rect 4 4 0 0) (rect-intersection (rect 1 1 2 2) (rect 4 4 2 2)))))

(test rect-intersects
  (is (rect-intersects-p (rect 1 2 3 4) (rect 2 3 4 5)))
  (is (not (rect-intersects-p (rect 1 2 3 4) (rect 5 6 7 8)))))

(test rect-mutual-intersect
  (do-cases ((a b)
             ((rect 0 0 10 10) (rect 10 10 20 20))  ; corner
             ((rect 0 0 10 10) (rect 10 0 20 10))   ; edge
             ((rect 0 0 10 10) (rect 11 11 20 20))  ; no intersection
             ((rect 0 0 20 20) (rect 5 5 10 10)))   ; contains
    (is (equalp (rect-intersection a b) (rect-intersection b a)))
    (is (eq (rect-intersects-p a b) (rect-intersects-p b a)))))

(test rect-contains
  ;; the bounds of this rect are x: [1..=3], y: [2..=5]
  (do-cases ((p expected)
             ((pos 1 2) t)     ; inside top left
             ((pos 3 2) t)     ; inside top right
             ((pos 1 5) t)     ; inside bottom left
             ((pos 3 5) t)     ; inside bottom right
             ((pos 0 2) nil)   ; outside left
             ((pos 4 2) nil)   ; outside right
             ((pos 1 1) nil)   ; outside top
             ((pos 1 6) nil)   ; outside bottom
             ((pos 0 1) nil)   ; outside top left
             ((pos 4 6) nil))  ; outside bottom right
    (is (eq expected (rect-contains-p (rect 1 2 3 4) p))
        "rect 1 2 3 4 contains ~A: expected ~A" p expected)))

(test rect-size-truncation
  (let ((r (rect (- +u16-max+ 100) (- +u16-max+ 1000) 200 2000)))
    (is (= 100 (rect-width r)))
    (is (= 1000 (rect-height r)))))

(test rect-size-preservation
  (let ((r (rect (- +u16-max+ 100) (- +u16-max+ 1000) 100 1000)))
    (is (= 100 (rect-width r)))
    (is (= 1000 (rect-height r)))))

(test rect-resize-updates-size
  (is (equalp (rect 10 20 30 40) (rect-resize (rect 10 20 5 5) (size 30 40)))))

(test rect-resize-clamps-at-bounds
  (is (equalp (rect (- +u16-max+ 2) (- +u16-max+ 3) 2 3)
              (rect-resize (rect (- +u16-max+ 2) (- +u16-max+ 3) 1 1) (size 10 10)))))

(test rect-clamp
  (do-cases ((r expected)
             ((rect 20 20 10 10) (rect 20 20 10 10))     ; inside
             ((rect 5 5 10 10) (rect 10 10 10 10))       ; up left
             ((rect 20 5 10 10) (rect 20 10 10 10))      ; up
             ((rect 105 5 10 10) (rect 100 10 10 10))    ; up right
             ((rect 5 20 10 10) (rect 10 20 10 10))      ; left
             ((rect 105 20 10 10) (rect 100 20 10 10))   ; right
             ((rect 5 105 10 10) (rect 10 100 10 10))    ; down left
             ((rect 20 105 10 10) (rect 20 100 10 10))   ; down
             ((rect 105 105 10 10) (rect 100 100 10 10)) ; down right
             ((rect 5 20 200 10) (rect 10 20 100 10))    ; too wide
             ((rect 20 5 10 200) (rect 20 10 10 100))    ; too tall
             ((rect 0 0 200 200) (rect 10 10 100 100)))  ; too large
    (is (equalp expected (rect-clamp r (rect 10 10 100 100))))))

(test rect-rows
  (is (equalp (list (rect 0 0 3 1) (rect 0 1 3 1))
              (rect-rows (rect 0 0 3 2))))
  (is (equalp (list (rect 0 2 2 1) (rect 0 1 2 1) (rect 0 0 2 1))
              (reverse (rect-rows (rect 0 0 2 3))))))

(test rect-columns
  (is (equalp (list (rect 0 0 1 2) (rect 1 0 1 2) (rect 2 0 1 2))
              (rect-columns (rect 0 0 3 2))))
  (is (equalp (list (rect 2 0 1 2) (rect 1 0 1 2) (rect 0 0 1 2))
              (reverse (rect-columns (rect 0 0 3 2))))))

(test rect-columns-max-and-min
  ;; 65535 columns: the last one starts at 65534
  (let ((columns (rect-columns (rect 0 0 +u16-max+ 1))))
    (is (= +u16-max+ (length columns)))
    (is (equalp (rect (1- +u16-max+) 0 1 1) (car (last columns))))
    (is (equalp (rect 0 0 1 1) (first columns)))))

(test rect-positions
  (is (equalp (list (pos 0 0) (pos 1 0) (pos 0 1) (pos 1 1))
              (rect-positions (rect 0 0 2 2))))
  (is (null (rect-positions (rect 0 0 0 1))))
  (is (null (rect-positions (rect 0 0 1 0))))
  (is (null (rect-positions (rect 0 0 0 0)))))

(test do-rect-positions
  (let ((seen '()))
    (do-rect-positions ((x y) (rect 3 4 2 2))
      (push (list x y) seen))
    (is (equal '((3 4) (4 4) (3 5) (4 5)) (nreverse seen)))))

(test rect-as-position-and-size
  (is (equalp (pos 1 2) (rect-pos (rect 1 2 3 4))))
  (is (equalp (size 3 4) (rect-size (rect 1 2 3 4)))))

(test rect-from-position-and-size
  (is (equalp (rect 1 2 3 4) (rect-from-pos-size (pos 1 2) (size 3 4))))
  (is (equalp (rect 0 0 3 4) (rect-from-size (size 3 4)))))

;;; Rect and offset arithmetic (rect/ops.rs)

(test rect-add-offset
  (do-cases ((r o expected)
             ((rect 3 4 5 6) (offset-zero) (rect 3 4 5 6))
             ((rect 3 4 5 6) (offset 1 2) (rect 4 6 5 6))
             ((rect 3 4 5 6) (offset -1 -2) (rect 2 2 5 6))
             ((rect 3 4 5 6) (offset-min) (rect 0 0 5 6))
             ((rect 3 4 5 6) (offset-max) (rect (- +u16-max+ 5) (- +u16-max+ 6) 5 6)))
    (is (equalp expected (rect-offset r o)))))

(test rect-sub-offset
  (do-cases ((r o expected)
             ((rect 3 4 5 6) (offset-zero) (rect 3 4 5 6))
             ((rect 3 4 5 6) (offset 1 2) (rect 2 2 5 6))
             ((rect 3 4 5 6) (offset -1 -2) (rect 4 6 5 6))
             ((rect 3 4 5 6) (offset-max) (rect 0 0 5 6))
             ((rect 3 4 5 6) (offset-negate (offset-max))
              (rect (- +u16-max+ 5) (- +u16-max+ 6) 5 6))
             ;; Offset::MIN cannot be subtracted in Rust without overflow; here it saturates
             ((rect 3 4 5 6) (offset-min) (rect (- +u16-max+ 5) (- +u16-max+ 6) 5 6)))
    (is (equalp expected (rect-subtract-offset r o)))))

;;; Rect and layouts (from rect.rs)

(test rect-split
  (destructuring-bind (a b)
      (layout-areas (layout :horizontal (list (constraint-percentage 50) (constraint-percentage 50)))
                    (rect 0 0 2 1))
    (is (equalp (rect 0 0 1 1) a))
    (is (equalp (rect 1 0 1 1) b))))

(test rect-split-invalid-number-of-rects
  (let ((layout (layout :horizontal (list (constraint-percentage 50) (constraint-percentage 50)))))
    (signals error (layout-areas layout (rect 0 0 2 1) 3))))

(test rect-centered-horizontally
  (is (equalp (rect 1 0 3 5)
              (rect-centered-horizontally (rect 0 0 5 5) (constraint-length 3)))))

(test rect-centered-vertically
  (is (equalp (rect 0 2 5 1)
              (rect-centered-vertically (rect 0 0 5 5) (constraint-length 1)))))

(test rect-centered
  (is (equalp (rect 1 2 3 1)
              (rect-centered (rect 0 0 5 5) (constraint-length 3) (constraint-length 1)))))

(test rect-centered-with-ratios
  (is (equalp (rect 25 0 50 10)
              (rect-centered-horizontally (rect 0 0 100 10) (constraint-ratio 1 2))))
  (is (equalp (rect 10 20 20 30)
              (rect-centered (rect 0 0 40 70) (constraint-percentage 50) (constraint-ratio 3 7)))))

(test rect-layout
  (let ((layout (layout :horizontal (list (constraint-length 3) (constraint-min 0)))))
    (destructuring-bind (a b) (rect-layout (rect 0 0 10 10) layout)
      (is (equalp (rect 0 0 3 10) a))
      (is (equalp (rect 3 0 7 10) b)))
    (let ((areas (rect-layout (rect 0 0 10 10) layout 2)))
      (is (equalp (rect 0 0 3 10) (first areas)))
      (is (equalp (rect 3 0 7 10) (second areas))))))

(test rect-layout-invalid-number-of-rects
  (let ((layout (layout :horizontal (list (constraint-length 1)))))
    (signals error (rect-layout (rect 0 0 10 10) layout 3))))

(test rect-try-layout
  (let ((layout (layout :horizontal (list (constraint-length 3) (constraint-min 0)))))
    (destructuring-bind (a b) (rect-try-layout (rect 0 0 10 10) layout 2)
      (is (equalp (rect 0 0 3 10) a))
      (is (equalp (rect 3 0 7 10) b)))
    (is (null (rect-try-layout (rect 0 0 10 10) layout 3)))))
