;;;; tests/clear.lisp
;;;;
;;;; Ported from ratatui-widgets/src/{clear,fill}.rs and the tests of the shadow in
;;;; ratatui-widgets/src/block/shadow.rs.

(in-package #:tuilisp/tests)

(def-suite clear :in tuilisp)
(in-suite clear)

(defun x-lines (count)
  (make-list count :initial-element "xxxxxxxxxxxxxxx"))

;;; Clear

(test clear-render
  (let ((buffer (buffer-from-lines (x-lines 7))))
    (render (make-clear) (rect 1 2 3 4) buffer)
    (assert-buffer= (buffer-from-lines '("xxxxxxxxxxxxxxx" "xxxxxxxxxxxxxxx" "x   xxxxxxxxxxx"
                                         "x   xxxxxxxxxxx" "x   xxxxxxxxxxx" "x   xxxxxxxxxxx"
                                         "xxxxxxxxxxxxxxx"))
                    buffer)))

(test clear-render-partially-out-of-bounds
  (let ((buffer (buffer-from-lines (x-lines 7))))
    (render (make-clear) (rect 2 0 100 100) buffer)
    (assert-buffer= (buffer-from-lines (make-list 7 :initial-element "xx             ")) buffer)))

(test clear-render-fully-out-of-bounds
  (let ((buffer (buffer-from-lines (x-lines 7))))
    (render (make-clear) (rect 100 0 100 100) buffer)
    (assert-buffer= (buffer-from-lines (x-lines 7)) buffer)))

(test clear-resets-styles-too
  (let ((buffer (buffer-filled (rect 0 0 3 1) (cell-set-style (cell "x") (style :fg :red :bg :blue)))))
    (render (make-clear) (rect 1 0 1 1) buffer)
    (is (cell= (cell) (buffer-ref buffer 1 0)))
    (is (eq :red (cell-fg (buffer-ref buffer 0 0))))))

;;; Fill

(test fill-fills-area-with-symbol-and-style
  (let ((buffer (buffer (rect 0 0 5 3)))
        (expected (buffer-from-lines '("     " " ... " "     "))))
    (render (make-fill "." :style (style :fg :red)) (rect 1 1 3 1) buffer)
    (loop for x from 1 to 3
          do (cell-set-style (buffer-ref expected x 1) (style :fg :red)))
    (assert-buffer= expected buffer)))

(test fill-clips-area-to-buffer
  (let ((buffer (buffer (rect 0 0 3 2))))
    (render (make-fill "x") (rect 1 1 100 100) buffer)
    (assert-buffer= (buffer-from-lines '("   " " xx")) buffer)))

(test fill-render-fully-out-of-bounds-is-noop
  (let ((buffer (buffer-from-lines (make-list 3 :initial-element "xxxxx"))))
    (render (make-fill ".") (rect 100 100 5 5) buffer)
    (assert-buffer= (buffer-from-lines (make-list 3 :initial-element "xxxxx")) buffer)))

(test fill-renders-with-offset-buffer-area
  ;; Buffers can have an origin that is not 0, 0
  (let ((buffer (buffer (rect 2 2 2 2)))
        (expected (buffer (rect 2 2 2 2))))
    (render (make-fill "#") (rect 0 0 4 4) buffer)
    (loop for y from 2 below 4
          do (loop for x from 2 below 4
                   do (cell-set-symbol (buffer-ref expected x y) "#")))
    (assert-buffer= expected buffer)))

(test fill-stylize-shorthand-works
  (let ((buffer (buffer (rect 0 0 2 1)))
        (expected (buffer-from-lines '("**"))))
    (render (bold (blue (make-fill "*"))) (rect 0 0 2 1) buffer)
    (dotimes (x 2)
      (cell-set-style (buffer-ref expected x 0) (style :fg :blue :add-modifier :bold)))
    (assert-buffer= expected buffer)))

(test fill-accepts-a-wide-symbol
  (let ((buffer (buffer (rect 0 0 2 1))))
    (render (make-fill (u #x2022)) (rect 0 0 2 1) buffer)
    (assert-buffer= (buffer-from-lines (list (u #x2022 #x2022))) buffer)))

(test fill-symbol-setter-replaces-symbol
  (let ((buffer (buffer (rect 0 0 2 1))))
    (render (fill-with (make-fill "a") :symbol "b") (rect 0 0 2 1) buffer)
    (assert-buffer= (buffer-from-lines '("bb")) buffer)))

;;; Shadow

(defun render-shadow-in-4x4 (shadow)
  (let ((buffer (buffer (rect 0 0 4 4))))
    (render shadow (rect 0 0 2 2) buffer)
    buffer))

(defun symbol-at-xy (buffer x y)
  (cell-symbol (buffer-ref buffer x y)))

(test shadow-overlay-renders-style-without-changing-symbols
  (let ((buffer (buffer-from-lines '("abcd" "efgh" "ijkl" "mnop")))
        (shadow (shadow-with (shadow-overlay) :style (style :fg :red :bg :blue))))
    (render shadow (rect 0 0 2 2) buffer)
    (is (string= "g" (symbol-at-xy buffer 2 1)))
    (is (string= "j" (symbol-at-xy buffer 1 2)))
    (is (string= "k" (symbol-at-xy buffer 2 2)))
    (is (eq :red (cell-fg (buffer-ref buffer 2 1))))
    (is (eq :blue (cell-bg (buffer-ref buffer 2 1))))
    (is (eq :reset (cell-fg (buffer-ref buffer 1 1))))
    (is (eq :reset (cell-bg (buffer-ref buffer 1 1))))))

(test shadow-symbol-filters-fill-only-visible-shadow-cells
  (do-cases ((shadow symbol)
             ((shadow-symbol "$") "$")
             ((shadow-block) (u #x2588)))
    (let ((buffer (render-shadow-in-4x4 shadow)))
      (is (string= symbol (symbol-at-xy buffer 2 1)))
      (is (string= symbol (symbol-at-xy buffer 1 2)))
      (is (string= symbol (symbol-at-xy buffer 2 2)))
      (is (string= " " (symbol-at-xy buffer 1 1))))))

(test shadow-shades
  (is (string= (u #x2591) (shadow-effect (shadow-light-shade))))
  (is (string= (u #x2592) (shadow-effect (shadow-medium-shade))))
  (is (string= (u #x2593) (shadow-effect (shadow-dark-shade))))
  (is (eq :overlay (shadow-effect (shadow-overlay)))))

(test shadow-render-is-clipped-to-buffer
  (let ((buffer (buffer (rect 0 0 3 2))))
    (render (shadow-symbol "#") (rect 0 0 2 1) buffer)
    (is (string= "#" (symbol-at-xy buffer 2 1)))))

(test shadow-custom-filter-is-applied
  (let ((buffer (render-shadow-in-4x4
                 (shadow-custom (lambda (shadow-area base-area buffer)
                                  (for-each-shadow-cell shadow-area base-area
                                                        (lambda (x y)
                                                          (cell-set-symbol (buffer-ref buffer x y)
                                                                           "+"))))))))
    (is (string= "+" (symbol-at-xy buffer 2 1)))
    (is (string= "+" (symbol-at-xy buffer 1 2)))
    (is (string= "+" (symbol-at-xy buffer 2 2)))))

(test shadow-dimmed-filter-dims-background
  (let ((buffer (buffer (rect 0 0 4 4))))
    (buffer-set-style buffer (buffer-area buffer) (style :bg (rgb 100 120 140)))
    (render (shadow-custom (dimmed)) (rect 0 0 2 2) buffer)
    (is (style-has-modifier-p (cell-style (buffer-ref buffer 2 1)) :dim))
    (is (equalp (rgb 50 60 70) (cell-bg (buffer-ref buffer 2 1))))
    (is (equalp (rgb 100 120 140) (cell-bg (buffer-ref buffer 1 1))))
    (is (not (style-has-modifier-p (cell-style (buffer-ref buffer 1 1)) :dim)))))

(test shadow-dimmed-makes-other-backgrounds-black
  (let ((buffer (buffer (rect 0 0 4 4))))
    (render (shadow-custom (dimmed)) (rect 0 0 2 2) buffer)
    (is (eq :black (cell-bg (buffer-ref buffer 2 2))))
    (is (eq :reset (cell-bg (buffer-ref buffer 0 0))))))

(test shadow-offset-and-style
  (let ((buffer (buffer (rect 0 0 6 4)))
        (shadow (shadow-with (shadow-symbol "#") :offset (offset 2 0) :style :red)))
    (render shadow (rect 0 0 2 2) buffer)
    (is (string= "#" (symbol-at-xy buffer 2 0)))
    (is (string= "#" (symbol-at-xy buffer 3 1)))
    (is (string= " " (symbol-at-xy buffer 2 2)))
    (is (eq :red (cell-fg (buffer-ref buffer 3 1))))
    (is (equalp (style :fg :red) (style-of (red (shadow-overlay)))))))

(test block-draws-its-shadow
  (let ((buffer (buffer (rect 0 0 6 4))))
    (render (bordered-block :shadow (shadow-block)) (rect 0 0 4 3) buffer)
    (assert-buffer= (buffer-from-lines (list (u #x250C #x2500 #x2500 #x2510 "  ") (u #x2502 "  " #x2502 #x2588 " ") (u #x2514 #x2500 #x2500 #x2518 #x2588 " ") (u " " (rep #x2588 4) " "))) buffer)))
