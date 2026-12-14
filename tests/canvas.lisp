;;;; tests/canvas.lisp
;;;;
;;;; Ported from ratatui-widgets/src/canvas.rs and canvas/*.rs. Rust's rstest cases become
;;;; DO-CASES; the expected buffers are written as in the Rust tests, and the style changes that
;;;; the Rust tests make with Buffer::set_style are done with BUFFER-SET-STYLE.

(in-package #:tuilisp/tests)

(def-suite canvas :in tuilisp)
(in-suite canvas)

;;; Grids

(defun paint-all-corners (grid)
  (let ((max 65535))
    (dolist (position (list (list 0 0) (list 0 max) (list max 0) (list max max)))
      (tuilisp::grid-paint grid (first position) (second position) :red))))

(test check-canvas-paint-max
  ;; The canvas methods work a lot with arithmetic, so this paints at the extremes of the sizes
  ;; to check that nothing overflows.
  (let ((pattern (tuilisp::make-pattern-grid 65535 2 2 4 tuilisp::*octant-strings*))
        (chars (tuilisp::make-char-grid 65535 2 "d")))
    (paint-all-corners pattern)
    (paint-all-corners chars)))

(test check-canvas-paint-overflow
  ;; Painting outside the grid does nothing, and does not fail
  (let ((pattern (tuilisp::make-pattern-grid 65535 3 2 4 tuilisp::*braille-strings*))
        (chars (tuilisp::make-char-grid 65535 3 "d"))
        (max (+ 65535 10)))
    (tuilisp::grid-paint pattern max max :red)
    (tuilisp::grid-paint chars max max :red)
    (tuilisp::grid-paint pattern (1- (expt 2 64)) (1- (expt 2 64)) :red)
    (tuilisp::grid-paint chars (1- (expt 2 64)) (1- (expt 2 64)) :red)
    (is (every #'null (tuilisp::canvas-layer-symbols (tuilisp::grid-save chars))))))

(test pattern-grid-paints-bits-of-the-pattern
  (let ((grid (tuilisp::make-pattern-grid 2 1 2 4 tuilisp::*braille-strings*)))
    (multiple-value-bind (width height) (tuilisp::grid-resolution grid)
      (is (= 4d0 width))
      (is (= 4d0 height)))
    (tuilisp::grid-paint grid 0 0 :red)
    (tuilisp::grid-paint grid 1 3 :green)
    (tuilisp::grid-paint grid 2 1 :blue)
    (let ((layer (tuilisp::grid-save grid)))
      ;; dots 0 and 7 of the first cell, dot 2 of the second
      (is (equal (list (string (aref +braille+ #b10000001)) (string (aref +braille+ #b00000100)))
                 (coerce (tuilisp::canvas-layer-symbols layer) 'list)))
      (is (equal '(:green :blue) (coerce (tuilisp::canvas-layer-fgs layer) 'list)))
      (is (equal '(nil nil) (coerce (tuilisp::canvas-layer-bgs layer) 'list))))))

(test pattern-grid-leaves-blank-cells-alone
  (let ((grid (tuilisp::make-pattern-grid 2 1 2 2 tuilisp::*quadrant-strings*)))
    (tuilisp::grid-paint grid 3 0 :red)
    (let ((layer (tuilisp::grid-save grid)))
      (is (null (svref (tuilisp::canvas-layer-symbols layer) 0)))
      (is (null (svref (tuilisp::canvas-layer-fgs layer) 0)))
      (is (string= (u #x259D) (svref (tuilisp::canvas-layer-symbols layer) 1))))))

(test pattern-grid-resets
  (let ((grid (tuilisp::make-pattern-grid 1 1 2 3 tuilisp::*sextant-strings*)))
    (tuilisp::grid-paint grid 1 2 :red)
    (tuilisp::grid-reset grid)
    (let ((layer (tuilisp::grid-save grid)))
      (is (null (svref (tuilisp::canvas-layer-symbols layer) 0)))
      (is (null (svref (tuilisp::canvas-layer-fgs layer) 0))))))

(test char-grid-paints-cells
  (let ((grid (tuilisp::make-char-grid 3 2 "+")))
    (multiple-value-bind (width height) (tuilisp::grid-resolution grid)
      (is (= 3d0 width))
      (is (= 2d0 height)))
    (tuilisp::grid-paint grid 1 0 :red)
    (tuilisp::grid-paint grid 2 1 :blue)
    (tuilisp::grid-paint grid 3 1 :blue)
    (let ((layer (tuilisp::grid-save grid)))
      (is (equal '(nil "+" nil nil nil "+") (coerce (tuilisp::canvas-layer-symbols layer) 'list)))
      (is (equal '(nil :red nil nil nil :blue) (coerce (tuilisp::canvas-layer-fgs layer) 'list)))
      (is (every #'null (tuilisp::canvas-layer-bgs layer))))))

(test char-grid-can-paint-the-background
  (let ((grid (tuilisp::make-char-grid 2 1 "x" t)))
    (tuilisp::grid-paint grid 0 0 :red)
    (let ((layer (tuilisp::grid-save grid)))
      (is (equal '(:red nil) (coerce (tuilisp::canvas-layer-bgs layer) 'list))))
    (tuilisp::grid-reset grid)
    (is (every #'null (tuilisp::canvas-layer-symbols (tuilisp::grid-save grid))))))

(test saving-a-grid-keeps-a-copy
  (let ((grid (tuilisp::make-char-grid 2 1 "x")))
    (tuilisp::grid-paint grid 0 0 :red)
    (let ((layer (tuilisp::grid-save grid)))
      (tuilisp::grid-reset grid)
      (is (equal '("x" nil) (coerce (tuilisp::canvas-layer-symbols layer) 'list)))
      (is (equal '(:red nil) (coerce (tuilisp::canvas-layer-fgs layer) 'list))))))

(test half-block-grid-pairs-dots-in-a-cell
  (let ((grid (tuilisp::make-half-block-grid 2 2)))
    (multiple-value-bind (width height) (tuilisp::grid-resolution grid)
      (is (= 2d0 width))
      (is (= 4d0 height)))
    (tuilisp::grid-paint grid 0 0 :red)                  ; upper only
    (tuilisp::grid-paint grid 1 1 :green)                ; lower only
    (tuilisp::grid-paint grid 0 2 :blue)                 ; upper and lower, different
    (tuilisp::grid-paint grid 0 3 :cyan)
    (tuilisp::grid-paint grid 1 2 :magenta)              ; upper and lower, the same
    (tuilisp::grid-paint grid 1 3 :magenta)
    (let ((layer (tuilisp::grid-save grid)))
      (is (equal (list (u #x2580) (u #x2584) (u #x2580) (u #x2588))
                 (coerce (tuilisp::canvas-layer-symbols layer) 'list)))
      (is (equal '(:red :green :blue :magenta) (coerce (tuilisp::canvas-layer-fgs layer) 'list)))
      (is (equal '(nil nil :cyan :magenta) (coerce (tuilisp::canvas-layer-bgs layer) 'list))))))

(test half-block-grid-ignores-dots-outside-of-it
  (let ((grid (tuilisp::make-half-block-grid 2 1)))
    (tuilisp::grid-paint grid 2 0 :red)
    (tuilisp::grid-paint grid 0 2 :red)
    (tuilisp::grid-paint grid (1- (expt 2 64)) (1- (expt 2 64)) :red)
    (is (every #'null (tuilisp::canvas-layer-symbols (tuilisp::grid-save grid))))
    (tuilisp::grid-paint grid 1 1 :red)
    (tuilisp::grid-reset grid)
    (is (every #'null (tuilisp::canvas-layer-symbols (tuilisp::grid-save grid))))))

(test every-marker-has-a-grid
  (do-cases ((marker width height symbol)
             (:dot 3 2 :char) (:block 3 2 :char) (:bar 3 2 :char) (:braille 6 8 :pattern)
             (:half-block 3 4 :half-block) (:quadrant 6 4 :pattern) (:sextant 6 6 :pattern)
             (:octant 6 8 :pattern) ('(:custom #\x) 3 2 :char))
    (let ((grid (tuilisp::marker-grid marker 3 2)))
      (is (typep grid (ecase symbol
                        (:char 'tuilisp::char-grid)
                        (:pattern 'tuilisp::pattern-grid)
                        (:half-block 'tuilisp::half-block-grid))))
      (multiple-value-bind (w h) (tuilisp::grid-resolution grid)
        (is (= width w))
        (is (= height h)))))
  (signals type-error (tuilisp::marker-grid :hexagon 3 2)))

(test marker-grids-draw-the-markers
  (do-cases ((marker symbol)
             (:dot (u #x2022)) (:block (u #x2588)) (:bar (u #x2584)) ('(:custom #\+) "+"))
    (let ((grid (tuilisp::marker-grid marker 1 1)))
      (tuilisp::grid-paint grid 0 0 :red)
      (is (string= symbol (svref (tuilisp::canvas-layer-symbols (tuilisp::grid-save grid)) 0)))))
  ;; only blocks also paint the background
  (let ((block (tuilisp::marker-grid :block 1 1))
        (dot (tuilisp::marker-grid :dot 1 1)))
    (tuilisp::grid-paint block 0 0 :red)
    (tuilisp::grid-paint dot 0 0 :red)
    (is (eq :red (svref (tuilisp::canvas-layer-bgs (tuilisp::grid-save block)) 0)))
    (is (null (svref (tuilisp::canvas-layer-bgs (tuilisp::grid-save dot)) 0)))))
