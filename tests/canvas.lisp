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

;;; Painter and context

(test painter-get-point
  ;; the examples of the documentation of Painter::get_point
  (let* ((context (make-canvas-context 2 2 '(1 2) '(0 2) :braille))
         (painter (make-painter context)))
    (is (equal '(0 7) (multiple-value-list (painter-get-point painter 1 0))))
    (is (equal '(2 4) (multiple-value-list (painter-get-point painter 1.5d0 1))))
    (is (null (painter-get-point painter 0 0)))
    (is (equal '(3 0) (multiple-value-list (painter-get-point painter 2 2))))
    (is (equal '(0 0) (multiple-value-list (painter-get-point painter 1 2))))))

(test painter-get-point-outside-and-degenerate-bounds
  (let ((painter (make-painter (make-canvas-context 5 5 '(0 10) '(0 10) :dot))))
    (is (null (painter-get-point painter -0.1d0 5)))
    (is (null (painter-get-point painter 5 10.1d0)))
    (is (equal '(2 2) (multiple-value-list (painter-get-point painter 5 5))))
    (is (equal '(0 4) (multiple-value-list (painter-get-point painter 0 0)))))
  (is (null (painter-get-point (make-painter (make-canvas-context 5 5 '(0 0) '(0 10) :dot)) 0 5)))
  (is (null (painter-get-point (make-painter (make-canvas-context 5 5 '(0 10) '(3 1) :dot)) 5 2))))

(test painter-rounds-half-way-up
  (let ((painter (make-painter (make-canvas-context 3 1 '(0 4) '(0 1) :dot))))
    ;; the resolution is 3 dots, so 2 steps of 2 units: x = 1 is half way
    (is (equal '(1 0) (multiple-value-list (painter-get-point painter 1 0))))
    (is (equal '(0 0) (multiple-value-list (painter-get-point painter 0.99d0 0))))))

(test painter-bounds-are-doubles
  (let ((painter (make-painter (make-canvas-context 1 1 '(0 2) '(-1 1) :braille))))
    (multiple-value-bind (x y) (painter-bounds painter)
      (is (equal '(0d0 2d0) x))
      (is (equal '(-1d0 1d0) y)))))

(defun render-canvas (canvas width height &optional (fill "x"))
  "The buffer that results from rendering CANVAS in a WIDTH by HEIGHT buffer filled with FILL."
  (let* ((area (rect 0 0 width height))
         (buffer (buffer-filled area (cell fill))))
    (render canvas area buffer)
    buffer))

(test context-layers-are-saved-in-order
  (let ((context (make-canvas-context 2 1 '(0 1) '(0 1) :dot)))
    (canvas-context-draw context (lambda (painter) (painter-paint painter 0 0 :red)))
    (canvas-context-layer context)
    (canvas-context-draw context (lambda (painter) (painter-paint painter 1 0 :blue)))
    (is (= 1 (length (tuilisp::canvas-context-layers context))))
    (canvas-context-set-marker context :block)
    (is (= 2 (length (tuilisp::canvas-context-layers context))))
    ;; nothing was drawn since the marker changed
    (canvas-context-set-marker context :bar)
    (is (= 2 (length (tuilisp::canvas-context-layers context))))))

(test canvas-draws-in-layers
  (let ((canvas (make-canvas :marker :block :x-bounds '(0 1) :y-bounds '(0 1)
                             :paint (lambda (context)
                                      (canvas-context-draw context
                                                           (lambda (painter)
                                                             (painter-paint painter 0 0 :red)
                                                             (painter-paint painter 1 0 :red)))
                                      (canvas-context-layer context)
                                      (canvas-context-draw context
                                                           (lambda (painter)
                                                             (painter-paint painter 1 0 :blue)))))))
    (let ((buffer (render-canvas canvas 3 1)))
      (assert-buffer= (let ((expected (lines-buffer (u #x2588 #x2588 "x"))))
                        (buffer-set-style expected (rect 0 0 1 1) (style :fg :red :bg :red))
                        (buffer-set-style expected (rect 1 0 1 1) (style :fg :blue :bg :blue))
                        expected)
                      buffer))))

(test canvas-layers-let-lower-layers-show-through
  ;; a block gives the background and a braille pattern on top of it the symbol and foreground
  (let* ((canvas (make-canvas
                  :x-bounds '(0 1) :y-bounds '(0 1)
                  :paint (lambda (context)
                           (canvas-context-set-marker context :block)
                           (canvas-context-draw context
                                                (lambda (painter) (painter-paint painter 0 0 :blue)))
                           (canvas-context-set-marker context :braille)
                           (canvas-context-draw context
                                                (lambda (painter) (painter-paint painter 0 0 :red))))))
         (buffer (render-canvas canvas 1 1))
         (cell (buffer-ref buffer 0 0)))
    (is (string= (u #x2801) (cell-symbol cell)))
    (is (eq :red (cell-fg cell)))
    (is (eq :blue (cell-bg cell)))))

(test canvas-prints-labels-on-top
  (let ((canvas (make-canvas :x-bounds '(0 10) :y-bounds '(0 4) :marker :dot
                             :paint (lambda (context)
                                      (canvas-context-print context 0 4 "top")
                                      (canvas-context-print context 10 0 "end")
                                      (canvas-context-print context 5 2 (span "mid" (style :fg :red)))
                                      (canvas-context-print context 11 2 "outside")
                                      (canvas-context-draw context
                                                           (lambda (painter)
                                                             (painter-paint painter 8 3 :red)))))))
    (let ((buffer (render-canvas canvas 11 5 " ")))
      ;; the label at (10, 0) has no room at the right edge: only its first letter shows
      (assert-buffer= (let ((expected (lines-buffer "top        " "           " "     mid   "
                                                    (u "        " #x2022 "  ") "          e")))
                        (buffer-set-style expected (rect 5 2 3 1) (style :fg :red))
                        (buffer-set-style expected (rect 8 3 1 1) (style :fg :red))
                        expected)
                      buffer))))

(test canvas-draws-a-block-and-the-background
  (let* ((canvas (make-canvas :block (bordered-block) :background-color :blue
                              :x-bounds '(0 1) :y-bounds '(0 1) :marker :dot
                              :paint (lambda (context)
                                       (canvas-context-draw context
                                                            (lambda (painter)
                                                              (painter-paint painter 0 0 :red))))))
         (buffer (render-canvas canvas 4 3)))
    (is (string= (u #x250C) (cell-symbol (buffer-ref buffer 0 0))))
    (is (eq :reset (cell-bg (buffer-ref buffer 0 0))))
    (is (string= (u #x2022) (cell-symbol (buffer-ref buffer 1 1))))
    (is (eq :red (cell-fg (buffer-ref buffer 1 1))))
    (is (eq :blue (cell-bg (buffer-ref buffer 1 1))))
    (is (string= "x" (cell-symbol (buffer-ref buffer 2 1))))
    (is (eq :blue (cell-bg (buffer-ref buffer 2 1))))))

(test canvas-without-a-paint-function-only-sets-the-background
  (let ((buffer (render-canvas (make-canvas :background-color :green) 2 1)))
    (is (string= "x" (cell-symbol (buffer-ref buffer 0 0))))
    (is (eq :green (cell-bg (buffer-ref buffer 0 0))))))

(test canvas-can-be-changed-with-canvas-with
  (let ((canvas (canvas-with (make-canvas :marker :dot :x-bounds '(0 1)) :y-bounds '(2 3)
                                                                          :background-color :red)))
    (is (eq :dot (canvas-marker canvas)))
    (is (equal '(0d0 1d0) (canvas-x-bounds canvas)))
    (is (equal '(2d0 3d0) (canvas-y-bounds canvas)))
    (is (eq :red (canvas-background-color canvas)))
    (is (null (canvas-paint canvas)))
    (is (null (canvas-block canvas)))))

(test canvas-defaults
  (let ((canvas (make-canvas)))
    (is (eq :braille (canvas-marker canvas)))
    (is (eq :reset (canvas-background-color canvas)))
    (is (equal '(0d0 0d0) (canvas-x-bounds canvas)))))

(test canvas-render-in-minimal-buffer
  ;; This should not fail, even if the buffer is too small to render the canvas.
  (let ((buffer (buffer (rect 0 0 1 1))))
    (render (make-canvas :x-bounds '(0 10) :y-bounds '(0 10) :paint (lambda (context)
                                                                     (declare (ignore context))))
            (buffer-area buffer) buffer)
    (assert-buffer= (lines-buffer " ") buffer)))

(test canvas-render-in-zero-size-buffer
  ;; This should not fail, even if the buffer has zero size.
  (let ((buffer (buffer (rect-zero))))
    (render (make-canvas :x-bounds '(0 10) :y-bounds '(0 10) :paint (lambda (context)
                                                                     (declare (ignore context))))
            (buffer-area buffer) buffer)))

(test canvas-ignores-cells-outside-the-buffer
  (let ((buffer (buffer (rect 0 0 2 1))))
    (render (make-canvas :x-bounds '(0 1) :y-bounds '(0 1) :marker :dot
                         :paint (lambda (context)
                                  (canvas-context-print context 0 1 "l")
                                  (canvas-context-draw context
                                                       (lambda (painter)
                                                         (painter-paint painter 3 0 :red)
                                                         (painter-paint painter 1 0 :red)))))
            (rect 0 0 5 3) buffer)
    (assert-buffer= (let ((expected (lines-buffer (u "l" #x2022))))
                      (buffer-set-style expected (rect 1 0 1 1) (style :fg :red))
                      expected)
                    buffer)))
