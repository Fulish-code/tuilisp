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

;;; Points

(test points-draw-dots
  (let ((canvas (make-canvas :marker :dot :x-bounds '(0 4) :y-bounds '(0 2)
                             :paint (lambda (context)
                                      (canvas-context-draw
                                       context (make-points '((0 0) (2 1) (4 2) (5 2) (1 -1))
                                                            :color :green))))))
    (assert-buffer= (let ((expected (lines-buffer (u "    " #x2022) (u "  " #x2022 "  ")
                                                  (u #x2022 "    "))))
                      (dolist (position '((4 0) (2 1) (0 2)))
                        (buffer-set-style expected (rect (first position) (second position) 1 1)
                                          (style :fg :green)))
                      expected)
                    (render-canvas canvas 5 3 " "))))

(test points-accept-lists-and-pairs
  (is (equalp #(1d0 2d0 3d0 4d0) (points-coords (make-points '((1 2) (3 . 4))))))
  (is (equalp #(1d0 2d0 3d0 4d0) (points-coords (make-points (vector '(1 2) '(3 4))))))
  (is (equalp #() (points-coords (make-points '()))))
  (is (eq :red (points-color (make-points '() :color :red)))))

;;; Shapes drawn with every marker (canvas.rs)

(defun lines-with-x (&rest lines)
  (apply #'lines-buffer lines))

(defun render-shapes (marker shapes width height bounds)
  "A buffer WIDTH by HEIGHT filled with x symbols with SHAPES drawn on a canvas with MARKER and
BOUNDS (the X and Y bounds are the same)."
  (let ((canvas (make-canvas :marker marker :x-bounds bounds :y-bounds bounds
                             :paint (lambda (context)
                                      (dolist (shape shapes)
                                        (canvas-context-draw context shape))))))
    (render-canvas canvas width height)))

(test horizontal-with-vertical-lines
  (let ((horizontal (make-canvas-line 0 0 10 0))
        (vertical (make-canvas-line 0 0 0 10)))
    (do-cases ((marker expected)
               (:block (list (u #x2588 "xxxx") (u #x2588 "xxxx") (u #x2588 "xxxx") (u #x2588 "xxxx")
                             (rep #x2588 5)))
               (:half-block (list (u #x2588 "xxxx") (u #x2588 "xxxx") (u #x2588 "xxxx")
                                  (u #x2588 "xxxx") (u #x2588 #x2584 #x2584 #x2584 #x2584)))
               (:bar (list (u #x2584 "xxxx") (u #x2584 "xxxx") (u #x2584 "xxxx") (u #x2584 "xxxx")
                           (rep #x2584 5)))
               (:braille (list (u #x2847 "xxxx") (u #x2847 "xxxx") (u #x2847 "xxxx")
                               (u #x2847 "xxxx") (u #x28C7 #x28C0 #x28C0 #x28C0 #x28C0)))
               (:quadrant (list (u #x258C "xxxx") (u #x258C "xxxx") (u #x258C "xxxx")
                                (u #x258C "xxxx") (u #x2599 #x2584 #x2584 #x2584 #x2584)))
               (:sextant (list (u #x258C "xxxx") (u #x258C "xxxx") (u #x258C "xxxx")
                               (u #x258C "xxxx") (u #x1FB32 #x1FB2D #x1FB2D #x1FB2D #x1FB2D)))
               (:octant (list (u #x258C "xxxx") (u #x258C "xxxx") (u #x258C "xxxx")
                              (u #x258C "xxxx") (u #x1CDC0 #x2582 #x2582 #x2582 #x2582)))
               ('(:custom #\×) (list (u #xD7 "xxxx") (u #xD7 "xxxx") (u #xD7 "xxxx")
                                     (u #xD7 "xxxx") (rep #xD7 5)))
               ('(:custom #\+) (list "+xxxx" "+xxxx" "+xxxx" "+xxxx" "+++++"))
               (:dot (list (u #x2022 "xxxx") (u #x2022 "xxxx") (u #x2022 "xxxx") (u #x2022 "xxxx")
                           (rep #x2022 5))))
      (let ((expected (apply #'lines-buffer expected))
            (rendered (render-shapes marker (list vertical horizontal) 5 5 '(0 10))))
        ;; the colors are not checked here, only the symbols
        (is (equal (loop for cell across (buffer-content expected) collect (cell-symbol cell))
                   (loop for cell across (buffer-content rendered) collect (cell-symbol cell)))
            "marker ~S" marker)))))

(test diagonal-lines
  (let ((diagonal-up (make-canvas-line 0 0 10 10))
        (diagonal-down (make-canvas-line 0 10 10 0)))
    (do-cases ((marker expected)
               (:block (list (u #x2588 "xxx" #x2588) (u "x" #x2588 "x" #x2588 "x")
                             (u "xx" #x2588 "xx") (u "x" #x2588 "x" #x2588 "x")
                             (u #x2588 "xxx" #x2588)))
               (:half-block (list (u #x2588 "xxx" #x2588) (u "x" #x2588 "x" #x2588 "x")
                                  (u "xx" #x2588 "xx") (u "x" #x2588 "x" #x2588 "x")
                                  (u #x2588 "xxx" #x2588)))
               (:bar (list (u #x2584 "xxx" #x2584) (u "x" #x2584 "x" #x2584 "x")
                           (u "xx" #x2584 "xx") (u "x" #x2584 "x" #x2584 "x")
                           (u #x2584 "xxx" #x2584)))
               (:braille (list (u #x28A3 "xxx" #x285C) (u "x" #x28A3 "x" #x285C "x")
                               (u "xx" #x28FF "xx") (u "x" #x285C "x" #x28A3 "x")
                               (u #x285C "xxx" #x28A3)))
               (:quadrant (list (u #x259A "xxx" #x259E) (u "x" #x259A "x" #x259E "x")
                                (u "xx" #x2588 "xx") (u "x" #x259E "x" #x259A "x")
                                (u #x259E "xxx" #x259A)))
               (:sextant (list (u #x1FB27 "xxx" #x1FB14) (u "x" #x1FB27 "x" #x1FB14 "x")
                               (u "xx" #x2588 "xx") (u "x" #x1FB18 "x" #x1FB23 "x")
                               (u #x1FB18 "xxx" #x1FB23)))
               (:octant (list (u #x259A "xxx" #x259E) (u "x" #x259A "x" #x259E "x")
                              (u "xx" #x2588 "xx") (u "x" #x259E "x" #x259A "x")
                              (u #x259E "xxx" #x259A)))
               ('(:custom #\×) (list (u #xD7 "xxx" #xD7) (u "x" #xD7 "x" #xD7 "x")
                                     (u "xx" #xD7 "xx") (u "x" #xD7 "x" #xD7 "x")
                                     (u #xD7 "xxx" #xD7)))
               ('(:custom #\+) (list "+xxx+" "x+x+x" "xx+xx" "x+x+x" "+xxx+"))
               (:dot (list (u #x2022 "xxx" #x2022) (u "x" #x2022 "x" #x2022 "x")
                           (u "xx" #x2022 "xx") (u "x" #x2022 "x" #x2022 "x")
                           (u #x2022 "xxx" #x2022))))
      (let ((expected (apply #'lines-buffer expected))
            (rendered (render-shapes marker (list diagonal-down diagonal-up) 5 5 '(0 10))))
        (is (equal (loop for cell across (buffer-content expected) collect (cell-symbol cell))
                   (loop for cell across (buffer-content rendered) collect (cell-symbol cell)))
            "marker ~S" marker)))))

;;; Lines (canvas/line.rs)

(defun dot-lines-buffer (lines)
  "The buffer of LINES, with a red foreground on the dots."
  (let ((buffer (buffer-from-lines lines)))
    (loop for cell across (buffer-content buffer)
          when (string= (cell-symbol cell) (u #x2022))
            do (cell-set-style cell (style :fg :red)))
    buffer))

(defun render-dot-shape (shape)
  (let ((buffer (buffer (rect 0 0 10 10))))
    (render (make-canvas :marker :dot :x-bounds '(0 10) :y-bounds '(0 10)
                         :paint (lambda (context) (canvas-context-draw context shape)))
            (buffer-area buffer) buffer)
    buffer))

(defun picture (&rest rows)
  "The lines of ROWS, strings in which # is a dot, as the strings of the buffer."
  (mapcar (lambda (row) (substitute-string row #\# (u #x2022))) rows))

(defun substitute-string (string char replacement)
  (apply #'concatenate 'string
         (map 'list (lambda (c) (if (char= c char) replacement (string c))) string)))

(defparameter *blank* "          ")

(defun blank-rows (count) (loop repeat count collect *blank*))

(defun red-line (x1 y1 x2 y2)
  (make-canvas-line x1 y1 x2 y2 :color :red))

(defun diagonal-rows ()
  (loop for i below 10
        collect (let ((row (make-string 10 :initial-element #\Space)))
                  (setf (char row (- 9 i)) #\#)
                  row)))

(test lines-off-the-grid-and-straight
  (do-cases ((line rows)
             ((red-line -1 0 -1 10) (blank-rows 10))
             ((red-line 0 -1 10 -1) (blank-rows 10))
             ((red-line -10 5 -1 5) (blank-rows 10))
             ((red-line 5 11 5 20) (blank-rows 10))
             ((red-line -10 0 5 0) (append (blank-rows 9) (list "######    ")))
             ((red-line -1 -1 10 10)
              (diagonal-rows))
             ((red-line 0 0 11 11)
              (diagonal-rows))
             ((red-line -1 -1 11 11)
              (diagonal-rows))
             ((red-line 0 0 10 0) (append (blank-rows 9) (list "##########")))
             ((red-line 10 10 0 10) (cons "##########" (blank-rows 9)))
             ((red-line 0 0 0 10) (loop repeat 10 collect "#         "))
             ((red-line 10 10 10 0) (loop repeat 10 collect "         #"))
             ((red-line 0 0 10 5)
              (append (blank-rows 5) '("        ##" "      ##  " "    ##    " "  ##      "
                                       "##        ")))
             ((red-line 10 0 0 5)
              (append (blank-rows 5) '("##        " "  ##      " "    ##    " "      ##  "
                                       "        ##")))
             ((red-line 0 0 5 10)
              '("     #    " "    #     " "    #     " "   #      " "   #      " "  #       "
                "  #       " " #        " " #        " "#         "))
             ((red-line 0 10 5 0)
              '("#         " " #        " " #        " "  #       " "  #       " "   #      "
                "   #      " "    #     " "    #     " "     #    ")))
    (let ((rows (apply #'picture rows)))
      (assert-buffer= (dot-lines-buffer (mapcar (lambda (r) (substitute #\Space #\. r)) rows))
                      (render-dot-shape line)))))

(defun red-filled (x1 y1 x2 y2 fill)
  (make-filled-line x1 y1 x2 y2 fill :color :red))

(defun staircase-rows (&key (fill t))
  "Rows of a filled diagonal that rises to the right: the dots of row I are the last I+1 columns."
  (loop for i below 10
        collect (let ((row (make-string 10 :initial-element #\Space)))
                  (loop for c from (- 9 i) below 10
                        do (setf (char row c) #\#))
                  (unless fill (fill row #\Space :end (- 9 i)))
                  row)))

(test filled-lines
  (let ((full (loop repeat 10 collect "##########")))
    (do-cases ((line rows)
               ((red-filled -1 0 -1 10 0) (blank-rows 10))
               ((red-filled 0 -1 10 -1 0) (blank-rows 10))
               ((red-filled -10 5 -1 5 0) (blank-rows 10))
               ((red-filled 5 11 5 20 0) (blank-rows 10))
               ((red-filled -10 0 5 0 -10) (append (blank-rows 9) (list "######    ")))
               ((red-filled 0 0 10 10 0) (staircase-rows))
               ((red-filled 0 0 11 11 0) (staircase-rows))
               ((red-filled -1 -1 11 11 0) (staircase-rows))
               ((red-filled 0 0 10 0 0) (append (blank-rows 9) (list "##########")))
               ((red-filled 0 0 10 0 10) full)
               ((red-filled 10 10 0 10 10) (cons "##########" (blank-rows 9)))
               ((red-filled 10 10 0 10 0) full)
               ((red-filled 0 0 0 10 0) (loop repeat 10 collect "#         "))
               ((red-filled 10 10 10 0 0) (loop repeat 10 collect "         #"))
               ((red-filled 0 0 10 5 0)
                (append (blank-rows 5) '("        ##" "      ####" "    ######" "  ########"
                                         "##########")))
               ((red-filled 10 0 0 5 0)
                (append (blank-rows 5) '("##        " "####      " "######    " "########  "
                                         "##########")))
               ((red-filled 0 0 5 10 0)
                '("     #    " "    ##    " "    ##    " "   ###    " "   ###    " "  ####    "
                  "  ####    " " #####    " " #####    " "######    "))
               ((red-filled 0 10 5 0 0)
                '("#         " "##        " "##        " "###       " "###       " "####      "
                  "####      " "#####     " "#####     " "######    "))
               ((red-filled 0 0 10 10 5)
                '("         #" "        ##" "       ###" "      ####" "     #####" "##########"
                  "####      " "###       " "##        " "#         "))
               ((red-filled 0 0 10 10 7)
                '("         #" "        ##" "       ###" "##########" "######    " "#####     "
                  "####      " "###       " "##        " "#         ")))
      (let ((rows (apply #'picture rows)))
        (assert-buffer= (dot-lines-buffer rows) (render-dot-shape line))))))

;;; Rectangles (canvas/rectangle.rs)

(defun render-rectangle (marker rect)
  (let ((buffer (buffer rect)))
    (render (make-canvas :marker marker :x-bounds '(0 10) :y-bounds '(0 10)
                         :paint (lambda (context)
                                  (canvas-context-draw
                                   context (make-rectangle 0 0 10 10 :color :red))))
            (buffer-area buffer) buffer)
    buffer))

(defun frame-rows (top middle bottom)
  (append (list top) (loop repeat 8 collect middle) (list bottom)))

(test rectangle-draws-block-lines
  (let ((expected (buffer-from-lines (frame-rows (rep #x2588 10) (u #x2588 "        " #x2588)
                                                 (rep #x2588 10))))
        (rect (rect 0 0 10 10)))
    (buffer-set-style expected rect (style :fg :red :bg :red))
    (buffer-set-style expected (rect-inner rect (margin 1 1)) (style-reset))
    (assert-buffer= expected (render-rectangle :block rect))))

(test rectangle-draws-half-block-lines
  (let ((expected (buffer-from-lines
                   (frame-rows (u #x2588 (rep #x2580 8) #x2588) (u #x2588 "        " #x2588)
                               (u #x2588 (rep #x2584 8) #x2588))))
        (rect (rect 0 0 10 10)))
    (buffer-set-style expected rect (style :fg :red :bg :red))
    (buffer-set-style expected (rect-inner rect (margin 1 0)) (fg (style-reset) :red))
    (buffer-set-style expected (rect-inner rect (margin 1 1)) (style-reset))
    (assert-buffer= expected (render-rectangle :half-block rect))))

(test rectangle-draws-braille-lines
  (let ((buffer (buffer (rect 0 0 10 10))))
    (render (make-canvas :marker :braille :x-bounds '(0 20) :y-bounds '(0 20)
                         :paint (lambda (context)
                                  ;; the outside part of the braille, then the inside part
                                  (canvas-context-draw
                                   context (make-rectangle 0 0 20 20 :color :red))
                                  (canvas-context-draw
                                   context (make-rectangle 4 4 12 12 :color :green))))
            (buffer-area buffer) buffer)
    (let ((expected (lines-buffer
                     (u #x284F (rep #x2809 8) #x28B9)
                     (u #x2847 "        " #x28B8)
                     (u #x2847 " " #x284F (rep #x2809 4) #x28B9 " " #x28B8)
                     (u #x2847 " " #x2847 "    " #x28B8 " " #x28B8)
                     (u #x2847 " " #x2847 "    " #x28B8 " " #x28B8)
                     (u #x2847 " " #x2847 "    " #x28B8 " " #x28B8)
                     (u #x2847 " " #x2847 "    " #x28B8 " " #x28B8)
                     (u #x2847 " " #x28C7 (rep #x28C0 4) #x28F8 " " #x28B8)
                     (u #x2847 "        " #x28B8)
                     (u #x28C7 (rep #x28C0 8) #x28F8)))
          (area (rect 0 0 10 10)))
      (buffer-set-style expected area (style :fg :red))
      (buffer-set-style expected (rect-inner area (margin 1 1)) (style-reset))
      (buffer-set-style expected (rect-inner area (margin 2 2)) (style :fg :green))
      (buffer-set-style expected (rect-inner area (margin 3 3)) (style-reset))
      (assert-buffer= expected buffer))))

(test rectangle-draws-x-and-plus-lines
  (do-cases ((marker symbol) ('(:custom #\×) (u #xD7)) ('(:custom #\+) "+"))
    (let ((expected (buffer-from-lines
                     (frame-rows (apply #'concatenate 'string (loop repeat 10 collect symbol))
                                 (u symbol "        " symbol)
                                 (apply #'concatenate 'string (loop repeat 10 collect symbol)))))
          (rect (rect 0 0 10 10)))
      (buffer-set-style expected rect (style :fg :red))
      (buffer-set-style expected (rect-inner rect (margin 1 0)) (fg (style-reset) :red))
      (buffer-set-style expected (rect-inner rect (margin 1 1)) (style-reset))
      (assert-buffer= expected (render-rectangle marker rect)))))

;;; Circles (canvas/circle.rs)

(test circle-draws
  (let ((buffer (buffer (rect 0 0 10 5))))
    (render (make-canvas :marker :braille :x-bounds '(-10 10) :y-bounds '(-10 10)
                         :paint (lambda (context)
                                  (canvas-context-draw context (make-circle 5 2 5))))
            (buffer-area buffer) buffer)
    (assert-buffer= (lines-buffer (u "      " #x28C0 #x28C0 #x28C0 " ")
                                  (u "     " #x285E #x2801 " " #x2808 #x28A3)
                                  (u "     " #x2887 #x2840 " " #x2880 #x287C)
                                  (u "      " #x2809 #x2809 #x2809 " ")
                                  "          ")
                    buffer)))

;;; The world map (canvas/map.rs)

(test map-resolution-strings
  (is (string= "Low" (map-resolution-string :low)))
  (is (string= "High" (map-resolution-string :high)))
  (is (eq :low (parse-map-resolution "Low")))
  (is (eq :high (parse-map-resolution "High")))
  (is (null (parse-map-resolution ""))))

(test world-map-defaults
  (let ((map (make-world-map)))
    (is (eq :low (world-map-resolution map)))
    (is (eq :reset (world-map-color map)))))

(test world-map-data-sizes
  (is (= 2332 (length (tuilisp::map-resolution-data :low))))
  (is (= 10250 (length (tuilisp::map-resolution-data :high))))
  (is (= -163.7128d0 (aref (tuilisp::map-resolution-data :high) 0)))
  (is (= -78.5956d0 (aref (tuilisp::map-resolution-data :high) 1)))
  (is (= 180d0 (aref (tuilisp::map-resolution-data :high) 10248)))
  (is (= -84.71338d0 (aref (tuilisp::map-resolution-data :high) 10249)))
  (is (= 66.82d0 (aref (tuilisp::map-resolution-data :low) 2331))))

(defun map-data-directory ()
  (let ((package (find-package "ASDF")))
    (when package
      (ignore-errors
       (funcall (intern "SYSTEM-RELATIVE-PATHNAME" package) "tuilisp/tests" "tests/data/map/")))))

(defun read-map-lines (name)
  "The lines of the UTF-8 file NAME with the expected buffer of a map test, or NIL if there is none."
  (let* ((directory (map-data-directory))
         (path (and directory (merge-pathnames name directory))))
    (when (and path (probe-file path))
      (with-open-file (in path :external-format :utf-8)
        (loop for line = (read-line in nil)
              while line
              collect (string-right-trim '(#\Return) line))))))

(defun render-map (marker resolution)
  (let ((buffer (buffer (rect 0 0 80 40))))
    (render (make-canvas :marker marker :x-bounds '(-180 180) :y-bounds '(-90 90)
                         :paint (lambda (context)
                                  (canvas-context-draw
                                   context (make-world-map :resolution resolution))))
            (buffer-area buffer) buffer)
    buffer))

(test map-draws-low-resolution
  (let ((lines (read-map-lines "draw-low.txt")))
    (when lines
      (assert-buffer= (buffer-from-lines lines) (render-map :dot :low)))))

(test map-draws-high-resolution
  (let ((lines (read-map-lines "draw-high.txt")))
    (when lines
      (assert-buffer= (buffer-from-lines lines) (render-map :braille :high)))))

(test map-expected-buffers-are-found
  (is (= 40 (length (read-map-lines "draw-low.txt"))))
  (is (= 40 (length (read-map-lines "draw-high.txt")))))
