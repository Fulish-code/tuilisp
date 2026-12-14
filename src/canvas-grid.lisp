;;;; src/canvas-grid.lisp
;;;;
;;;; The grids a canvas is painted on, and the layers they are saved as. Port of the Grid,
;;;; PatternGrid, CharGrid, HalfBlockGrid and Layer parts of ratatui-widgets/src/canvas.rs.
;;;;
;;;; A grid covers COLUMNS by ROWS terminal cells, and its resolution (the number of dots a shape
;;;; can use) depends on the marker: one dot per cell for a dot, block or bar, 2x4 for braille and
;;;; octants, 2x2 for quadrants, 2x3 for sextants and 1x2 for half blocks. Painting a dot outside
;;;; the grid does nothing. Saving a grid gives a layer: for each cell, the symbol to draw (or NIL
;;;; to leave the cell as it is) and its foreground and background colors (or NIL).
;;;;
;;;; Nothing here is exported: the canvas widget and the painter are the way to use it.

(in-package #:tuilisp)

;;; Layers

(defstruct (canvas-layer (:constructor make-canvas-layer (symbols fgs bgs))
                         (:copier nil))
  "The cells of a saved grid, row by row: three simple vectors with one entry per cell. The
symbol is a string or NIL (draw nothing), the foreground and the background are colors or NIL
(leave the cell's color as it is). Ratatui's Layer of LayerCells."
  (symbols #() :type simple-vector :read-only t)
  (fgs #() :type simple-vector :read-only t)
  (bgs #() :type simple-vector :read-only t))

;;; The protocol of the grids

(defstruct (grid (:copier nil))
  "A grid of COLUMNS by ROWS terminal cells that can be painted on. Ratatui's Grid trait."
  (columns 0 :type u16 :read-only t)
  (rows 0 :type u16 :read-only t))

(defgeneric grid-resolution (grid)
  (:documentation "The width and the height of GRID in dots, as two double floats. This is not
always the number of columns and rows: a braille grid has 2x4 dots in each cell."))

(defgeneric grid-paint (grid x y color)
  (:documentation "Paint the dot at column X and row Y of GRID, counted in dots from the top
left corner, with COLOR. A dot outside the grid is ignored."))

(defgeneric grid-save (grid)
  (:documentation "The CANVAS-LAYER that shows the current state of GRID."))

(defgeneric grid-reset (grid)
  (:documentation "Clear GRID: no dot is painted."))

(defun grid-cell-count (grid)
  (* (grid-columns grid) (grid-rows grid)))

;;; Pattern grids: braille, octants, quadrants and sextants

(defparameter *braille-strings* (map 'simple-vector #'string +braille+)
  "The symbols of the braille patterns (see +BRAILLE+) as strings, indexed by pattern.")
(defparameter *quadrant-strings* (map 'simple-vector #'string +quadrants+)
  "The symbols of the 2x2 quadrant patterns as strings, indexed by pattern.")
(defparameter *sextant-strings* (map 'simple-vector #'string +sextants+)
  "The symbols of the 2x3 sextant patterns as strings, indexed by pattern.")
(defparameter *octant-strings* (map 'simple-vector #'string +octants+)
  "The symbols of the 2x4 octant patterns as strings, indexed by pattern.")

(defstruct (pattern-grid (:include grid)
                         (:constructor %make-pattern-grid
                             (columns rows pattern-width pattern-height table patterns colors))
                         (:copier nil))
  "A grid whose cells are characters made of PATTERN-WIDTH by PATTERN-HEIGHT dots, each one a
bit of the pattern of the cell, row by row. TABLE is a vector of the symbols (strings) of all
the patterns. A cell has one color, that of the last dot painted in it. Ratatui's PatternGrid."
  (pattern-width 2 :type (integer 1 8) :read-only t)
  (pattern-height 4 :type (integer 1 8) :read-only t)
  (table #() :type simple-vector :read-only t)
  (patterns #() :type simple-vector :read-only t)
  (colors #() :type simple-vector :read-only t))

(defun make-pattern-grid (columns rows pattern-width pattern-height table)
  "A pattern grid of COLUMNS by ROWS cells made of PATTERN-WIDTH by PATTERN-HEIGHT dots, drawn
with the strings of the vector TABLE."
  (assert (<= (* pattern-width pattern-height) 8))
  (let ((count (* columns rows)))
    (%make-pattern-grid columns rows pattern-width pattern-height table
                        (make-array count :initial-element 0)
                        (make-array count :initial-element nil))))

(defmethod grid-resolution ((grid pattern-grid))
  (values (float (* (grid-columns grid) (pattern-grid-pattern-width grid)) 1d0)
          (float (* (grid-rows grid) (pattern-grid-pattern-height grid)) 1d0)))

(defmethod grid-paint ((grid pattern-grid) x y color)
  (let* ((width (pattern-grid-pattern-width grid))
         (height (pattern-grid-pattern-height grid))
         (patterns (pattern-grid-patterns grid))
         (index (+ (* (floor y height) (grid-columns grid)) (floor x width))))
    (when (< index (length patterns))
      (setf (svref patterns index)
            (logior (svref patterns index) (ash 1 (+ (mod x width) (* width (mod y height)))))
            (svref (pattern-grid-colors grid) index) color))))

(defmethod grid-save ((grid pattern-grid))
  (let* ((count (grid-cell-count grid))
         (table (pattern-grid-table grid))
         (patterns (pattern-grid-patterns grid))
         (symbols (make-array count :initial-element nil)))
    (dotimes (i count)
      ;; a blank pattern draws nothing, to let the layers underneath show through
      (let ((pattern (svref patterns i)))
        (unless (zerop pattern)
          (setf (svref symbols i) (svref table pattern)))))
    ;; patterns only change the foreground
    (make-canvas-layer symbols (copy-seq (pattern-grid-colors grid))
                       (make-array count :initial-element nil))))

(defmethod grid-reset ((grid pattern-grid))
  (fill (pattern-grid-patterns grid) 0)
  (fill (pattern-grid-colors grid) nil))

;;; Char grids: dots, blocks, bars and custom characters

(defstruct (char-grid (:include grid)
                      (:constructor %make-char-grid
                          (columns rows symbol apply-color-to-bg colors))
                      (:copier nil))
  "A grid with one dot for each cell, drawn as the string SYMBOL. A cell has the color of the
last dot painted in it. With APPLY-COLOR-TO-BG the color is also the background of the cell, so
that a block overwrites what was there but leaves a background for a symbol drawn over it.
Ratatui's CharGrid."
  (symbol "" :type string :read-only t)
  (apply-color-to-bg nil :read-only t)
  (colors #() :type simple-vector :read-only t))

(defun make-char-grid (columns rows symbol &optional apply-color-to-bg)
  "A grid of COLUMNS by ROWS cells drawn with the string SYMBOL."
  (%make-char-grid columns rows symbol apply-color-to-bg
                   (make-array (* columns rows) :initial-element nil)))

(defmethod grid-resolution ((grid char-grid))
  (values (float (grid-columns grid) 1d0) (float (grid-rows grid) 1d0)))

(defmethod grid-paint ((grid char-grid) x y color)
  (let ((index (+ (* y (grid-columns grid)) x))
        (colors (char-grid-colors grid)))
    (when (< index (length colors))
      (setf (svref colors index) color))))

(defmethod grid-save ((grid char-grid))
  (let* ((colors (char-grid-colors grid))
         (symbol (char-grid-symbol grid))
         (symbols (make-array (length colors) :initial-element nil)))
    (dotimes (i (length colors))
      (when (svref colors i)
        (setf (svref symbols i) symbol)))
    (make-canvas-layer symbols (copy-seq colors)
                       (if (char-grid-apply-color-to-bg grid)
                           (copy-seq colors)
                           (make-array (length colors) :initial-element nil)))))

(defmethod grid-reset ((grid char-grid))
  (fill (char-grid-colors grid) nil))

;;; Half block grids

(defstruct (half-block-grid (:include grid)
                            (:constructor %make-half-block-grid (columns rows pixels))
                            (:copier nil))
  "A grid with two dots on top of each other in every cell, drawn with the upper half block,
the lower half block, a full block or a space, so that each dot has a color of its own. PIXELS
is a vector of ROWS * 2 rows, each a vector of COLUMNS colors or NIL. Ratatui's HalfBlockGrid."
  (pixels #() :type simple-vector :read-only t))

(defun make-half-block-grid (columns rows)
  "A half block grid of COLUMNS by ROWS cells."
  (%make-half-block-grid columns rows
                         (let ((pixels (make-array (* rows 2))))
                           (dotimes (i (length pixels) pixels)
                             (setf (svref pixels i) (make-array columns :initial-element nil))))))

(defmethod grid-resolution ((grid half-block-grid))
  (values (float (grid-columns grid) 1d0) (float (* (grid-rows grid) 2) 1d0)))

(defmethod grid-paint ((grid half-block-grid) x y color)
  ;; Ratatui indexes the rows and fails outside of the grid; here the dot is ignored
  (when (and (< y (length (half-block-grid-pixels grid))) (< x (grid-columns grid)))
    (setf (svref (svref (half-block-grid-pixels grid) y) x) color)))

(defmethod grid-save ((grid half-block-grid))
  ;; Each cell is made of a pair of dots, the upper one first, and has one of four states:
  ;;
  ;; 1. upper: none, lower: none   => nothing is drawn
  ;; 2. upper: none, lower: color  => a lower half block, with the color as foreground
  ;; 3. upper: color, lower: none  => an upper half block, with the color as foreground
  ;; 4. upper: color, lower: color => an upper half block with the upper color as foreground and
  ;;    the lower one as background; when both are the same, a full block. This is not needed to
  ;;    draw the cell, but lets the tests treat it as a single character.
  (let* ((columns (grid-columns grid))
         (count (grid-cell-count grid))
         (pixels (half-block-grid-pixels grid))
         (symbols (make-array count :initial-element nil))
         (fgs (make-array count :initial-element nil))
         (bgs (make-array count :initial-element nil)))
    (dotimes (row (grid-rows grid))
      (let ((upper-row (svref pixels (* 2 row)))
            (lower-row (svref pixels (1+ (* 2 row)))))
        (dotimes (column columns)
          (let ((upper (svref upper-row column))
                (lower (svref lower-row column))
                (index (+ (* row columns) column)))
            (cond ((and (null upper) (null lower)))
                  ((null upper)
                   (setf (svref symbols index) (string +half-block-lower+)
                         (svref fgs index) lower))
                  ((null lower)
                   (setf (svref symbols index) (string +half-block-upper+)
                         (svref fgs index) upper))
                  ((equalp upper lower)
                   (setf (svref symbols index) (string +half-block-full+)
                         (svref fgs index) upper
                         (svref bgs index) lower))
                  (t
                   (setf (svref symbols index) (string +half-block-upper+)
                         (svref fgs index) upper
                         (svref bgs index) lower)))))))
    (make-canvas-layer symbols fgs bgs)))

(defmethod grid-reset ((grid half-block-grid))
  (map nil (lambda (row) (fill row nil)) (half-block-grid-pixels grid)))

;;; Markers

(defun marker-grid (marker columns rows)
  "A new grid of COLUMNS by ROWS cells that draws dots as MARKER says (see the MARKER type).
Ratatui's Context::marker_to_grid."
  (check-type marker marker)
  (if (consp marker)
      (make-char-grid columns rows (string (second marker)))
      (ecase marker
        (:dot (make-char-grid columns rows +dot+))
        (:block (make-char-grid columns rows +block-full+ t))
        (:bar (make-char-grid columns rows +bar-half+))
        (:braille (make-pattern-grid columns rows 2 4 *braille-strings*))
        (:half-block (make-half-block-grid columns rows))
        (:quadrant (make-pattern-grid columns rows 2 2 *quadrant-strings*))
        (:sextant (make-pattern-grid columns rows 2 3 *sextant-strings*))
        (:octant (make-pattern-grid columns rows 2 4 *octant-strings*)))))
