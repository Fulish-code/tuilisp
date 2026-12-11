;;;; mezzano/backend.lisp
;;;;
;;;; The backend: a compositor window whose client area is a grid of character cells. The
;;;; backend keeps a copy of every cell it draws, so that clearing, scrolling and the cursor can
;;;; repaint cells without asking the terminal for them. Everything here is meant to run in the
;;;; thread that owns the window.

(in-package #:tuilisp-mezzano)

(defparameter *font-size* 13
  "The default point size of the font. The cell grid follows from it: a cell is as wide as an M
and as high as a line of the font. At 13 a cell is 8 pixels wide, which is also what Unifont,
the fallback for characters the font lacks, uses for a narrow one (16 for a wide one).")

(defstruct (mezzano-backend (:constructor %make-mezzano-backend)
                            (:copier nil)
                            (:predicate nil))
  "A TUILISP backend that draws into a Mezzano window."
  (window nil)
  (frame nil)
  (fifo nil)
  (fonts nil :documentation "Regular, bold, italic and bold italic, in that order.")
  (cell-width 7)
  (cell-height 14)
  (ascender 11)
  (framebuffer nil)
  (left 0 :documentation "Pixel offset of the cell grid in the window.")
  (top 0)
  (client-width 0 :documentation "Pixel size of the area inside the frame.")
  (client-height 0)
  (columns 80)
  (rows 24)
  (cells (vector) :type simple-vector)
  (pos (pos 0 0))
  (cursor-visible nil)
  (cursor-drawn nil :documentation "NIL, or the (X . Y) of the cell that shows the cursor.")
  (dirty nil :documentation "The pixels changed since the last flush, as (X0 Y0 X1 Y1).")
  (closed nil :documentation "True once the user asked to close the window, or it was closed.")
  (released nil :documentation "True once the window has been handed back to the compositor.")
  (focused nil)
  (grabbed nil :documentation "True while a mouse button pressed in the grid is still down.")
  (down-keys '()))

(defun mezzano-backend-cell-size (backend)
  "The size of a cell in pixels, as a SIZE."
  (size (mezzano-backend-cell-width backend) (mezzano-backend-cell-height backend)))

(defun mezzano-backend-closed-p (backend)
  "True once the user has asked to close the window of BACKEND or RESTORE-TERMINAL has closed it."
  (mezzano-backend-closed backend))

;;; Fonts

(defun open-fonts (size)
  "The four monospace fonts, regular, bold, italic and bold italic, at SIZE. A style the system
has no font for uses the regular one."
  (let* ((base mezzano.gui.font:*default-monospace-font*)
         (regular (mezzano.gui.font:open-font base size)))
    (flet ((open-or-regular (name)
             (or (ignore-errors (mezzano.gui.font:open-font name size)) regular)))
      (vector regular
              (open-or-regular mezzano.gui.font:*default-monospace-bold-font*)
              (open-or-regular (format nil "~A-Oblique" base))
              (open-or-regular (format nil "~A-BoldOblique" base))))))

(defun glyph-font (backend bold italic)
  (svref (mezzano-backend-fonts backend) (+ (if bold 1 0) (if italic 2 0))))

;;; Pixels

(defun background-pixel ()
  (nth-value 1 (cell-pixels (cell))))

(defun note-dirty (backend x y width height)
  "Remember that the pixels WIDTH by HEIGHT at X, Y changed."
  (let ((dirty (mezzano-backend-dirty backend))
        (x1 (+ x width))
        (y1 (+ y height)))
    (setf (mezzano-backend-dirty backend)
          (if dirty
              (list (min x (first dirty)) (min y (second dirty))
                    (max x1 (third dirty)) (max y1 (fourth dirty)))
              (list x y x1 y1)))))

(defun blit-glyph (backend glyph x px py box colour)
  "Draw GLYPH with its pen at pixel X, clipped to the BOX pixels wide cell area at PX, PY."
  (let* ((mask (mezzano.gui.font:glyph-mask glyph))
         (mask-width (mezzano.gui:surface-width mask))
         (mask-height (mezzano.gui:surface-height mask))
         (height (mezzano-backend-cell-height backend))
         (gx (+ x (mezzano.gui.font:glyph-xoff glyph)))
         ;; Unifont glyphs, the fallback for characters the font lacks, come as 16 rows with
         ;; no baseline to speak of: centre them in the cell.
         (gy (if (eq (mezzano.gui:surface-format mask) :a1)
                 (+ py (floor (- height mask-height) 2))
                 (- (+ py (mezzano-backend-ascender backend))
                    (mezzano.gui.font:glyph-yoff glyph))))
         (x0 (max gx px))
         (x1 (min (+ gx mask-width) (+ px box)))
         (y0 (max gy py))
         (y1 (min (+ gy mask-height) (+ py height))))
    (when (and (> x1 x0) (> y1 y0))
      (mezzano.gui:bitset :blend (- x1 x0) (- y1 y0) colour
                          (mezzano-backend-framebuffer backend) x0 y0
                          mask (- x0 gx) (- y0 gy)))))

(defun character-glyph (font char)
  "The glyph of CHAR. Mezzano's rasterizer fails on a few glyphs at some sizes, which would
take the application down, so those draw as a question mark."
  (handler-case (mezzano.gui.font:character-to-glyph font char)
    (error () (mezzano.gui.font:character-to-glyph font #\?))))

(defun draw-symbol (backend symbol colour px py box font)
  "Draw the characters of SYMBOL, one grapheme, centred in the BOX pixels at PX, PY. A combining
mark goes on the character before: fonts either give it no advance, so the pen is already past
that character and the mark reaches back, or a full one, so it is drawn at the same place."
  (let ((pen nil) (base nil))
    (loop for char across symbol
          for glyph = (character-glyph font char)
          for advance = (mezzano.gui.font:glyph-advance glyph)
          for mark = (and base (zerop (string-cell-width (string char))))
          do (unless pen
               (setf pen (+ px (floor (- box advance) 2))))
             (unless mark
               (setf base pen))
             (blit-glyph backend glyph (if (and mark (plusp advance)) base pen) px py box colour)
             (unless mark
               (incf pen advance)))))

(defun blank-symbol-p (symbol)
  (every (lambda (char) (char= char #\Space)) symbol))

(defun paint-cell (backend x y cell &optional invert)
  "Draw CELL into the grid position X, Y, which also covers the cell to its right if CELL is
wide. INVERT swaps its colors, as the cursor does."
  (let* ((cw (mezzano-backend-cell-width backend))
         (ch (mezzano-backend-cell-height backend))
         (framebuffer (mezzano-backend-framebuffer backend))
         (box (* cw (min (max 1 (cell-width cell)) (- (mezzano-backend-columns backend) x))))
         (px (+ (mezzano-backend-left backend) (* x cw)))
         (py (+ (mezzano-backend-top backend) (* y ch)))
         (modifier (cell-modifier cell))
         (symbol (cell-symbol cell)))
    (multiple-value-bind (fg bg underline) (cell-pixels cell)
      (when invert (rotatef fg bg))
      (mezzano.gui:bitset :set box ch bg framebuffer px py)
      (unless (or (eql fg bg) (blank-symbol-p symbol))
        (draw-symbol backend symbol fg px py box
                     (glyph-font backend (logtest modifier (modifier :bold))
                                 (logtest modifier (modifier :italic)))))
      (let ((ascender (mezzano-backend-ascender backend)))
        (when (logtest modifier (modifier :underlined))
          (mezzano.gui:bitset :set box 1 underline framebuffer px
                              (+ py (min (1- ch) (+ ascender 2)))))
        (when (logtest modifier (modifier :crossed-out))
          (mezzano.gui:bitset :set box 1 fg framebuffer px (+ py (max 0 (- ascender 4)))))))
    (note-dirty backend px py box ch)))

(defun cell-index (backend x y)
  (+ (* y (mezzano-backend-columns backend)) x))

(defun cell-start (backend x y)
  "The column where the cell at X, Y begins: X, or the column before it if a wide cell there
covers X."
  (if (and (plusp x)
           (> (cell-width (svref (mezzano-backend-cells backend) (cell-index backend (1- x) y)))
              1))
      (1- x)
      x))

(defun repaint-cell (backend x y)
  "Draw the copy that the backend holds of the cell at X, Y."
  (let ((x (cell-start backend x y)))
    (paint-cell backend x y (svref (mezzano-backend-cells backend) (cell-index backend x y)))))

(defun repaint-all (backend)
  (dotimes (y (mezzano-backend-rows backend))
    (let ((x 0))
      (loop while (< x (mezzano-backend-columns backend))
            do (let ((cell (svref (mezzano-backend-cells backend) (cell-index backend x y))))
                 (paint-cell backend x y cell)
                 (incf x (max 1 (cell-width cell))))))))

(defun blank-cells (count)
  (let ((cells (make-array count)))
    (dotimes (i count cells)
      (setf (svref cells i) (cell)))))

;;; Geometry

(defun fill-client (backend surface)
  "Paint the default background over the area of SURFACE inside the frame."
  (multiple-value-bind (left right top bottom)
      (mezzano.gui.widgets:frame-size (mezzano-backend-frame backend))
    (mezzano.gui:bitset :set
                        (- (mezzano.gui:surface-width surface) left right)
                        (- (mezzano.gui:surface-height surface) top bottom)
                        (background-pixel) surface left top)))

(defun adopt-surface (backend)
  "Take the current window surface as the screen: recompute the cell grid for its size and
forget what was drawn. The caller has to redraw."
  (let* ((window (mezzano-backend-window backend))
         (surface (mezzano.gui.compositor:window-buffer window)))
    (multiple-value-bind (left right top bottom)
        (mezzano.gui.widgets:frame-size (mezzano-backend-frame backend))
      (let ((width (- (mezzano.gui:surface-width surface) left right))
            (height (- (mezzano.gui:surface-height surface) top bottom)))
        (setf (mezzano-backend-framebuffer backend) surface
              (mezzano-backend-left backend) left
              (mezzano-backend-top backend) top
              (mezzano-backend-client-width backend) width
              (mezzano-backend-client-height backend) height
              (mezzano-backend-columns backend)
              (max 1 (floor width (mezzano-backend-cell-width backend)))
              (mezzano-backend-rows backend)
              (max 1 (floor height (mezzano-backend-cell-height backend)))
              (mezzano-backend-cursor-drawn backend) nil)
        (setf (mezzano-backend-cells backend)
              (blank-cells (* (mezzano-backend-columns backend)
                              (mezzano-backend-rows backend))))
        (note-dirty backend 0 0 (mezzano.gui:surface-width surface)
                    (mezzano.gui:surface-height surface))))))

;;; Creation

(defun make-mezzano-backend (&key (title "TUILISP") (columns 80) (rows 24) (font-size *font-size*))
  "Open a window TITLE with a grid of COLUMNS by ROWS cells in a monospace font of FONT-SIZE
points and return a backend that draws into it. The window can be resized and has a close
button. Use RESTORE-TERMINAL, or WITH-MEZZANO-TERMINAL, to close it."
  (let* ((fonts (open-fonts font-size))
         (regular (svref fonts 0))
         ;; Like the terminal emulator: an M, because the font's em square is wider.
         (cell-width (mezzano.gui.font:glyph-advance (character-glyph regular #\M)))
         (cell-height (mezzano.gui.font:line-height regular))
         (fifo (mezzano.supervisor:make-fifo 50))
         (window nil)
         (ok nil))
    (multiple-value-bind (left right top bottom)
        (mezzano.gui.widgets:frame-size (make-instance 'mezzano.gui.widgets:frame))
      (unwind-protect
           (progn
             (setf window (mezzano.gui.compositor:make-window
                           fifo (+ left right (* columns cell-width))
                           (+ top bottom (* rows cell-height))))
             (let* ((frame (make-instance
                            'mezzano.gui.widgets:frame
                            :framebuffer (mezzano.gui.compositor:window-buffer window)
                            :title title
                            :close-button-p t
                            :resizablep t
                            :damage-function (mezzano.gui.widgets:default-damage-function window)
                            :set-cursor-function
                            (mezzano.gui.widgets:default-cursor-function window)))
                    (backend (%make-mezzano-backend
                              :window window :frame frame :fifo fifo :fonts fonts
                              :cell-width cell-width :cell-height cell-height
                              :ascender (mezzano.gui.font:ascender regular))))
               (fill-client backend (mezzano.gui.compositor:window-buffer window))
               (mezzano.gui.widgets:draw-frame frame)
               (adopt-surface backend)
               (flush backend)
               (setf ok t)
               backend))
        (when (and window (not ok))
          (mezzano.gui.compositor:close-window window))))))

(defmethod restore-terminal ((backend mezzano-backend))
  (unless (mezzano-backend-released backend)
    (setf (mezzano-backend-released backend) t
          (mezzano-backend-closed backend) t)
    (mezzano.gui.compositor:close-window (mezzano-backend-window backend))))

;;; The backend protocol

(defun draw-cursor (backend)
  "Bring the drawn cursor in line with what the terminal asked for: an inverted copy of the
cell it is on, when it is visible."
  (let* ((pos (mezzano-backend-pos backend))
         (x (pos-x pos))
         (y (pos-y pos))
         (drawn (mezzano-backend-cursor-drawn backend))
         (wanted (and (mezzano-backend-cursor-visible backend)
                      (< x (mezzano-backend-columns backend))
                      (< y (mezzano-backend-rows backend))
                      (cons (cell-start backend x y) y))))
    (unless (equal drawn wanted)
      (when drawn
        (repaint-cell backend (car drawn) (cdr drawn)))
      (when wanted
        (paint-cell backend (car wanted) (cdr wanted)
                    (svref (mezzano-backend-cells backend)
                           (cell-index backend (car wanted) (cdr wanted)))
                    t))
      (setf (mezzano-backend-cursor-drawn backend) wanted))))

(defmethod backend-draw ((backend mezzano-backend) updates)
  (let ((columns (mezzano-backend-columns backend))
        (rows (mezzano-backend-rows backend))
        (drawn (mezzano-backend-cursor-drawn backend)))
    (loop for (x y cell) in updates
          when (and (< -1 x columns) (< -1 y rows))
            do (let ((copy (copy-cell cell)))
                 (setf (svref (mezzano-backend-cells backend) (cell-index backend x y)) copy)
                 (paint-cell backend x y copy)
                 ;; the cursor, if it was in here, is gone
                 (when (and drawn (= y (cdr drawn)) (<= x (car drawn) (+ x (cell-width copy) -1)))
                   (setf (mezzano-backend-cursor-drawn backend) nil
                         drawn nil))))))

(defmethod hide-cursor ((backend mezzano-backend))
  (setf (mezzano-backend-cursor-visible backend) nil))

(defmethod show-cursor ((backend mezzano-backend))
  (setf (mezzano-backend-cursor-visible backend) t))

(defmethod cursor-position ((backend mezzano-backend))
  (mezzano-backend-pos backend))

(defmethod set-cursor-position ((backend mezzano-backend) x &optional y)
  (setf (mezzano-backend-pos backend)
        (if (pos-p x) x (pos x y))))

(defmethod clear ((backend mezzano-backend))
  (clear-region backend :all))

(defmethod clear-region ((backend mezzano-backend) clear-type)
  (check-type clear-type clear-type)
  (let* ((columns (mezzano-backend-columns backend))
         (cells (mezzano-backend-cells backend)))
    (if (eq clear-type :all)
        (progn
          (replace cells (blank-cells (length cells)))
          (mezzano.gui:bitset :set (mezzano-backend-client-width backend)
                              (mezzano-backend-client-height backend) (background-pixel)
                              (mezzano-backend-framebuffer backend)
                              (mezzano-backend-left backend) (mezzano-backend-top backend))
          (note-dirty backend (mezzano-backend-left backend) (mezzano-backend-top backend)
                      (mezzano-backend-client-width backend)
                      (mezzano-backend-client-height backend)))
        (let* ((pos (mezzano-backend-pos backend))
               (y (min (pos-y pos) (1- (mezzano-backend-rows backend))))
               (x (min (pos-x pos) (1- columns)))
               (here (cell-index backend x y))
               (line-start (cell-index backend 0 y)))
          (multiple-value-bind (start end)
              (ecase clear-type
                (:after-cursor (values here (length cells)))
                (:before-cursor (values 0 (1+ here)))
                (:current-line (values line-start (+ line-start columns)))
                (:until-new-line (values here (+ line-start columns))))
            (loop for i from start below end
                  do (setf (svref cells i) (cell))
                     (paint-cell backend (mod i columns) (floor i columns) (svref cells i))))))
    (setf (mezzano-backend-cursor-drawn backend) nil)))

(defmethod backend-size ((backend mezzano-backend))
  (size (mezzano-backend-columns backend) (mezzano-backend-rows backend)))

(defmethod window-size ((backend mezzano-backend))
  (values (backend-size backend)
          (size (mezzano-backend-client-width backend) (mezzano-backend-client-height backend))))

(defmethod flush ((backend mezzano-backend))
  (unless (mezzano-backend-released backend)
    (draw-cursor backend)
    (let ((dirty (mezzano-backend-dirty backend)))
      (when dirty
        (setf (mezzano-backend-dirty backend) nil)
        (mezzano.gui.compositor:damage-window
         (mezzano-backend-window backend)
         (first dirty) (second dirty)
         (- (third dirty) (first dirty)) (- (fourth dirty) (second dirty)))))))

(defmethod append-lines ((backend mezzano-backend) count)
  (let* ((columns (mezzano-backend-columns backend))
         (cells (mezzano-backend-cells backend))
         (pos (mezzano-backend-pos backend))
         (max-y (1- (mezzano-backend-rows backend)))
         (lines-after-cursor (max 0 (- max-y (pos-y pos)))))
    (when (> count lines-after-cursor)
      (let ((moved (min (length cells) (* columns (- count lines-after-cursor)))))
        (replace cells cells :start2 moved)
        (replace cells (blank-cells moved) :start1 (- (length cells) moved))
        (repaint-all backend)
        (setf (mezzano-backend-cursor-drawn backend) nil)))
    (setf (mezzano-backend-pos backend)
          (pos (min (1+ (pos-x pos)) (1- columns)) (min (+ (pos-y pos) count) max-y)))))
