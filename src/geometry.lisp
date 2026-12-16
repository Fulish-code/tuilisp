;;;; src/geometry.lisp
;;;;
;;;; Positions, sizes, margins, offsets and rectangles.
;;;; Port of ratatui-core/src/layout/{position,size,margin,offset,alignment,direction,rect}.rs
;;;; and rect/{iter,ops}.rs.
;;;;
;;;; Coordinates and sizes are 16-bit unsigned integers, as in Ratatui. Arithmetic on them
;;;; saturates at 0 and +U16-MAX+ instead of wrapping. All structures are immutable: the
;;;; operations return new values. Compare them with EQUALP.

(in-package #:tuilisp)

(defconstant +u16-max+ #xFFFF
  "The biggest u16 value, 65535: the limit of coordinates and sizes.")

(deftype u16 ()
  "An unsigned 16-bit integer: the type of coordinates and sizes."
  '(unsigned-byte 16))
(deftype i32 () '(signed-byte 32))

(defconstant +i32-min+ (- (expt 2 31)))
(defconstant +i32-max+ (1- (expt 2 31)))

(declaim (inline sat+ sat- clamp-u16))

(defun sat+ (a b)
  "Saturating addition of two u16 values."
  (min +u16-max+ (+ a b)))

(defun sat- (a b)
  "Saturating subtraction of two u16 values."
  (max 0 (- a b)))

(defun clamp-u16 (value &optional (high +u16-max+))
  "Clamp the integer VALUE to [0, HIGH]."
  (max 0 (min high value)))

;;; Position

(defstruct (pos (:constructor pos (x y))
                (:copier nil)
                (:predicate pos-p))
  "A position (column X, row Y) on the terminal grid. Ratatui's Position."
  (x 0 :type u16 :read-only t)
  (y 0 :type u16 :read-only t))

(defmethod print-object ((p pos) stream)
  (if *print-escape*
      (with-debug-output (p stream)
        (format stream "~D ~D" (pos-x p) (pos-y p)))
      (format stream "(~D, ~D)" (pos-x p) (pos-y p))))

(defun pos-origin ()
  "The position (0, 0)."
  (pos 0 0))
(defun pos-max ()
  "The position with both coordinates at +U16-MAX+."
  (pos +u16-max+ +u16-max+))

;;; Size

(defstruct (size (:constructor size (width height))
                 (:copier nil)
                 (:predicate size-p))
  "A size (WIDTH columns by HEIGHT rows). Ratatui's Size."
  (width 0 :type u16 :read-only t)
  (height 0 :type u16 :read-only t))

(defmethod print-object ((s size) stream)
  (if *print-escape*
      (with-debug-output (s stream)
        (format stream "~Dx~D" (size-width s) (size-height s)))
      (format stream "~Dx~D" (size-width s) (size-height s))))

(defun size-zero ()
  "The size of zero columns by zero rows."
  (size 0 0))
(defun size-max ()
  "The size with both dimensions at +U16-MAX+."
  (size +u16-max+ +u16-max+))

(defun size-area (size)
  "Number of cells in SIZE."
  (* (size-width size) (size-height size)))

;;; Margin

(defstruct (margin (:constructor %margin (horizontal vertical))
                   (:copier nil)
                   (:predicate margin-p))
  "Horizontal and vertical margin. Ratatui's Margin."
  (horizontal 0 :type u16 :read-only t)
  (vertical 0 :type u16 :read-only t))

(defun margin (horizontal &optional (vertical horizontal))
  "Make a margin. With one argument, both margins are the same."
  (%margin horizontal vertical))

(defmethod print-object ((m margin) stream)
  (if *print-escape*
      (with-debug-output (m stream)
        (format stream "~Dx~D" (margin-horizontal m) (margin-vertical m)))
      (format stream "~Dx~D" (margin-horizontal m) (margin-vertical m))))

;;; Offset

(defstruct (offset (:constructor offset (x y))
                   (:copier nil)
                   (:predicate offset-p))
  "A signed displacement. Ratatui's Offset."
  (x 0 :type i32 :read-only t)
  (y 0 :type i32 :read-only t))

(defmethod print-object ((o offset) stream)
  (if *print-escape*
      (with-debug-output (o stream)
        (format stream "~D ~D" (offset-x o) (offset-y o)))
      (format stream "(~D, ~D)" (offset-x o) (offset-y o))))

(defun offset-zero ()
  "The offset (0, 0)."
  (offset 0 0))
(defun offset-min ()
  "The offset with both components at the smallest 32-bit signed integer."
  (offset +i32-min+ +i32-min+))
(defun offset-max ()
  "The offset with both components at the biggest 32-bit signed integer."
  (offset +i32-max+ +i32-max+))

(defun offset-negate (offset)
  "The opposite of OFFSET. Like Rust, negating +I32-MIN+ is an error."
  (offset (- (offset-x offset)) (- (offset-y offset))))

(defun pos-to-offset (pos)
  "POS as an OFFSET with the same coordinates."
  (offset (pos-x pos) (pos-y pos)))

(defun pos-offset (pos offset)
  "Move POS by OFFSET, clamping to the u16 range."
  (pos (clamp-u16 (+ (pos-x pos) (offset-x offset)))
       (clamp-u16 (+ (pos-y pos) (offset-y offset)))))

(defun pos-subtract-offset (pos offset)
  "Move POS by the opposite of OFFSET, clamping to the u16 range."
  (pos (clamp-u16 (- (pos-x pos) (offset-x offset)))
       (clamp-u16 (- (pos-y pos) (offset-y offset)))))

;;; Alignment and direction
;;;
;;; Horizontal alignment is one of :LEFT (default), :CENTER, :RIGHT.
;;; Vertical alignment is one of :TOP (default), :CENTER, :BOTTOM.
;;; Direction is :HORIZONTAL or :VERTICAL (default).

(deftype horizontal-alignment ()
  "Where content goes in the width of its area: :LEFT, :CENTER or :RIGHT."
  '(member :left :center :right))
(deftype vertical-alignment ()
  "Where content goes in the height of its area: :TOP, :CENTER or :BOTTOM."
  '(member :top :center :bottom))
(deftype direction ()
  "The direction of a layout: :HORIZONTAL or :VERTICAL."
  '(member :horizontal :vertical))

(defun direction-perpendicular (direction)
  "The other direction: :VERTICAL for :HORIZONTAL and :HORIZONTAL for :VERTICAL."
  (ecase direction
    (:horizontal :vertical)
    (:vertical :horizontal)))

;;; Rect

(defstruct (rect (:constructor %rect (x y width height))
                 (:copier nil)
                 (:predicate rect-p))
  "A rectangular area: top-left corner (X, Y) and size (WIDTH, HEIGHT). Ratatui's Rect."
  (x 0 :type u16 :read-only t)
  (y 0 :type u16 :read-only t)
  (width 0 :type u16 :read-only t)
  (height 0 :type u16 :read-only t))

(defun rect (x y width height)
  "Make a rect. The size is truncated so that the rect stays inside the u16 range."
  (%rect x y (- (sat+ x width) x) (- (sat+ y height) y)))

(defmethod print-object ((r rect) stream)
  (flet ((body ()
           (format stream "~Dx~D+~D+~D"
                   (rect-width r) (rect-height r) (rect-x r) (rect-y r))))
    (if *print-escape*
        (with-debug-output (r stream) (body))
        (body))))

(defun rect-zero ()
  "The empty rect at (0, 0)."
  (%rect 0 0 0 0))
(defun rect-max ()
  "The biggest rect: at (0, 0), +U16-MAX+ columns wide and rows high."
  (%rect 0 0 +u16-max+ +u16-max+))

(defun rect-from-pos-size (pos size)
  "A rect whose top-left corner is POS and whose size is SIZE."
  (%rect (pos-x pos) (pos-y pos) (size-width size) (size-height size)))

(defun rect-from-size (size)
  "A rect at (0, 0) with the size SIZE."
  (%rect 0 0 (size-width size) (size-height size)))

(defun rect-area (rect)
  "Number of cells in RECT."
  (* (rect-width rect) (rect-height rect)))

(defun rect-empty-p (rect)
  "True if RECT has no cells, that is if its width or its height is zero."
  (or (zerop (rect-width rect)) (zerop (rect-height rect))))

(defun rect-left (rect)
  "The x coordinate of the left edge of RECT."
  (rect-x rect))
(defun rect-right (rect)
  "The x coordinate just after the last column of RECT: x plus width, at most +U16-MAX+."
  (sat+ (rect-x rect) (rect-width rect)))
(defun rect-top (rect)
  "The y coordinate of the top edge of RECT."
  (rect-y rect))
(defun rect-bottom (rect)
  "The y coordinate just after the last row of RECT: y plus height, at most +U16-MAX+."
  (sat+ (rect-y rect) (rect-height rect)))

(defun rect-pos (rect)
  "The top-left corner of RECT as a POS."
  (pos (rect-x rect) (rect-y rect)))

(defun rect-size (rect)
  "The size of RECT as a SIZE."
  (size (rect-width rect) (rect-height rect)))

(defun pos-from-rect (rect)
  "The top-left corner of RECT as a POS; the same as RECT-POS."
  (rect-pos rect))
(defun size-from-rect (rect)
  "The size of RECT as a SIZE; the same as RECT-SIZE."
  (rect-size rect))

(defun rect-inner (rect margin)
  "RECT shrunk by MARGIN on every side, or the zero rect if it does not fit."
  (let ((h (margin-horizontal margin))
        (v (margin-vertical margin)))
    (if (or (< (rect-width rect) (* 2 h))
            (< (rect-height rect) (* 2 v)))
        (rect-zero)
        (%rect (sat+ (rect-x rect) h)
               (sat+ (rect-y rect) v)
               (- (rect-width rect) (* 2 h))
               (- (rect-height rect) (* 2 v))))))

(defun rect-outer (rect margin)
  "RECT grown by MARGIN on every side, truncated at the edges of the u16 range."
  (let* ((h (margin-horizontal margin))
         (v (margin-vertical margin))
         (x (sat- (rect-x rect) h))
         (y (sat- (rect-y rect) v)))
    (%rect x y
           (sat- (sat+ (rect-right rect) h) x)
           (sat- (sat+ (rect-bottom rect) v) y))))

(defun rect-offset (rect offset)
  "Move RECT by OFFSET. The rect keeps its size and stays inside the u16 range."
  (%rect (clamp-u16 (+ (rect-x rect) (offset-x offset)) (- +u16-max+ (rect-width rect)))
         (clamp-u16 (+ (rect-y rect) (offset-y offset)) (- +u16-max+ (rect-height rect)))
         (rect-width rect)
         (rect-height rect)))

(defun rect-subtract-offset (rect offset)
  "Move RECT by the opposite of OFFSET. The rect keeps its size and stays inside the u16 range."
  (%rect (clamp-u16 (- (rect-x rect) (offset-x offset)) (- +u16-max+ (rect-width rect)))
         (clamp-u16 (- (rect-y rect) (offset-y offset)) (- +u16-max+ (rect-height rect)))
         (rect-width rect)
         (rect-height rect)))

(defun rect-resize (rect size)
  "RECT with a new SIZE, truncated so that it stays inside the u16 range."
  (rect (rect-x rect) (rect-y rect) (size-width size) (size-height size)))

(defun rect-union (a b)
  "The smallest rect that contains both A and B."
  (let ((x1 (min (rect-x a) (rect-x b)))
        (y1 (min (rect-y a) (rect-y b)))
        (x2 (max (rect-right a) (rect-right b)))
        (y2 (max (rect-bottom a) (rect-bottom b))))
    (%rect x1 y1 (sat- x2 x1) (sat- y2 y1))))

(defun rect-intersection (a b)
  "The area shared by A and B. If they do not overlap, the result has zero width or height."
  (let ((x1 (max (rect-x a) (rect-x b)))
        (y1 (max (rect-y a) (rect-y b)))
        (x2 (min (rect-right a) (rect-right b)))
        (y2 (min (rect-bottom a) (rect-bottom b))))
    (%rect x1 y1 (sat- x2 x1) (sat- y2 y1))))

(defun rect-intersects-p (a b)
  "True if A and B overlap."
  (and (< (rect-x a) (rect-right b))
       (> (rect-right a) (rect-x b))
       (< (rect-y a) (rect-bottom b))
       (> (rect-bottom a) (rect-y b))))

(defun rect-contains-p (rect pos)
  "True if POS is inside RECT."
  (and (>= (pos-x pos) (rect-x rect))
       (< (pos-x pos) (rect-right rect))
       (>= (pos-y pos) (rect-y rect))
       (< (pos-y pos) (rect-bottom rect))))

(defun rect-clamp (rect other)
  "Move and shrink RECT so that it fits inside OTHER."
  (let* ((width (min (rect-width rect) (rect-width other)))
         (height (min (rect-height rect) (rect-height other)))
         (x (max (rect-x other) (min (rect-x rect) (sat- (rect-right other) width))))
         (y (max (rect-y other) (min (rect-y rect) (sat- (rect-bottom other) height)))))
    (rect x y width height)))

(defun rect-indent-x (rect offset)
  "RECT with OFFSET columns removed on the left."
  (%rect (sat+ (rect-x rect) offset)
         (rect-y rect)
         (sat- (rect-width rect) offset)
         (rect-height rect)))

(defun rect-rows (rect)
  "List of one-row rects, from top to bottom."
  (loop for y from (rect-y rect) below (rect-bottom rect)
        collect (rect (rect-x rect) y (rect-width rect) 1)))

(defun rect-columns (rect)
  "List of one-column rects, from left to right."
  (loop for x from (rect-x rect) below (rect-right rect)
        collect (rect x (rect-y rect) 1 (rect-height rect))))

(defmacro do-rect-positions (((x y) rect &optional result) &body body)
  "Run BODY with X and Y bound to every position of RECT, row by row."
  (let ((r (gensym "RECT")))
    `(let ((,r ,rect))
       (loop for ,y of-type u16 from (rect-y ,r) below (rect-bottom ,r)
             do (loop for ,x of-type u16 from (rect-x ,r) below (rect-right ,r)
                      do (progn ,@body)))
       ,result)))

(defun rect-positions (rect)
  "List of every POS in RECT, row by row."
  (let ((positions '()))
    (do-rect-positions ((x y) rect)
      (push (pos x y) positions))
    (nreverse positions)))
