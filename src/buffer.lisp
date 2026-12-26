;;;; src/buffer.lisp
;;;;
;;;; The buffer: a rectangular grid of cells that widgets draw into.
;;;; Port of ratatui-core/src/buffer/buffer.rs.
;;;;
;;;; A buffer is mutable, like its cells. Positions are global: the cell at the top left corner
;;;; of a buffer whose area is (RECT 10 5 3 3) is at (10, 5). A character that takes several
;;;; columns is stored in the first cell it covers; the cells after it are reset and hidden.

(in-package #:tuilisp)

(define-condition buffer-index-error (error)
  ((message :initarg :message :reader buffer-index-error-message))
  (:documentation "A position or index outside of a buffer.")
  (:report (lambda (condition stream)
             (write-string (buffer-index-error-message condition) stream))))

(defstruct (buffer (:constructor %buffer (area content))
                   (:copier nil)
                   (:predicate buffer-p))
  "A buffer that maps to the desired content of the terminal after a draw call: AREA and a
flat vector of cells, row by row. The length of CONTENT is always the area of AREA."
  (area (rect-zero) :type rect)
  (content (vector) :type simple-vector))

(defun make-cells (count)
  (let ((cells (make-array count)))
    (dotimes (i count cells)
      (setf (svref cells i) (cell)))))

(defun buffer (area)
  "A buffer covering AREA with every cell empty. Ratatui's Buffer::empty."
  (%buffer area (make-cells (rect-area area))))

(defun buffer-filled (area cell)
  "A buffer covering AREA where every cell is a copy of CELL. Ratatui's Buffer::filled."
  (let ((cells (make-array (rect-area area))))
    (dotimes (i (length cells))
      (setf (svref cells i) (copy-cell cell)))
    (%buffer area cells)))

(defun copy-buffer (buffer)
  "A buffer with the same area and copies of the cells of BUFFER."
  (let* ((content (buffer-content buffer))
         (cells (make-array (length content))))
    (dotimes (i (length cells))
      (setf (svref cells i) (copy-cell (svref content i))))
    (%buffer (buffer-area buffer) cells)))

(defun buffer-from-lines (lines)
  "A buffer containing LINES, a list of line designators (see ENSURE-LINE), one per row. It is as
wide as the widest line. Ratatui's Buffer::with_lines."
  (let* ((lines (mapcar #'ensure-line lines))
         (height (ldb (byte 16 0) (length lines)))
         (width (ldb (byte 16 0) (reduce #'max lines :key #'line-width :initial-value 0)))
         (buffer (buffer (rect 0 0 width height))))
    (loop for line in lines
          for y from 0
          do (buffer-set-line buffer 0 y line width))
    buffer))

(defun buffer= (a b)
  "True if the buffers A and B have the same area and equal cells."
  (let ((cells-a (buffer-content a))
        (cells-b (buffer-content b)))
    (and (equalp (buffer-area a) (buffer-area b))
         (= (length cells-a) (length cells-b))
         (every #'cell= cells-a cells-b))))

;;; Cells and positions

(defun position-arguments (x y)
  "The coordinates for a buffer function that takes X and Y, or a POS as X."
  (if (pos-p x)
      (values (pos-x x) (pos-y x))
      (values x y)))

(defun buffer-index-or-nil (buffer x y)
  (let ((area (buffer-area buffer)))
    (if (and (typep x 'fixnum) (typep y 'fixnum))
        ;; the common case, with types the compiler knows: the coordinates of a rect are
        ;; 16-bit and so is its size
        (let ((left (rect-x area))
              (top (rect-y area))
              (width (rect-width area))
              (height (rect-height area)))
          (declare (type fixnum x y) (type (unsigned-byte 16) left top width height))
          (when (and (<= left x) (< x (+ left width))
                     (<= top y) (< y (+ top height)))
            (+ (* (- y top) width) (- x left))))
        (when (and (<= (rect-x area) x) (< x (rect-right area))
                   (<= (rect-y area) y) (< y (rect-bottom area)))
          (+ (* (- y (rect-y area)) (rect-width area)) (- x (rect-x area)))))))

(defun buffer-index-of (buffer x y)
  "The index in the content of BUFFER of the cell at the global coordinates X and Y. Signals
BUFFER-INDEX-ERROR if they are outside of its area."
  (or (buffer-index-or-nil buffer x y)
      (error 'buffer-index-error
             :message (format nil "index outside of buffer: the area is ~A but index is (~D, ~D)"
                              (buffer-area buffer) x y))))

(defun buffer-pos-of (buffer index)
  "The global coordinates (as two values, X and Y) of the cell at INDEX in the content of
BUFFER. Signals BUFFER-INDEX-ERROR if INDEX is outside of the content."
  (let ((length (length (buffer-content buffer))))
    (unless (< -1 index length)
      (error 'buffer-index-error
             :message (format nil "Trying to get the coords of a cell outside the buffer: i=~D len=~D"
                              index length)))
    (let ((area (buffer-area buffer)))
      (multiple-value-bind (row column) (floor index (rect-width area))
        (values (+ column (rect-x area)) (+ row (rect-y area)))))))

(defun buffer-cell (buffer x &optional y)
  "The cell of BUFFER at column X and row Y, or NIL if it is outside of the area. X can also be
a POS. Ratatui's Buffer::cell."
  (multiple-value-bind (x y) (position-arguments x y)
    (let ((index (buffer-index-or-nil buffer x y)))
      (and index (svref (buffer-content buffer) index)))))

(defun buffer-ref (buffer x &optional y)
  "The cell of BUFFER at column X and row Y, like BUFFER-CELL, but a position outside of the
area signals BUFFER-INDEX-ERROR. This is Rust's buffer[(x, y)]."
  (multiple-value-bind (x y) (position-arguments x y)
    (svref (buffer-content buffer) (buffer-index-of buffer x y))))

;;; Writing

;;; Most of what a screen shows are characters that always take one column and never join a
;;; neighbour into one grapheme: ASCII, accented Latin, Greek, Cyrillic, common punctuation,
;;; arrows, box drawing, blocks and braille. Strings made only of them are drawn without being
;;; segmented. tests/performance.lisp checks every one of them against the Unicode tables.

(defconstant +narrow-limit+ #x2900)

(defparameter *narrow-symbols*
  (let ((symbols (make-array +narrow-limit+ :initial-element nil)))
    (loop for (first last) in '((#x20 #x7E) (#xA0 #xAC) (#xAE #x2FF) (#x370 #x377)
                                (#x37A #x37F) (#x384 #x38A) (#x38C #x38C) (#x38E #x3A1)
                                (#x3A3 #x482) (#x48A #x52F) (#x2010 #x2027) (#x2030 #x205E)
                                (#x20A0 #x20C0) (#x2190 #x21FF) (#x2500 #x259F)
                                (#x2800 #x28FF))
          do (loop for code from first to (min last (1- char-code-limit))
                   do (setf (svref symbols code)
                            (make-string 1 :initial-element (code-char code)))))
    symbols)
  "The one-character strings of the characters that are a grapheme of width one wherever they
are, indexed by their code. Buffers share them, so that the diff finds that two cells have the
same one by comparing the pointers. Nothing in the library changes the string of a cell in place.")

(defun narrow-string-p (string)
  "True if every character of STRING is in *NARROW-SYMBOLS*."
  (declare (type simple-char-string string))
  (let ((symbols *narrow-symbols*))
    (declare (type simple-vector symbols))
    (loop for char across string
          always (let ((code (char-code char)))
                   (and (< code +narrow-limit+) (svref symbols code))))))

(defun buffer-set-narrow (buffer x y string count style)
  "Write the first COUNT characters of STRING, a NARROW-STRING-P, from column X of row Y."
  (declare (type simple-char-string string) (type fixnum count))
  (let ((cells (buffer-content buffer))
        (symbols *narrow-symbols*)
        (index (buffer-index-of buffer x y)))
    (declare (type fixnum index) (type simple-vector symbols))
    (dotimes (i count)
      (let ((cell (svref cells (+ index i))))
        (setf (cell-raw-symbol cell) (svref symbols (char-code (schar string i))))
        (cell-set-style cell style)))))

(defun buffer-set-stringn (buffer x y string max-width style)
  "Write STRING with STYLE (a style designator) starting at column X of row Y, using at most
MAX-WIDTH columns and stopping at the right edge of the area. Graphemes with a control character
or no width are skipped, and a grapheme that does not fit is not drawn. Returns the position
after the last cell written, as two values."
  (let ((remaining (min (sat- (rect-right (buffer-area buffer)) x) max-width +u16-max+))
        (style (ensure-style style))
        (string (if (typep string 'simple-char-string)
                    string
                    (coerce string 'simple-char-string))))
    (if (narrow-string-p string)
        ;; every character is a grapheme that takes one column
        (let ((count (min (length string) remaining)))
          (when (plusp count)
            (buffer-set-narrow buffer x y string count style))
          (values (+ x count) y))
        (progn
          (dolist (symbol (string-graphemes string))
            (unless (find-if #'rust-control-char-p symbol)
              (let ((width (string-cell-width symbol)))
                (when (plusp width)
                  (when (< remaining width)
                    (return))
                  (decf remaining width)
                  (cell-set-style (cell-set-symbol (buffer-ref buffer x y) symbol) style)
                  (let ((next (+ x width)))
                    (incf x)
                    ;; the cells after a wide grapheme are hidden by it
                    (loop while (< x next)
                          do (cell-reset (buffer-ref buffer x y))
                             (incf x)))))))
          (values x y)))))

(defun buffer-set-string (buffer x y string style)
  "Write STRING with STYLE starting at column X of row Y. See BUFFER-SET-STRINGN."
  (buffer-set-stringn buffer x y string +u16-max+ style))

(defun buffer-set-line (buffer x y line max-width)
  "Write the line designator LINE starting at column X of row Y, using at most MAX-WIDTH
columns. Each span is drawn with the style of the line patched with its own. Returns the
position after the last cell written, as two values."
  (let ((line (ensure-line line))
        (remaining max-width))
    (dolist (span (line-spans line))
      (when (zerop remaining)
        (return))
      (let ((end (buffer-set-stringn buffer x y (span-content span) remaining
                                     (patch-style (line-style line) (span-style span)))))
        (setf remaining (sat- remaining (sat- end x))
              x end)))
    (values x y)))

(defun buffer-set-span (buffer x y span max-width)
  "Write the span designator SPAN starting at column X of row Y, using at most MAX-WIDTH
columns. Returns the position after the last cell written, as two values."
  (let ((span (ensure-span span)))
    (buffer-set-stringn buffer x y (span-content span) max-width (span-style span))))

(defun buffer-set-style (buffer area style)
  "Apply STYLE (a style designator) to every cell of BUFFER inside AREA."
  (let ((area (rect-intersection (buffer-area buffer) area))
        (style (ensure-style style)))
    (unless (rect-empty-p area)
      (let ((cells (buffer-content buffer)))
        (loop for y from (rect-top area) below (rect-bottom area)
              do (let ((index (buffer-index-of buffer (rect-left area) y)))
                   (dotimes (i (rect-width area))
                     (cell-set-style (svref cells (+ index i)) style))))))))

;;; Changing the whole buffer

(defun resized-cells (cells count)
  "A vector of COUNT cells: the first cells of CELLS, then empty ones if it was shorter."
  (let ((new (make-array count))
        (kept (min count (length cells))))
    (replace new cells :end2 kept)
    (loop for i from kept below count
          do (setf (svref new i) (cell)))
    new))

(defun buffer-resize (buffer area)
  "Change the area of BUFFER to AREA, dropping cells or adding empty ones at the end of the
content so that it fits."
  (setf (buffer-content buffer) (resized-cells (buffer-content buffer) (rect-area area))
        (buffer-area buffer) area)
  buffer)

(defun buffer-reset (buffer)
  "Turn every cell of BUFFER into an empty cell."
  (map nil #'cell-reset (buffer-content buffer))
  buffer)

(defun buffer-merge (buffer other)
  "Merge the buffer OTHER into BUFFER. BUFFER grows to cover both areas, and the cells of OTHER
replace those of BUFFER where they overlap."
  (let* ((area (rect-union (buffer-area buffer) (buffer-area other)))
         (cells (resized-cells (buffer-content buffer) (rect-area area))))
    (flet ((new-index (x y)
             (+ (* (- y (rect-y area)) (rect-width area)) (- x (rect-x area)))))
      ;; move the original content to its place in the new area, starting from the end
      (loop for i from (1- (rect-area (buffer-area buffer))) downto 0
            do (multiple-value-bind (x y) (buffer-pos-of buffer i)
                 (let ((k (new-index x y)))
                   (unless (= i k)
                     (setf (svref cells k) (copy-cell (svref cells i)))
                     (cell-reset (svref cells i))))))
      ;; the content of the other buffer may erase what was there
      (loop for i from 0 below (rect-area (buffer-area other))
            do (multiple-value-bind (x y) (buffer-pos-of other i)
                 (setf (svref cells (new-index x y))
                       (copy-cell (svref (buffer-content other) i))))))
    (setf (buffer-content buffer) cells
          (buffer-area buffer) area)
    buffer))

;;; Printing

(defun buffer-debug-string (buffer)
  "A description of BUFFER: its area, its text row by row (cells hidden by wide characters are
listed), and the cells where the style changes. This is what ASSERT-BUFFER= shows when two buffers
differ. Ratatui's Debug for Buffer."
  (let ((area (buffer-area buffer)))
    (with-output-to-string (out)
      (write-string "Buffer {" out)
      (write-char #\Newline out)
      (format out "    area: ~A" area)
      (unless (rect-empty-p area)
        (format out ",~%    content: [~%")
        (let ((last-style nil)
              (styles '())
              (width (rect-width area)))
          (dotimes (y (rect-height area))
            (let ((overwritten '())
                  (skip 0))
              (write-string "        \"" out)
              (dotimes (x width)
                (let* ((cell (svref (buffer-content buffer) (+ (* y width) x)))
                       (symbol (cell-symbol cell))
                       (style (list (cell-fg cell) (cell-bg cell) (cell-underline-color cell)
                                    (cell-modifier cell))))
                  (if (zerop skip)
                      (write-string symbol out)
                      (push (cons x symbol) overwritten))
                  (setf skip (max 0 (1- (max skip (cell-width cell)))))
                  (unless (equalp style last-style)
                    (setf last-style style)
                    (push (list* x y style) styles))))
              (write-string "\"," out)
              (when overwritten
                (format out " // hidden by multi-width symbols: [~{(~D, ~S)~^, ~}]"
                        (loop for (x . symbol) in (reverse overwritten) collect x collect symbol)))
              (write-char #\Newline out)))
          (format out "    ],~%    styles: [~%")
          (loop for (x y fg bg underline modifier) in (reverse styles)
                do (format out "        x: ~D, y: ~D, fg: ~A, bg: ~A, underline: ~A, modifier: ~A,~%"
                           x y (color-string fg) (color-string bg) (color-string underline)
                           (modifier-string modifier)))
          (write-string "    ]" out)))
      (write-char #\Newline out)
      (write-char #\} out))))

(defmethod print-object ((buffer buffer) stream)
  (with-debug-output (buffer stream)
    (format stream "~A" (buffer-area buffer))))
