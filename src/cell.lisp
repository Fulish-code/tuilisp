;;;; src/cell.lisp
;;;;
;;;; Buffer cells and the width of their contents in terminal columns.
;;;; Port of ratatui-core/src/buffer/cell.rs and cell_width.rs.
;;;;
;;;; Cells are the one mutable value of the library: a buffer holds thousands of them and
;;;; widgets change them in place, as in Ratatui. The SET functions change the cell and return
;;;; it, so calls can be nested; SETF of the accessors works too.

(in-package #:tuilisp)

;;; Cell width

(defun count-halfwidth-sound-marks (string)
  "How many halfwidth dakuten and handakuten (U+FF9E, U+FF9F) STRING has. unicode-width gives
them no width, but terminals draw each one in a column of its own."
  (count-if (lambda (char) (member (char-code char) '(#xFF9E #xFF9F))) string))

(defun string-cell-width-slow (string)
  (sat+ (ldb (byte 16 0) (string-width string))
        (count-halfwidth-sound-marks string)))

(declaim (inline string-cell-width))
(defun string-cell-width (string)
  "The number of terminal columns STRING takes in a buffer: STRING-WIDTH plus one column for
each halfwidth dakuten and handakuten. A single ASCII character always counts as one column,
control characters included. Ratatui's CellWidth for str."
  (if (and (= (length string) 1) (< (char-code (char string 0)) 128))
      1
      (string-cell-width-slow string)))

;;; Cell

(deftype diff-option ()
  "How a cell takes part in a buffer diff: :NONE, :SKIP (never drawn), :ALWAYS-UPDATE (drawn
even if unchanged) or (:FORCED-WIDTH n), which makes the cell take N columns whatever its
symbol is."
  '(or (member :none :skip :always-update)
       (cons (eql :forced-width) (cons (integer 1 65535) null))))

(defstruct (cell (:constructor %cell (raw-symbol))
                 (:copier copy-cell)
                 (:predicate cell-p))
  "A buffer cell: a symbol (one grapheme cluster, or NIL for a blank), colors, modifiers and a
diff option. SKIP is the older form of the :SKIP diff option, still honoured by the diff."
  (raw-symbol nil :type (or null string))
  (fg :reset :type color)
  (bg :reset :type color)
  (underline-color :reset :type color)
  (modifier 0 :type (unsigned-byte 16))
  (diff-option :none :type diff-option)
  (skip nil))

(defun cell (&optional symbol)
  "A cell showing SYMBOL, a string or a character. (CELL) is the empty cell, which shows a
space. Ratatui's Cell::new and Cell::default."
  (%cell (etypecase symbol
           (null nil)
           (string symbol)
           (character (string symbol)))))

(declaim (inline cell-symbol))
(defun cell-symbol (cell)
  "The symbol shown by CELL: a single space if it has none."
  (or (cell-raw-symbol cell) " "))

(defun cell-set-symbol (cell symbol)
  "Set the symbol of CELL to the string SYMBOL. Returns CELL."
  (check-type symbol string)
  (setf (cell-raw-symbol cell) symbol)
  cell)

(defun cell-merge-symbol (cell symbol strategy)
  "Draw the string SYMBOL over the symbol of CELL as STRATEGY (see MERGE-STRATEGY) says: with
:EXACT or :FUZZY, two box-drawing characters become the one that has the lines of both, which
collapses adjacent borders. A cell with no symbol takes SYMBOL. Returns CELL. Ratatui's
Cell::merge_symbol."
  (check-type symbol string)
  (let ((previous (cell-raw-symbol cell)))
    (setf (cell-raw-symbol cell)
          (if previous (merge-symbols strategy previous symbol) symbol)))
  cell)

(defun cell-append-symbol (cell symbol)
  "Append the string SYMBOL to the symbol of CELL, for zero-width characters. Returns CELL."
  (check-type symbol string)
  (setf (cell-raw-symbol cell) (concatenate 'string (or (cell-raw-symbol cell) "") symbol))
  cell)

(defun cell-set-char (cell char)
  "Set the symbol of CELL to the character CHAR. Returns CELL."
  (check-type char character)
  (setf (cell-raw-symbol cell) (string char))
  cell)

(defun cell-set-fg (cell color)
  "Set the foreground color of CELL. Returns CELL."
  (setf (cell-fg cell) (ensure-color color))
  cell)

(defun cell-set-bg (cell color)
  "Set the background color of CELL. Returns CELL."
  (setf (cell-bg cell) (ensure-color color))
  cell)

(defun cell-set-style (cell style)
  "Apply STYLE (a style designator) to CELL as PATCH-STYLE does: colors that are set replace
the ones of the cell, and modifiers are added or removed. Returns CELL."
  (check-type cell cell)
  (let ((style (ensure-style style)))
    (declare (type style style))
    ;; The colors of a style are colors already, so storing them does not need the check of the
    ;; type of the slots, which is a call of COLOR-P for every one.
    (locally (declare (optimize (safety 0)))
      (let ((fg (style-fg style))
            (bg (style-bg style))
            (underline-color (style-underline-color style)))
        (when fg
          (setf (cell-fg cell) fg))
        (when bg
          (setf (cell-bg cell) bg))
        (when underline-color
          (setf (cell-underline-color cell) underline-color))))
    (setf (cell-modifier cell)
          (logandc2 (logior (cell-modifier cell) (style-add-modifier style))
                    (style-sub-modifier style)))
    cell))

(defun cell-style (cell)
  "The style of CELL: all three colors set, and its modifiers added."
  (%style (cell-fg cell) (cell-bg cell) (cell-underline-color cell) (cell-modifier cell) 0))

(defun cell-set-skip (cell skip)
  "Set the older SKIP flag of CELL. Prefer the :SKIP diff option. Returns CELL."
  (setf (cell-skip cell) (and skip t))
  cell)

(defun cell-set-diff-option (cell diff-option)
  "Set the diff option of CELL (see DIFF-OPTION). Returns CELL."
  (check-type diff-option diff-option)
  (setf (cell-diff-option cell) diff-option)
  cell)

(defun cell-reset (cell)
  "Turn CELL back into an empty cell. Returns CELL."
  (check-type cell cell)
  ;; Every value stored here is a constant that fits its slot, so the checks of the slot types,
  ;; which are calls of COLOR-P, are left out: the buffers of a terminal are reset on each frame.
  (locally (declare (optimize (safety 0)))
    (setf (cell-raw-symbol cell) nil
          (cell-fg cell) :reset
          (cell-bg cell) :reset
          (cell-underline-color cell) :reset
          (cell-modifier cell) 0
          (cell-diff-option cell) :none
          (cell-skip cell) nil))
  cell)

(declaim (inline cell-width))
(defun cell-width (cell)
  "The number of columns CELL takes: its forced width if it has one, else the width of its
symbol (see STRING-CELL-WIDTH)."
  (let ((option (cell-diff-option cell)))
    (if (consp option)
        (second option)
        (string-cell-width (cell-symbol cell)))))

(declaim (inline color=))
(defun color= (a b)
  "True if the colors A and B are equal. Colors are keywords, RGB or INDEXED, so this is what EQUALP
says, without the generic dispatch."
  (or (eq a b)
      (and (rgb-p a) (rgb-p b)
           (= (rgb-r a) (rgb-r b)) (= (rgb-g a) (rgb-g b)) (= (rgb-b a) (rgb-b b)))
      (and (indexed-p a) (indexed-p b)
           (= (indexed-index a) (indexed-index b)))))

(defun symbols= (a b)
  "True if the strings A and B have the same characters. Most cells of two frames share their
symbol or have one of the same length, and strings made by this library are SIMPLE-CHAR-STRINGs,
so those take a loop with declared types."
  (or (eq a b)
      (let ((length (length a)))
        (and (= length (length b))
             (if (and (typep a 'simple-char-string) (typep b 'simple-char-string))
                 (dotimes (i length t)
                   (unless (char= (schar a i) (schar b i))
                     (return nil)))
                 (string= a b))))))

(defun cell= (a b)
  "True if the cells A and B are equal. A cell without a symbol equals one with a space."
  (and (symbols= (cell-symbol a) (cell-symbol b))
       (= (cell-modifier a) (cell-modifier b))
       (color= (cell-fg a) (cell-fg b))
       (color= (cell-bg a) (cell-bg b))
       (color= (cell-underline-color a) (cell-underline-color b))
       (let ((option-a (cell-diff-option a))
             (option-b (cell-diff-option b)))
         (or (eq option-a option-b) (equal option-a option-b)))
       (eq (cell-skip a) (cell-skip b))))

(defmethod print-object ((cell cell) stream)
  (with-debug-output (cell stream)
    (prin1 (cell-symbol cell) stream)
    (unless (eq (cell-fg cell) :reset)
      (format stream " :FG ~S" (color-form (cell-fg cell))))
    (unless (eq (cell-bg cell) :reset)
      (format stream " :BG ~S" (color-form (cell-bg cell))))
    (unless (eq (cell-underline-color cell) :reset)
      (format stream " :UNDERLINE-COLOR ~S" (color-form (cell-underline-color cell))))
    (unless (zerop (cell-modifier cell))
      (format stream " :MODIFIER ~S" (modifier-form (cell-modifier cell))))
    (unless (eq (cell-diff-option cell) :none)
      (format stream " :DIFF-OPTION ~S" (cell-diff-option cell)))
    (when (cell-skip cell)
      (write-string " :SKIP T" stream))))
