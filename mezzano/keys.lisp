;;;; mezzano/keys.lisp
;;;;
;;;; Translating what the Mezzano compositor reports into TUILISP key codes, modifiers and mouse
;;;; buttons. These are plain functions over characters, names and integers, so the host test
;;;; suite can check them.

(in-package #:tuilisp-mezzano)

;;; Keys

(defparameter *named-keys*
  '(("Up-Arrow" . :up) ("Down-Arrow" . :down) ("Left-Arrow" . :left) ("Right-Arrow" . :right)
    ("Home" . :home) ("End" . :end) ("Page-Up" . :page-up) ("Page-Down" . :page-down)
    ("Insert" . :insert) ("Delete" . :delete) ("Rubout" . :delete)
    ("Backspace" . :backspace) ("Tab" . :tab)
    ("Escape" . :escape) ("Esc" . :escape)
    ("Newline" . :enter) ("Return" . :enter) ("Linefeed" . :enter) ("KP-Enter" . :enter)
    ("KP-0" . #\0) ("KP-1" . #\1) ("KP-2" . #\2) ("KP-3" . #\3) ("KP-4" . #\4)
    ("KP-5" . #\5) ("KP-6" . #\6) ("KP-7" . #\7) ("KP-8" . #\8) ("KP-9" . #\9)
    ("KP-Divide" . #\/) ("KP-Multiply" . #\*) ("KP-Minus" . #\-) ("KP-Plus" . #\+)
    ("KP-Period" . #\.))
  "Mezzano character names of the keys that are not text, and the key code each stands for.
Function keys, F1 to F12, are handled by name too.")

(defparameter *key-modifier-names*
  '((:shift . :shift) (:control . :control) (:meta . :alt) (:super . :super) (:hyper . :hyper))
  "The Mezzano modifier names that matter and the TUILISP modifier each one is. Mezzano's :META
is the Alt key. Caps Lock and the right Alt (:SHIFT2) already changed the character.")

(defun translate-key-modifiers (names)
  "The TUILISP key modifier mask for NAMES, the modifier list of a compositor key event."
  (apply #'key-modifiers
         (loop for (from . to) in *key-modifier-names*
               when (member from names) collect to)))

(defun function-key-number (name)
  "N if NAME is \"Fn\" for a function key, otherwise NIL."
  (and (> (length name) 1)
       (char-equal (char name 0) #\F)
       (every #'digit-char-p (subseq name 1))
       (parse-integer name :start 1)))

(defun special-key-char-p (char)
  "True if CHAR is not text: a control character, or one of the private-use characters that
Mezzano makes up for the keys without a character, such as the arrows."
  (let ((code (char-code char)))
    (or (< code 32) (= code 127) (>= code #xF0000))))

(defun translate-key (char modifier-names)
  "The key code and modifier mask for the key CHAR (the key of a compositor key event) pressed
with MODIFIER-NAMES held, as two values. NIL if the key is not one that TUILISP reports.
Characters that make text stand for themselves, with Shift left out because it is already in
the character; Shift+Tab is :BACKTAB."
  (let ((mask (translate-key-modifiers modifier-names)))
    (if (not (special-key-char-p char))
        (values char (logandc2 mask (key-modifiers :shift)))
        (let* ((name (char-name char))
               (named (and name (cdr (assoc name *named-keys* :test #'string-equal))))
               (number (and name (function-key-number name))))
          (cond ((and (eq named :tab) (logtest mask (key-modifiers :shift)))
                 (values :backtab mask))
                (named (values named mask))
                ((and number (<= 1 number 12)) (values (list :f number) mask))
                (t nil))))))

;;; Mouse

(defparameter *mouse-buttons*
  '((0 . :left) (1 . :right) (2 . :middle))
  "The bits of a compositor button state and the button each one is.")

(defparameter *mouse-wheel-bits*
  '((3 . :scroll-up) (4 . :scroll-down))
  "The bits the PS/2 driver sets for one notch of the wheel, and the direction of each.")

(defun translate-mouse-buttons (state change)
  "The mouse events that a compositor mouse event with button STATE and CHANGE (the bits that
differ from the last event) stands for, as a list of (KIND BUTTON). A move with no change is
a :DRAG while a button is down and :MOVED otherwise."
  (let ((events '()))
    (loop for (bit . button) in *mouse-buttons*
          when (logbitp bit change)
            do (push (list (if (logbitp bit state) :down :up) button) events))
    (loop for (bit . kind) in *mouse-wheel-bits*
          when (and (logbitp bit change) (logbitp bit state))
            do (push (list kind nil) events))
    (cond (events (nreverse events))
          ((not (zerop change)) '())
          (t (let ((held (find-if (lambda (entry) (logbitp (car entry) state)) *mouse-buttons*)))
               (list (if held (list :drag (cdr held)) (list :moved nil))))))))

(defun pixel-to-cell (pixel origin cell-size count)
  "The 0-based cell of a row or column of cells that the pixel at PIXEL falls in, for cells
CELL-SIZE pixels big that start ORIGIN pixels in and COUNT of them, and whether that pixel is
inside the cells at all, as two values. The cell is clamped to the grid."
  (let ((cell (floor (- pixel origin) cell-size)))
    (values (max 0 (min (1- count) cell))
            (< -1 cell count))))
