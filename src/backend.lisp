;;;; src/backend.lisp
;;;;
;;;; The backend protocol: what a terminal needs from whatever shows the cells. It assumes
;;;; neither byte streams nor escape sequences, so a backend may just as well draw pixels.
;;;; Port of ratatui-core/src/backend.rs.

(in-package #:tuilisp)

(deftype clear-type ()
  "Which part of the screen CLEAR-REGION clears, relative to the cursor."
  '(member :all :after-cursor :before-cursor :current-line :until-new-line))

(defgeneric backend-draw (backend updates)
  (:documentation "Draw UPDATES, a list of (X Y CELL) lists such as BUFFER-DIFF returns."))

(defgeneric hide-cursor (target)
  (:documentation "Hide the cursor."))

(defgeneric show-cursor (target)
  (:documentation "Show the cursor."))

(defgeneric cursor-position (target)
  (:documentation "The position of the cursor, as a POS."))

(defgeneric set-cursor-position (target x &optional y)
  (:documentation "Move the cursor to column X and row Y; X can also be a POS."))

(defgeneric clear (target)
  (:documentation "Clear the whole screen, or the viewport of a terminal."))

(defgeneric clear-region (backend clear-type)
  (:documentation "Clear the part of the screen that CLEAR-TYPE (see CLEAR-TYPE) names."))

(defgeneric backend-size (backend)
  (:documentation "The size of the screen in columns and rows, as a SIZE."))

(defgeneric window-size (backend)
  (:documentation "The size of the window as two values: SIZE in columns and rows, and its
size in pixels (zero if unknown), both as SIZE."))

(defgeneric flush (backend)
  (:documentation "Make everything drawn so far visible."))

(defgeneric append-lines (backend count)
  (:documentation "Move the cursor down COUNT lines, scrolling the screen up when it reaches the
bottom."))

(defgeneric restore-terminal (backend)
  (:documentation "Undo what the backend changed in the console, such as raw mode or the
alternate screen. WITH-TERMINAL calls it on exit, also after an error.")
  (:method (backend)
    (declare (ignore backend))
    nil))
