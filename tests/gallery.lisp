;;;; tests/gallery.lisp
;;;;
;;;; The examples of examples/gallery/ are loaded and driven on the test backend: keys go in, the
;;;; rendered text and cells are checked, and each one has to quit. They need tuilisp-app, so they
;;;; are part of its tests and not of the core suite.

(in-package #:tuilisp-app/tests)

(def-suite gallery-tests :in tuilisp-app)
(in-suite gallery-tests)

(defvar *gallery-warnings* '()
  "The warnings that the last LOAD-GALLERY got, as strings.")

(defun load-gallery (name)
  "Load examples/gallery/NAME.lisp and keep the warnings it signalled in *GALLERY-WARNINGS*."
  (setf *gallery-warnings* '())
  (handler-bind ((warning (lambda (condition)
                            (push (princ-to-string condition) *gallery-warnings*)
                            (muffle-warning condition))))
    (load (asdf:system-relative-pathname "tuilisp-app"
                                         (format nil "examples/gallery/~A.lisp" name))))
  *gallery-warnings*)

(defun gallery-symbol (package name)
  (or (find-symbol name package)
      (error "No symbol ~A in ~A." name package)))

(defun gallery-slot (app package name)
  "The value of the slot NAME of the state of APP, a symbol of PACKAGE."
  (slot-value (app-state app) (gallery-symbol package name)))

(defun screen-position (app text)
  "The column and row where TEXT first appears on the screen of APP, or NIL."
  (loop for line in (app-screen app)
        for row from 0
        for column = (search text line)
        when column return (list column row)))

(defun screen-cell (app column row)
  "The cell at COLUMN and ROW of the buffer that APP draws on."
  (buffer-ref (test-backend-buffer (app-backend app)) column row))

(defun send-keys (app &rest keys)
  "Send KEYS, characters or key codes, one after the other and wait for the last frame."
  (loop for (key-code . more) on keys
        do (app-send app (key key-code) :wait (null more))))

(defun send-messages (app messages)
  "Send the list MESSAGES in order and wait until the last one is processed and drawn."
  (loop for (message . more) on messages
        do (app-send app message :wait (null more))))

(defun wait-until-stopped (app)
  (wait-for (lambda () (not (app-running-p app)))))

;;; popup

(test gallery-popup
  (is (null (load-gallery "popup")))
  (with-test-app (app (gallery-symbol "TUILISP-GALLERY-POPUP" "POPUP") :width 40 :height 20 :refresh nil)
    (app-redraw app :wait t)
    (is (screen-contains app "Press 'p' to toggle popup, 'q' to quit"))
    (is (screen-contains app "Content"))
    (is (not (screen-contains app "Lorem ipsum")))
    ;; The content is blue, and nothing is drawn over it yet.
    (is (eq :blue (cell-bg (screen-cell app 5 8))))
    (send-keys app #\p)
    (is (screen-contains app "Popup"))
    (is (screen-contains app "Lorem ipsum"))
    ;; The popup cleared what was under it: its text sits on a reset background, and so does the
    ;; blank cell after the text, while the cells next to the popup are still blue.
    (destructuring-bind (column row) (screen-position app "Lorem ipsum")
      (is (eq :reset (cell-bg (screen-cell app column row))))
      (is (eq :reset (cell-bg (screen-cell app (+ column 14) row))))
      (is (eq :blue (cell-bg (screen-cell app 3 row)))))
    (send-keys app #\p)
    (is (not (screen-contains app "Lorem ipsum")))
    (send-keys app #\p :escape)
    (is (not (screen-contains app "Lorem ipsum")))
    (send-keys app #\q)
    (is (wait-until-stopped app))
    (is (null (app-errors app)))))

;;; gauges

(test gallery-gauges
  (is (null (load-gallery "gauges")))
  (with-test-app (app (gallery-symbol "TUILISP-GALLERY-GAUGES" "GAUGES") :width 50 :height 20 :refresh nil)
    (app-redraw app :wait t)
    (is (screen-contains app "TUILISP Gauge Example"))
    (is (screen-contains app "Press ENTER to start"))
    (is (screen-contains app "Gauge with percentage"))
    (is (screen-contains app "Gauge with ratio (unicode)"))
    (is (screen-contains app "40.0%"))
    ;; Start, then reset, which stops the timer and makes the ticks below the only ones.
    (send-keys app :enter)
    (is (screen-contains app "Running"))
    (send-keys app #\r)
    (is (screen-contains app "Press ENTER to start"))
    (send-messages app (make-list 5 :initial-element :tick))
    (is (screen-contains app "10.0/100"))
    (is (screen-contains app "42.5%"))
    (is (screen-contains app "10%"))
    (send-keys app #\r)
    (is (screen-contains app "0.0/100"))
    (send-keys app :escape)
    (is (wait-until-stopped app))
    (is (null (app-errors app)))))

;;; table

(test gallery-table
  (is (null (load-gallery "table")))
  (with-test-app (app (gallery-symbol "TUILISP-GALLERY-TABLE" "PEOPLE-TABLE") :width 100 :height 24 :refresh nil)
    (app-redraw app :wait t)
    (let ((package "TUILISP-GALLERY-TABLE"))
      (is (screen-contains app "Name"))
      (is (screen-contains app "Ada Lovelace"))
      (is (screen-contains app "ada@analytical.example"))
      (is (screen-contains app "(Esc) quit"))
      ;; The selected row is marked with the bar symbol on its two middle lines.
      (is (screen-contains app " █ "))
      (is (= 0 (table-state-selected (gallery-slot app package "TABLE-STATE"))))
      (send-keys app #\j :down)
      (is (= 2 (table-state-selected (gallery-slot app package "TABLE-STATE"))))
      (is (= 8 (scrollbar-state-position (gallery-slot app package "SCROLL-STATE"))))
      (is (screen-contains app "Barbara Liskov"))
      (send-keys app #\k)
      (is (= 1 (table-state-selected (gallery-slot app package "TABLE-STATE"))))
      (send-keys app :right)
      (is (eql 0 (table-state-selected-column (gallery-slot app package "TABLE-STATE"))))
      (send-keys app #\l)
      (is (eql 1 (table-state-selected-column (gallery-slot app package "TABLE-STATE"))))
      ;; Up from the first row wraps to the last one.
      (send-keys app #\k #\k)
      (is (= 19 (table-state-selected (gallery-slot app package "TABLE-STATE"))))
      (is (screen-contains app "Tim Berners-Lee"))
      ;; Shift+Right changes the palette: the border of the footer changes color.
      (let ((before (cell-fg (screen-cell app 0 21))))
        (app-send app (key :right :shift) :wait t)
        (is (not (equalp before (cell-fg (screen-cell app 0 21)))))
        (is (equalp (tailwind :emerald 400) (cell-fg (screen-cell app 0 21)))))
      (send-keys app :escape)
      (is (wait-until-stopped app))
      (is (null (app-errors app))))))

;;; scrollbar

(test gallery-scrollbar
  (is (null (load-gallery "scrollbar")))
  (with-test-app (app (gallery-symbol "TUILISP-GALLERY-SCROLLBAR" "SCROLLBARS") :width 70 :height 28 :refresh nil)
    (app-redraw app :wait t)
    (let ((package "TUILISP-GALLERY-SCROLLBAR"))
      (is (screen-contains app "Use h j k l or the arrow keys to scroll"))
      (is (screen-contains app "Vertical scrollbar with arrows"))
      (is (screen-contains app "Horizontal scrollbar with only begin arrow"))
      (is (screen-contains app "↑"))
      (is (screen-contains app "↓"))
      (is (screen-contains app "This is a line"))
      ;; Scroll down three lines: the red and gray lines are gone from the top of the panel.
      (send-keys app #\j #\j :down)
      (is (= 3 (scrollbar-state-position (gallery-slot app package "VERTICAL"))))
      (is (screen-contains app "This is a longer line"))
      (send-keys app #\k)
      (is (= 2 (scrollbar-state-position (gallery-slot app package "VERTICAL"))))
      (send-keys app #\k #\k #\k)
      (is (= 0 (scrollbar-state-position (gallery-slot app package "VERTICAL"))))
      ;; Scroll sideways: the text of every panel moves three columns to the left.
      (send-keys app #\l #\l :right)
      (is (= 3 (scrollbar-state-position (gallery-slot app package "HORIZONTAL"))))
      (is (screen-contains app "│s is a line"))
      (send-keys app #\h #\h #\h #\h)
      (is (= 0 (scrollbar-state-position (gallery-slot app package "HORIZONTAL"))))
      (send-keys app #\q)
      (is (wait-until-stopped app))
      (is (null (app-errors app))))))

