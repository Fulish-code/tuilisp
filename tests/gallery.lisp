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

;;; chart

(test gallery-chart
  (is (null (load-gallery "chart")))
  (let ((points (funcall (gallery-symbol "TUILISP-GALLERY-CHART" "SIGNAL-POINTS") 5 3 0.5d0 1 2)))
    (is (= 3 (length points)))
    (is (= 2.5d0 (first (first points))))
    (is (< (abs (- (second (first points)) (* 2 (sin 2.5d0)))) 1d-9)))
  (with-test-app (app (gallery-symbol "TUILISP-GALLERY-CHART" "CHARTS") :width 90 :height 26 :refresh nil)
    (app-redraw app :wait t)
    (is (screen-contains app "Bar chart"))
    (is (screen-contains app "Line chart"))
    (is (screen-contains app "Line from only 2 points"))
    (is (screen-contains app "X Axis"))
    (is (screen-contains app "Animated"))
    ;; Pause, then count ticks ourselves: the window of the x axis starts at the tick.
    (send-keys app #\space)
    (is (screen-contains app "Animated (paused)"))
    (let ((start (gallery-slot app "TUILISP-GALLERY-CHART" "TICK")))
      (send-messages app (make-list 3 :initial-element :tick))
      (is (= (+ start 3) (gallery-slot app "TUILISP-GALLERY-CHART" "TICK")))
      (is (screen-contains app (format nil "~D" (+ start 3))))
      (is (screen-contains app (format nil "~D" (+ start 23)))))
    (send-keys app #\q)
    (is (wait-until-stopped app))
    (is (null (app-errors app)))))

;;; canvas

(defun count-marks (app first-row last-row first-column last-column)
  "The cells of the screen of APP in the box that are not blank."
  (loop for line in (subseq (app-screen app) first-row (1+ last-row))
        sum (count-if-not (lambda (character) (char= character #\Space))
                          (subseq line first-column (1+ last-column)))))

(test gallery-canvas
  (is (null (load-gallery "canvas")))
  (with-test-app (app (gallery-symbol "TUILISP-GALLERY-CANVAS" "CANVASES") :width 80 :height 28 :refresh nil :mouse t)
    (app-redraw app :wait t)
    (let ((package "TUILISP-GALLERY-CANVAS"))
      (is (screen-contains app "Canvas Example"))
      (is (screen-contains app "<q> Quit | <enter> Change Marker | <hjkl> Move"))
      (is (screen-contains app "Draw here"))
      (is (screen-contains app "Pong"))
      (is (screen-contains app "World"))
      (is (screen-contains app "Rects"))
      (is (screen-contains app "You are here"))
      ;; The label moves with the keys: three columns of the world are about one cell.
      (let ((before (first (screen-position app "You are here"))))
        (send-keys app #\l #\l #\l #\l #\l #\l #\l #\l #\l #\l #\l #\l #\l #\l #\l #\l #\l #\l #\l #\l)
        (is (= 20 (gallery-slot app package "X")))
        (is (> (first (screen-position app "You are here")) before)))
      (send-keys app #\j #\j)
      (is (= 2 (gallery-slot app package "Y")))
      ;; Dragging the mouse over the sheet leaves marks in it, and the marker can be changed.
      (let ((empty (count-marks app 3 11 1 38)))
        (send-messages app (append (list (mouse-event :down :left 5 8))
                                   (loop for column from 5 to 20
                                         collect (mouse-event :drag :left column 8))
                                   (list (mouse-event :up :left 20 8))))
        (is (> (count-marks app 3 11 1 38) empty)))
      (is (eq :dot (gallery-slot app package "MARKER")))
      (send-keys app :enter)
      (is (eq :braille (gallery-slot app package "MARKER")))
      (send-messages app (make-list 8 :initial-element (key :enter)))
      (is (eq :dot (gallery-slot app package "MARKER")))
      ;; The ball moves on its own ticks.
      (let ((ball (gallery-slot app package "BALL-X")))
        (send-messages app (make-list 5 :initial-element :tick))
        (is (/= ball (gallery-slot app package "BALL-X"))))
      (send-keys app #\q)
      (is (wait-until-stopped app))
      (is (null (app-errors app))))))

;;; flex

(test gallery-flex-widths-are-ratatuis
  (is (null (load-gallery "flex")))
  (let ((widths (gallery-symbol "TUILISP-GALLERY-FLEX" "EXAMPLE-WIDTHS")))
    ;; Legacy gives the excess to the last constraint, Start leaves it empty.
    (is (equal '(20 20 60) (funcall widths '((:length 20) (:length 20) (:percentage 20)) :legacy 0 100)))
    (is (equal '(20 20 20) (funcall widths '((:length 20) (:length 20) (:percentage 20)) :start 0 100)))
    (is (equal '(30 60) (funcall widths '((:fill 1) (:fill 2)) :start 0 90)))
    (is (equal '(10 10) (funcall widths '((:length 10) (:length 10)) :space-between 4 100)))))

(test gallery-flex
  (load-gallery "flex")
  (with-test-app (app (gallery-symbol "TUILISP-GALLERY-FLEX" "FLEX-EXPLORER") :width 100 :height 30 :refresh nil)
    (app-redraw app :wait t)
    (let ((package "TUILISP-GALLERY-FLEX"))
      (is (screen-contains app "Flex Layouts, spacing 0"))
      (is (screen-contains app "Legacy"))
      (is (screen-contains app "Space Between"))
      (is (screen-contains app "Min(u16) takes any excess space always"))
      (is (screen-contains app "Min(10)"))
      ;; Legacy stretches the last block of the fifth example over the rest of the row.
      (let* ((row (second (screen-position app "In Legacy, the last constraint")))
             (boxes (nth (+ row 2) (app-screen app))))
        (is (search "Percentage(20)" boxes))
        (is (char= #\│ (char boxes 99))))
      (send-keys app :right)
      (is (= 1 (gallery-slot app package "TAB")))
      (send-keys app #\+ #\+)
      (is (screen-contains app "Flex Layouts, spacing 2"))
      (send-keys app #\-)
      (is (screen-contains app "Flex Layouts, spacing 1"))
      ;; Under Start the blocks keep their lengths and the rest of the row is empty.
      (let* ((row (second (screen-position app "In Legacy, the last constraint")))
             (boxes (nth (+ row 2) (app-screen app))))
        (is (search "Length(20)" boxes))
        (is (search "Percentage(20)" boxes))
        (is (string= "" (string-trim " " (subseq boxes 63)))))
      (send-keys app :down :down)
      (is (= 2 (gallery-slot app package "SCROLL")))
      (is (not (screen-contains app "Min(u16) takes any excess space always")))
      (is (screen-contains app "Here's all constraints in one line"))
      (send-keys app :left :left)
      (is (= 6 (gallery-slot app package "TAB")))
      (send-keys app #\q)
      (is (wait-until-stopped app))
      (is (null (app-errors app))))))

;;; demo

(test gallery-demo
  (is (null (load-gallery "demo")))
  (with-test-app (app (gallery-symbol "TUILISP-GALLERY-DEMO" "DEMO") :width 80 :height 24 :refresh nil)
    (app-redraw app :wait t)
    (let ((package "TUILISP-GALLERY-DEMO"))
      (is (screen-contains app "TUILISP Demo"))
      (is (screen-contains app "Tab0"))
      (is (screen-contains app "Gauge:"))
      (is (screen-contains app "Sparkline:"))
      (is (screen-contains app "LineGauge:"))
      (is (screen-contains app "> Item1"))
      (is (screen-contains app "Event2"))
      (is (screen-contains app "Bar chart"))
      ;; The enhanced graphics draw the line gauge with thick lines, and t turns them off.
      (is (screen-contains app "━"))
      (send-keys app #\t)
      (is (not (screen-contains app "━")))
      (send-keys app #\t)
      (send-keys app #\j #\j)
      (is (screen-contains app "> Item3"))
      (is (= 2 (list-state-selected (gallery-slot app package "TASK-STATE"))))
      ;; Second tab: the servers and the map.
      (send-keys app :right)
      (is (= 1 (gallery-slot app package "TAB")))
      (is (screen-contains app "Servers"))
      (is (screen-contains app "Asia-1"))
      (is (screen-contains app "Failure"))
      (is (screen-contains app "World"))
      (is (screen-contains app "X"))
      ;; Third tab: the table of colors.
      (send-keys app :tab)
      (is (screen-contains app "Colors"))
      (is (screen-contains app "Light Cyan"))
      (is (screen-contains app "Foreground"))
      ;; And around to the first one again.
      (send-keys app :tab)
      (is (screen-contains app "Gauge:"))
      (send-keys app #\q)
      (is (wait-until-stopped app))
      (is (null (app-errors app))))))

;;; calendar

(test gallery-calendar-moves-by-months
  (is (null (load-gallery "calendar")))
  (let ((shift (gallery-symbol "TUILISP-GALLERY-CALENDAR" "SHIFT-MONTH")))
    (is (date= (date 2026 2 28) (funcall shift (date 2026 1 31) 1)))
    (is (date= (date 2027 1 15) (funcall shift (date 2026 12 15) 1)))
    (is (date= (date 2025 12 31) (funcall shift (date 2026 1 31) -1)))
    (is (date= (date 2024 2 29) (funcall shift (date 2024 3 31) -1)))))

(defun cells-where (app predicate)
  "The symbols of the cells of the buffer of APP that PREDICATE accepts, in reading order."
  (let ((buffer (test-backend-buffer (app-backend app)))
        (symbols '()))
    (do-rect-positions ((column row) (buffer-area buffer))
      (let ((cell (buffer-ref buffer column row)))
        (when (funcall predicate cell) (push (cell-symbol cell) symbols))))
    (nreverse symbols)))

(test gallery-calendar
  (load-gallery "calendar")
  (let ((state (funcall (gallery-symbol "TUILISP-GALLERY-CALENDAR" "MAKE-CALENDAR-EXPLORER")
                        :selected (date 2026 3 15))))
    (with-test-app (app state :width 90 :height 30 :refresh nil)
      (app-redraw app :wait t)
      (let ((package "TUILISP-GALLERY-CALENDAR"))
        (is (screen-contains app "Calendar Example"))
        (is (screen-contains app "Current date: 2026-03-15 | Current style: Default"))
        (is (screen-contains app "January 2026"))
        (is (screen-contains app "December 2026"))
        (is (not (screen-contains app "Su Mo")))
        ;; The selected day is drawn white on red, the only cells of that color.
        (flet ((selected-cells ()
                 (cells-where app (lambda (cell)
                                    (and (eq :red (cell-bg cell)) (eq :white (cell-fg cell)))))))
          (is (equal '("1" "5") (selected-cells)))
          (send-keys app #\l)
          (is (screen-contains app "Current date: 2026-03-16"))
          (is (equal '("1" "6") (selected-cells)))
          (send-keys app #\j)
          (is (screen-contains app "Current date: 2026-03-23"))
          (send-keys app :up :up :left)
          (is (screen-contains app "Current date: 2026-03-08"))
          (send-keys app #\n)
          (is (screen-contains app "Current date: 2026-04-08"))
          (send-keys app #\p #\p)
          (is (screen-contains app "Current date: 2026-02-08")))
        ;; The styles cycle through the weekday header and back.
        (send-keys app #\s)
        (is (screen-contains app "Current style: Show Surrounding"))
        (send-keys app #\s)
        (is (screen-contains app "Current style: Show Weekdays Header"))
        (is (screen-contains app "Su Mo Tu We Th Fr Sa"))
        (send-keys app #\s #\s #\s #\s)
        (is (screen-contains app "Current style: Default"))
        (is (= 0 (gallery-slot app package "STYLE-INDEX")))
        (send-keys app #\q)
        (is (wait-until-stopped app))
        (is (null (app-errors app)))))))

;;; inline

(test gallery-inline
  (is (null (load-gallery "inline")))
  (let* ((backend (make-recording-backend 40 14))
         (app (start-app (gallery-symbol "TUILISP-GALLERY-INLINE" "DOWNLOADS")
                         :backend backend :viewport '(:inline 8) :refresh nil :poll 0.01)))
    (unwind-protect
         (progn
           (app-redraw app :wait t)
           (is (screen-contains app "Downloads:"))
           (is (screen-contains app "Download  1"))
           (is (screen-contains app "Download  4"))
           (is (not (screen-contains app "Download  5")))
           ;; Every message is a step of every worker; the app ends when the last download is done.
           (loop repeat 400
                 while (app-running-p app)
                 do (app-send app :tick))
           (is (wait-until-stopped app))
           (let ((printed (append (test-backend-scrollback-lines backend)
                                  (test-backend-lines backend))))
             (loop for id from 1 to 10
                   do (is (some (lambda (line) (search (format nil "Finished download ~D " id) line))
                                printed)
                          "download ~D was not printed above the viewport" id)))
           (is (null (app-errors app))))
      (stop-app app :force t))))

(test gallery-inline-quits-on-q
  (load-gallery "inline")
  (let* ((backend (make-recording-backend 40 14))
         (app (start-app (gallery-symbol "TUILISP-GALLERY-INLINE" "DOWNLOADS")
                         :backend backend :viewport '(:inline 8) :refresh nil :poll 0.01)))
    (unwind-protect
         (progn
           (app-send app (key #\q) :wait t)
           (is (wait-until-stopped app))
           (is (null (app-errors app))))
      (stop-app app :force t))))
