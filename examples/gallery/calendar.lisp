;;;; examples/gallery/calendar.lisp
;;;;
;;;; Port of Ratatui's examples/apps/calendar-explorer: the twelve months of the year of the
;;;; selected date as monthly calendars, with holidays and seasons colored and today and the
;;;; selected day highlighted. h/j/k/l or the arrows move the selection by a day or a week, n and p
;;;; (or Tab and Shift+Tab) change the month, s cycles through six styles of calendar, q quits.
;;;;
;;;; What differs: dates are TUILISP's own DATE structure (there is no time crate), and moving to
;;;; another month keeps the day when the month has it and otherwise moves to its last day, where
;;;; the original would panic on the 31st. The selected date starts as today and can be given to
;;;; MAKE-CALENDAR-EXPLORER.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-app")' --load examples/gallery/calendar.lisp \
;;;;        --eval '(tuilisp-gallery-calendar:main)' --eval '(quit)'

(defpackage #:tuilisp-gallery-calendar
  (:use #:cl #:tuilisp)
  (:export #:main #:calendar-explorer #:make-calendar-explorer #:shift-month))

(in-package #:tuilisp-gallery-calendar)

(defparameter *calendar-styles*
  '("Default" "Show Surrounding" "Show Weekdays Header" "Show Surrounding and Weekdays Header"
    "Show Month Header" "Show Month Header and Weekdays Header"))

(define-style selected-style :white :on :red :bold)
(define-style holiday-style :red :underlined)
(define-style season-style :green :on :black :underlined)

(defun shift-month (date months)
  "DATE moved MONTHS months, to the last day of the month if that month is shorter."
  (let* ((index (+ (* 12 (date-year date)) (1- (date-month date)) months))
         (year (floor index 12))
         (month (1+ (mod index 12))))
    (date year month (min (date-day date) (days-in-month year month)))))

(defun events (selected)
  "The styles of today, the holidays and seasons of the year of SELECTED, and SELECTED itself."
  (let ((store (calendar-event-store-today (compose-style :bold :on :blue)))
        (year (date-year selected)))
    (loop for (y month day style) in `((,year 1 1 ,holiday-style) (,(1+ year) 1 1 ,holiday-style)
                                       (,year 2 2 ,holiday-style) (,year 4 1 ,holiday-style)
                                       (,year 4 22 ,holiday-style) (,year 5 4 ,holiday-style)
                                       (,year 12 23 ,holiday-style) (,year 12 31 ,holiday-style)
                                       (,year 3 22 ,season-style) (,year 6 21 ,season-style)
                                       (,year 9 22 ,season-style) (,year 12 21 ,season-style))
          do (calendar-event-store-add store (date y month day) style))
    (calendar-event-store-add store selected selected-style)))

(defun month-calendar (style-index date events)
  "The calendar of the month of DATE in the STYLE-INDEXth of the styles."
  (let ((base (compose-style :bold :on (rgb 50 50 50))))
    (make-monthly date :events events :default-style base
                       :show-month-header (if (= style-index 4)
                                              (compose-style :bold :green)
                                              (style))
                       :show-surrounding (and (member style-index '(1 3)) (compose-style :dim))
                       :show-weekdays-header (case style-index
                                               ((2 3) (compose-style :bold :green))
                                               (5 (compose-style :bold :dim :light-yellow))))))

(define-app calendar-explorer
    ((selected (date-today))
     (style-index 0))
  (:minimum-size 80 26)
  (:update (state message)
    (key-case message
      (#\q :quit)
      (#\s (setf style-index (mod (1+ style-index) (length *calendar-styles*))))
      ((#\n :tab) (setf selected (shift-month selected 1)))
      ((#\p (:shift :tab) :backtab) (setf selected (shift-month selected -1)))
      ((#\h :left) (setf selected (date-add-days selected -1)))
      ((#\l :right) (setf selected (date-add-days selected 1)))
      ((#\j :down) (setf selected (date-add-days selected 7)))
      ((#\k :up) (setf selected (date-add-days selected -7)))))
  (:view (state frame)
    (with-layout (:vertical 3 (:fill 1) :in frame) (header body)
      (render-widget frame
                     (centered (ensure-text
                                (list (bold "Calendar Example")
                                      "<q> Quit | <s> Change Style | <n> Next Month | <p> Previous Month, <hjkl> Move"
                                      (format nil "Current date: ~4,'0D-~2,'0D-~2,'0D | Current style: ~A"
                                              (date-year selected) (date-month selected)
                                              (date-day selected) (nth style-index *calendar-styles*)))))
                     header)
      (let ((events (events selected))
            (rows (split (layout :vertical (make-list 3 :initial-element '(:ratio 1 3)) :margin 1) body)))
        (loop for row in rows
              for first-month from 1 by 4
              do (loop for cell in (split (layout :horizontal (make-list 4 :initial-element '(:ratio 1 4)))
                                          row)
                       for month from first-month
                       do (render-widget frame
                                         (month-calendar style-index
                                                         (date (date-year selected) month 1)
                                                         events)
                                         cell)))))))

(defun main ()
  "Run the calendar example on the terminal."
  (tuilisp-app:run-app 'calendar-explorer))
