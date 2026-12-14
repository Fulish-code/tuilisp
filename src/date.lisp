;;;; src/date.lisp
;;;;
;;;; Dates of the proleptic Gregorian calendar, computed in-house so that the calendar widget
;;;; needs no library: leap years, the length of the months, the day of the week, the day number
;;;; (days since 1970-01-01) and the week of the year. It plays the role of the `time` crate's Date
;;;; in ratatui-widgets/src/calendar.rs. The algorithms are the civil-calendar conversions of
;;;; Howard Hinnant, in exact integer arithmetic.
;;;;
;;;; Months are integers from 1 (January) to 12 (December). Weekdays are integers from 0 (Sunday)
;;;; to 6 (Saturday), as Rust's Weekday::number_days_from_sunday.

(in-package #:tuilisp)

(defun leap-year-p (year)
  "True if YEAR is a leap year of the Gregorian calendar."
  (check-type year integer)
  (and (zerop (mod year 4))
       (or (plusp (mod year 100)) (zerop (mod year 400)))))

(defun days-in-month (year month)
  "The number of days of MONTH (1 to 12) of YEAR. Rust's Month::length."
  (check-type month (integer 1 12))
  (case month
    (2 (if (leap-year-p year) 29 28))
    ((4 6 9 11) 30)
    (t 31)))

(defun date-valid-p (year month day)
  "True if YEAR, MONTH and DAY make a date that exists."
  (and (integerp year) (typep month '(integer 1 12)) (integerp day)
       (<= 1 day (days-in-month year month))))

(defstruct (date (:constructor %date (year month day))
                 (:copier nil)
                 (:predicate date-p))
  "A day of the Gregorian calendar: year, month (1 to 12) and day of the month. Dates are
immutable; compare them with DATE=, DATE< and EQUALP."
  (year 1970 :type integer :read-only t)
  (month 1 :type (integer 1 12) :read-only t)
  (day 1 :type (integer 1 31) :read-only t))

(defun date (year month day)
  "The date of the DAY of the MONTH (1 to 12) of YEAR. Signals an error if there is no such date.
Rust's Date::from_calendar_date."
  (unless (date-valid-p year month day)
    (error "invalid date: year ~S, month ~S, day ~S" year month day))
  (%date year month day))

(defmethod print-object ((date date) stream)
  (with-debug-output (date stream)
    (format stream "~4,'0D-~2,'0D-~2,'0D" (date-year date) (date-month date) (date-day date))))

(defun date-day-number (date)
  "The number of days from 1970-01-01 to DATE (negative before it)."
  (let* ((month (date-month date))
         (year (if (<= month 2) (1- (date-year date)) (date-year date)))
         (era (floor year 400))
         (year-of-era (- year (* era 400)))
         (day-of-year (+ (floor (+ (* 153 (+ month (if (> month 2) -3 9))) 2) 5)
                         (1- (date-day date))))
         (day-of-era (+ (* year-of-era 365) (floor year-of-era 4) (- (floor year-of-era 100))
                        day-of-year)))
    (+ (* era 146097) day-of-era -719468)))

(defun date-from-day-number (number)
  "The date NUMBER days after 1970-01-01 (before it if negative)."
  (check-type number integer)
  (let* ((z (+ number 719468))
         (era (floor z 146097))
         (day-of-era (- z (* era 146097)))
         (year-of-era (floor (- (+ day-of-era (floor day-of-era 36524))
                                (floor day-of-era 1460) (floor day-of-era 146096))
                             365))
         (day-of-year (- day-of-era (+ (* 365 year-of-era) (floor year-of-era 4)
                                       (- (floor year-of-era 100)))))
         (mp (floor (+ (* 5 day-of-year) 2) 153))
         (day (1+ (- day-of-year (floor (+ (* 153 mp) 2) 5))))
         (month (if (< mp 10) (+ mp 3) (- mp 9)))
         (year (+ year-of-era (* era 400))))
    (%date (if (<= month 2) (1+ year) year) month day)))

(defun date-add-days (date days)
  "The date DAYS days after DATE (before it if DAYS is negative)."
  (date-from-day-number (+ (date-day-number date) days)))

(defun date-weekday (date)
  "The day of the week of DATE: 0 for Sunday to 6 for Saturday. Rust's
Weekday::number_days_from_sunday."
  ;; 1970-01-01 was a Thursday
  (mod (+ (date-day-number date) 4) 7))

(defun date-ordinal (date)
  "The day of the year of DATE, from 1 for January 1st."
  (1+ (- (date-day-number date) (date-day-number (%date (date-year date) 1 1)))))

(defun date-sunday-based-week (date)
  "The week of the year of DATE when weeks start on Sunday and the days before the first Sunday
are in week 0. Rust's Date::sunday_based_week."
  (floor (+ (- (date-ordinal date) (date-weekday date)) 6) 7))

(defun date-with-day (date day)
  "DATE with the day of the month DAY. Signals an error if the month has no such day. Rust's
Date::replace_day."
  (date (date-year date) (date-month date) day))

(defun date= (a b)
  "True if the dates A and B are the same day."
  (and (= (date-year a) (date-year b)) (= (date-month a) (date-month b))
       (= (date-day a) (date-day b))))

(defun date< (a b)
  "True if the date A is before the date B."
  (< (date-day-number a) (date-day-number b)))

(defparameter *month-names*
  #("January" "February" "March" "April" "May" "June" "July" "August" "September" "October"
    "November" "December")
  "The English names of the months, as Rust's Month Display shows them.")

(defun month-name (month)
  "The English name of MONTH (1 to 12): \"January\" to \"December\"."
  (check-type month (integer 1 12))
  (svref *month-names* (1- month)))

(defun date-today ()
  "Today's date by the local time of the computer (the Lisp clock; no library is needed)."
  (multiple-value-bind (second minute hour day month year) (get-decoded-time)
    (declare (ignore second minute hour))
    (date year month day)))
