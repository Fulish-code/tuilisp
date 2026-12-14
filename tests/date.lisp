;;;; tests/date.lisp
;;;;
;;;; Tests of the in-house civil calendar (src/date.lisp). The `time` crate that Ratatui uses has
;;;; its own tests; these check the same facts: leap years, month lengths, weekdays, week numbers
;;;; and the conversions to day numbers, also against the Lisp clock functions.

(in-package #:tuilisp/tests)

(def-suite date :in tuilisp)
(in-suite date)

(test leap-years
  (do-cases ((year expected)
             (1900 nil) (2000 t) (2023 nil) (2024 t) (2100 nil) (2400 t) (0 t) (-4 t) (-100 nil))
    (is (eq expected (leap-year-p year)))))

(test days-in-month
  (is (equal '(31 28 31 30 31 30 31 31 30 31 30 31)
             (loop for month from 1 to 12 collect (days-in-month 2023 month))))
  (is (= 29 (days-in-month 2024 2)))
  (is (= 28 (days-in-month 1900 2)))
  (signals type-error (days-in-month 2023 13)))

(test date-validity
  (is (date-valid-p 2024 2 29))
  (is (not (date-valid-p 2023 2 29)))
  (is (not (date-valid-p 2023 4 31)))
  (is (not (date-valid-p 2023 0 1)))
  (is (not (date-valid-p 2023 1 0)))
  (signals error (date 2023 2 29))
  (is (date-p (date 2023 12 31))))

(test date-accessors-and-comparison
  (let ((d (date 2023 1 2)))
    (is (= 2023 (date-year d)))
    (is (= 1 (date-month d)))
    (is (= 2 (date-day d)))
    (is (date= d (date 2023 1 2)))
    (is (equalp d (date 2023 1 2)))
    (is (not (date= d (date 2023 1 3))))
    (is (date< d (date 2023 1 3)))
    (is (date< (date 2022 12 31) d))
    (is (not (date< d d)))
    (is (string= "#<DATE 2023-01-02>" (prin1-to-string d)))))

(test day-numbers
  (is (= 0 (date-day-number (date 1970 1 1))))
  (is (= 1 (date-day-number (date 1970 1 2))))
  (is (= -1 (date-day-number (date 1969 12 31))))
  (is (= 19358 (date-day-number (date 2023 1 1))))
  (is (= 11017 (date-day-number (date 2000 3 1))))
  (is (date= (date 2000 2 29) (date-from-day-number 11016))))

(test day-numbers-round-trip
  (loop for number from -800000 to 800000 by 37
        do (let ((date (date-from-day-number number)))
             (is (date-valid-p (date-year date) (date-month date) (date-day date)))
             (is (= number (date-day-number date))))))

(test every-day-follows-the-previous-one
  (let ((date (date 1999 12 25)))
    (loop repeat 800
          do (let ((next (date-add-days date 1)))
               (is (date< date next))
               (is (= (1+ (date-day-number date)) (date-day-number next)))
               (is (= (mod (1+ (date-weekday date)) 7) (date-weekday next)))
               (setf date next)))))

(test date-add-days
  (is (date= (date 2024 3 1) (date-add-days (date 2024 2 29) 1)))
  (is (date= (date 2023 3 1) (date-add-days (date 2023 2 28) 1)))
  (is (date= (date 2023 1 1) (date-add-days (date 2022 12 31) 1)))
  (is (date= (date 2022 12 31) (date-add-days (date 2023 1 1) -1)))
  (is (date= (date 2023 1 1) (date-add-days (date 2023 1 1) 0)))
  (is (date= (date 2024 1 1) (date-add-days (date 2023 1 1) 365))))

(test weekdays
  ;; 0 is Sunday
  (is (= 4 (date-weekday (date 1970 1 1))))
  (is (= 0 (date-weekday (date 2023 1 1))))
  (is (= 0 (date-weekday (date 2015 2 1))))
  (is (= 4 (date-weekday (date 2024 2 1))))
  (is (= 6 (date-weekday (date 2023 4 1))))
  (is (= 1 (date-weekday (date 2000 1 3))))
  (is (= 2 (date-weekday (date 1900 1 2)))))

(test weekdays-agree-with-the-lisp-clock
  ;; DECODE-UNIVERSAL-TIME numbers the weekdays from Monday = 0
  (loop for year from 1900 to 2030 by 7
        do (loop for month from 1 to 12
                 do (let* ((date (date year month (min 28 (+ 1 (* 2 month)))))
                           (universal (encode-universal-time 0 0 12 (date-day date) month year 0))
                           (clock-weekday (nth-value 6 (decode-universal-time universal 0))))
                      (is (= (mod (1+ clock-weekday) 7) (date-weekday date)))))))

(test ordinal-days
  (is (= 1 (date-ordinal (date 2023 1 1))))
  (is (= 365 (date-ordinal (date 2023 12 31))))
  (is (= 366 (date-ordinal (date 2024 12 31))))
  (is (= 60 (date-ordinal (date 2024 2 29)))))

(test sunday-based-weeks
  (is (= 1 (date-sunday-based-week (date 2023 1 1))))
  (is (= 0 (date-sunday-based-week (date 2022 1 1))))
  (is (= 1 (date-sunday-based-week (date 2022 1 2))) "2022-01-02 is the first Sunday of 2022")
  (is (= 52 (date-sunday-based-week (date 2022 12 31))))
  (is (= 5 (date-sunday-based-week (date 2015 2 1))))
  (is (= 8 (date-sunday-based-week (date 2015 2 28)))))

(test date-with-day
  (is (date= (date 2024 2 1) (date-with-day (date 2024 2 29) 1)))
  (signals error (date-with-day (date 2023 2 1) 29)))

(test month-names
  (is (string= "January" (month-name 1)))
  (is (string= "December" (month-name 12)))
  (signals type-error (month-name 0)))

(test today-is-a-valid-date
  (let ((today (date-today)))
    (is (date-valid-p (date-year today) (date-month today) (date-day today)))
    (is (<= 2000 (date-year today)))))
