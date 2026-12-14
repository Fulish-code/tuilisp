;;;; tests/calendar.lisp
;;;;
;;;; Ported from ratatui-widgets/src/calendar.rs, with the dates of src/date.lisp. The tests that
;;;; draw whole months are new: Ratatui's tests only check the sizes.

(in-package #:tuilisp/tests)

(def-suite calendar :in tuilisp)
(in-suite calendar)

(test event-store
  (let ((a (date 2023 1 1))
        (b (date 2023 1 2))
        (b-style (style :bg :red :fg :blue))
        (store (make-calendar-event-store)))
    (calendar-event-store-add store b b-style)
    ;; a date that was not added looks up as the default style
    (is (equalp (style) (date-style store a)))
    ;; a date that was added returns the style it was given
    (is (equalp b-style (date-style store b)))
    ;; the last write wins
    (calendar-event-store-add store b (style :fg :green))
    (is (equalp (style :fg :green) (calendar-event-store-style store b)))))

(test event-store-from-a-list
  (let ((store (make-calendar-event-store (list (list (date 2024 2 29) :red)
                                                (list (date 2024 3 1) (style :fg :blue))))))
    (is (equalp (style :fg :red) (date-style store (date 2024 2 29))))
    (is (equalp (style :fg :blue) (date-style store (date 2024 3 1))))
    (is (equalp (style) (date-style store (date 2024 3 2))))))

(test today
  (let ((store (calendar-event-store-today (style :fg :red))))
    (is (equalp (style :fg :red) (date-style store (date-today))))))

(test date-stylers
  (is (equalp (style) (date-style nil (date 2023 1 1))))
  (is (equalp (style :fg :red)
              (date-style (lambda (date) (and (= 1 (date-day date)) :red)) (date 2023 1 1))))
  (is (equalp (style) (date-style (lambda (date) (declare (ignore date)) nil) (date 2023 1 2)))))

(test render-in-minimal-buffer
  ;; This should not fail, even if the buffer is too small to render the calendar.
  (let ((buffer (buffer (rect 0 0 1 1))))
    (render (make-monthly (date 1984 1 1)) (buffer-area buffer) buffer)
    (assert-buffer= (lines-buffer " ") buffer)))

(test render-in-zero-size-buffer
  (let ((buffer (buffer (rect-zero))))
    (render (make-monthly (date 1984 1 1)) (buffer-area buffer) buffer)))

(test calendar-width-reflects-grid-layout
  (is (= 21 (monthly-width (make-monthly (date 2023 1 1))))))

(test calendar-height-counts-weeks-and-headers
  (let ((date (date 2015 2 1)))
    (is (= 4 (monthly-height (make-monthly date))))
    (is (= 6 (monthly-height (make-monthly date :show-month-header (style)
                                                :show-weekdays-header (style)))))))

(test calendar-dimensions-examples
  ;; Feb 2015 starts Sunday and spans 4 rows.
  (let ((feb-2015 (date 2015 2 1)))
    (is (= 21 (monthly-width (make-monthly feb-2015))) "4w base width")
    (is (= 4 (monthly-height (make-monthly feb-2015))) "Feb 2015 rows")
    (is (= 6 (monthly-height (make-monthly feb-2015 :show-month-header (style)
                                                    :show-weekdays-header (style))))
        "Headers add 2 rows")
    (let ((cal (make-monthly feb-2015 :block (bordered-block :padding (padding 2 3 1 2)))))
      (is (= 28 (monthly-width cal)) "Padding widens width")
      (is (= 9 (monthly-height cal)) "Padding grows height")))
  ;; Feb 2024 starts Thursday and spans 5 rows.
  (let ((feb-2024 (date 2024 2 1)))
    (is (= 21 (monthly-width (make-monthly feb-2024))) "5w base width")
    (is (= 5 (monthly-height (make-monthly feb-2024))) "Feb 2024 rows")
    (is (= 7 (monthly-height (make-monthly feb-2024 :show-month-header (style)
                                                    :show-weekdays-header (style))))
        "Headers add 2 rows (5w)")
    (let ((cal (make-monthly feb-2024 :block (bordered-block))))
      (is (= 23 (monthly-width cal)) "Border adds 2 cols")
      (is (= 7 (monthly-height cal)) "Border adds 2 rows")))
  ;; Apr 2023 starts Saturday and spans 6 rows.
  (let ((apr-2023 (date 2023 4 1)))
    (is (= 21 (monthly-width (make-monthly apr-2023))) "6w base width")
    (is (= 6 (monthly-height (make-monthly apr-2023))) "Apr 2023 rows")
    (is (= 8 (monthly-height (make-monthly apr-2023 :show-month-header (style)
                                                    :show-weekdays-header (style))))
        "Headers add 2 rows (6w)")
    (let ((cal (make-monthly apr-2023 :block (bordered-block :padding (padding-symmetric 1 1)))))
      (is (= 25 (monthly-width cal)) "Symmetric padding width")
      (is (= 10 (monthly-height cal)) "Symmetric padding height"))))

(test sunday-based-weeks-shapes
  (let ((sunday-start (date 2015 2 11))
        (saturday-start (date 2023 4 9))
        (leap-year (date 2024 2 29)))
    (is (= 4 (tuilisp::sunday-based-weeks sunday-start)))
    (is (= 6 (tuilisp::sunday-based-weeks saturday-start)))
    (is (= 5 (tuilisp::sunday-based-weeks leap-year)))))

;;; Drawing months

(defun render-monthly (monthly width height)
  (let ((buffer (buffer (rect 0 0 width height))))
    (render monthly (buffer-area buffer) buffer)
    buffer))

(test monthly-draws-a-month
  (assert-buffer= (lines-buffer "              1  2  3"
                                "  4  5  6  7  8  9 10"
                                " 11 12 13 14 15 16 17"
                                " 18 19 20 21 22 23 24"
                                " 25 26 27 28 29      ")
                  (render-monthly (make-monthly (date 2024 2 14)) 21 5)))

(test monthly-draws-headers-and-surrounding-days
  (let ((buffer (render-monthly (make-monthly (date 2024 2 14) :show-surrounding (style :fg :gray)
                                                               :show-weekdays-header (style :fg :red)
                                                               :show-month-header (style :fg :blue))
                                21 7)))
    (assert-buffer= (let ((expected (lines-buffer "    February 2024    "
                                                  " Su Mo Tu We Th Fr Sa"
                                                  " 28 29 30 31  1  2  3"
                                                  "  4  5  6  7  8  9 10"
                                                  " 11 12 13 14 15 16 17"
                                                  " 18 19 20 21 22 23 24"
                                                  " 25 26 27 28 29  1  2")))
                      (buffer-set-style expected (rect 0 0 21 1) (style :fg :blue))
                      (buffer-set-style expected (rect 0 1 21 1) (style :fg :red))
                      ;; only the digits of the days are styled, not the gutters
                      (dolist (x '(1 4 7 10 16 19))
                        (buffer-set-style expected (rect x (if (< x 12) 2 6) 2 1)
                                          (style :fg :gray)))
                      expected)
                    buffer)))

(test monthly-styles-dates
  (let* ((store (make-calendar-event-store (list (list (date 2024 2 14) (style :bg :red)))))
         (buffer (render-monthly (make-monthly (date 2024 2 1) :events store
                                                               :default-style (style :fg :green))
                                 21 5)))
    ;; the 14th is in the third row, the fifth column of days
    (let ((cell (buffer-ref buffer 11 2)))
      (is (string= "4" (cell-symbol cell)))
      (is (eq :green (cell-fg cell)))
      (is (eq :red (cell-bg cell))))
    (is (eq :reset (cell-bg (buffer-ref buffer 8 2))))
    (is (eq :green (cell-fg (buffer-ref buffer 8 2))))
    ;; the gutter has no style, except for the background of the default style
    (is (eq :reset (cell-fg (buffer-ref buffer 0 1))))
    ;; days of other months are blank
    (is (string= " " (cell-symbol (buffer-ref buffer 1 0))))))

(test monthly-with-a-block
  (let ((buffer (render-monthly (make-monthly (date 2023 1 1) :block (bordered-block)) 23 8)))
    (is (string= "1" (cell-symbol (buffer-ref buffer 3 1))))
    (is (string= (u #x250C) (cell-symbol (buffer-ref buffer 0 0))))
    (is (string= "8" (cell-symbol (buffer-ref buffer 3 2))))))

(test monthly-can-be-changed-with-monthly-with
  (let ((monthly (monthly-with (make-monthly (date 2023 1 1)) :show-month-header (style)
                                                               :display-date (date 2023 2 1))))
    (is (date= (date 2023 2 1) (monthly-display-date monthly)))
    (is (= 6 (monthly-height monthly)))
    (is (= 5 (monthly-height (monthly-with monthly :show-month-header nil))))))
