;;;; src/calendar.lisp
;;;;
;;;; The monthly calendar widget. Port of ratatui-widgets/src/calendar.rs, with the dates of
;;;; date.lisp in place of the `time` crate.
;;;;
;;;; A calendar shows the month of its display date in rows of weeks that start on Sunday. Each day
;;;; takes a column of three cells: a space and the two digits of the day. The style of a day comes
;;;; from the default style of the calendar patched with a style that a date styler gives for that
;;;; date. A date styler is a CALENDAR-EVENT-STORE, a function of a date that returns a style
;;;; designator, or NIL for no styling.

(in-package #:tuilisp)

;;; Date stylers

(defstruct (calendar-event-store (:constructor %make-calendar-event-store (table))
                                 (:copier nil)
                                 (:predicate calendar-event-store-p))
  "A date styler that has a style for some dates. Ratatui's CalendarEventStore."
  (table nil :read-only t))

(defun make-calendar-event-store (&optional events)
  "A store of styles for dates. EVENTS is a list of lists (DATE STYLE) to start with, STYLE being
a style designator; if a date is in the list more than once the last style wins."
  (let ((store (%make-calendar-event-store (make-hash-table))))
    (dolist (event events store)
      (calendar-event-store-add store (first event) (second event)))))

(defun calendar-event-store-add (store date style)
  "Give DATE the style STYLE, a style designator, in STORE. Replaces the style it had. Returns
STORE."
  (setf (gethash (date-day-number date) (calendar-event-store-table store)) (ensure-style style))
  store)

(defun calendar-event-store-style (store date)
  "The style STORE has for DATE, the empty style if it has none."
  (or (gethash (date-day-number date) (calendar-event-store-table store)) (style)))

(defun calendar-event-store-today (style)
  "A store that has the style STYLE, a style designator, for today's date (see DATE-TODAY).
Ratatui's CalendarEventStore::today."
  (make-calendar-event-store (list (list (date-today) style))))

(defmethod print-object ((store calendar-event-store) stream)
  (with-debug-output (store stream)
    (format stream "~D dates" (hash-table-count (calendar-event-store-table store)))))

(defgeneric date-style (styler date)
  (:documentation "The style a date styler gives to DATE. Ratatui's DateStyler::get_style.")
  (:method ((styler null) date)
    (declare (ignore date))
    (style))
  (:method ((styler function) date)
    (ensure-style (funcall styler date)))
  (:method ((styler calendar-event-store) date)
    (calendar-event-store-style styler date)))

;;; The widget

(defstruct (monthly (:constructor %make-monthly (display-date events show-surrounding
                                                 show-weekdays-header show-month-header
                                                 default-style block))
                    (:copier nil)
                    (:predicate monthly-p))
  "A calendar of the month that contains a date. The three SHOW parts are styles, or NIL if that
part is not shown. Ratatui's Monthly."
  (display-date nil :type date :read-only t)
  (events nil :read-only t)
  (show-surrounding nil :type (or null style) :read-only t)
  (show-weekdays-header nil :type (or null style) :read-only t)
  (show-month-header nil :type (or null style) :read-only t)
  (default-style (style) :type style :read-only t)
  (block nil :read-only t))

(defun make-monthly (display-date &key events show-surrounding show-weekdays-header
                                    show-month-header default-style block)
  "A calendar of the month of DISPLAY-DATE, a date. EVENTS is a date styler (see the top of this
file). Each of SHOW-SURROUNDING (the days of the neighbouring months that fill the first and the
last row, in this style patched with the style of the date), SHOW-WEEKDAYS-HEADER (a row of
weekday abbreviations) and SHOW-MONTH-HEADER (a row with the month and the year) is a style
designator, which turns it on, or NIL, which leaves it out; give (STYLE) for the default style.
DEFAULT-STYLE is the style of the days that no event styles, and BLOCK a block that goes around the
calendar. Ratatui's Monthly::new with its builder methods."
  (check-type display-date date)
  (check-type events (or null function calendar-event-store))
  (check-type block (or null block-widget))
  (%make-monthly display-date events
                 (and show-surrounding (ensure-style show-surrounding))
                 (and show-weekdays-header (ensure-style show-weekdays-header))
                 (and show-month-header (ensure-style show-month-header))
                 (ensure-style default-style) block))

(defun monthly-with (monthly &key (display-date (monthly-display-date monthly))
                               (events (monthly-events monthly))
                               (show-surrounding (monthly-show-surrounding monthly))
                               (show-weekdays-header (monthly-show-weekdays-header monthly))
                               (show-month-header (monthly-show-month-header monthly))
                               (default-style (monthly-default-style monthly))
                               (block (monthly-block monthly)))
  "MONTHLY with some of its parts replaced. The keywords are those of MAKE-MONTHLY, and a part
that is not given stays as it is (give NIL to turn off a header or the surrounding days)."
  (make-monthly display-date :events events :show-surrounding show-surrounding
                             :show-weekdays-header show-weekdays-header
                             :show-month-header show-month-header :default-style default-style
                             :block block))

(defmethod print-object ((monthly monthly) stream)
  (with-debug-output (monthly stream)
    (format stream "~A ~D" (month-name (date-month (monthly-display-date monthly)))
            (date-year (monthly-display-date monthly)))))

(defun sunday-based-weeks (display-date)
  "The number of rows of weeks, starting on Sunday, that the month of DISPLAY-DATE needs."
  (let* ((first-of-month (date-with-day display-date 1))
         (last-of-month (date-with-day first-of-month (days-in-month (date-year first-of-month)
                                                                     (date-month first-of-month)))))
    (1+ (sat- (date-sunday-based-week last-of-month) (date-sunday-based-week first-of-month)))))

(defun monthly-width (monthly)
  "The width MONTHLY needs: seven days of three cells, and the space of its block."
  (let ((width (* 7 3)))
    (when (monthly-block monthly)
      (multiple-value-bind (left right) (block-horizontal-space (monthly-block monthly))
        (setf width (sat+ (sat+ width left) right))))
    width))

(defun monthly-height (monthly)
  "The height MONTHLY needs: a row for each week and for each header, and the space of its
block."
  (let ((height (+ (sunday-based-weeks (monthly-display-date monthly))
                   (if (monthly-show-month-header monthly) 1 0)
                   (if (monthly-show-weekdays-header monthly) 1 0))))
    (when (monthly-block monthly)
      (multiple-value-bind (top bottom) (block-vertical-space (monthly-block monthly))
        (setf height (sat+ (sat+ height top) bottom))))
    height))

(defun monthly-default-background (monthly)
  "A style with only the background of the default style of MONTHLY."
  (let ((bg (style-bg (monthly-default-style monthly))))
    (if bg (style :bg bg) (style))))

(defun monthly-format-date (monthly date)
  "The span of the two digits of DATE, styled as MONTHLY says, or two spaces for a day of
another month if they are not shown."
  (let ((default (monthly-default-style monthly))
        (event-style (date-style (monthly-events monthly) date)))
    (cond ((= (date-month date) (date-month (monthly-display-date monthly)))
           (span (format nil "~2D" (date-day date)) (patch-style default event-style)))
          ((null (monthly-show-surrounding monthly))
           (span "  " (monthly-default-background monthly)))
          (t
           (span (format nil "~2D" (date-day date))
                 (patch-style (patch-style default (monthly-show-surrounding monthly))
                              event-style))))))

(defun render-monthly-days (monthly area days-area buffer)
  (let* ((display-date (monthly-display-date monthly))
         (first-of-month (date-with-day display-date 1))
         (current (date-add-days first-of-month (- (date-weekday first-of-month))))
         (next-month (1+ (mod (date-month display-date) 12)))
         (y (rect-y days-area)))
    ;; go through all the weeks that have a day of the month
    (loop until (= (date-month current) next-month)
          do (let ((spans '()))
               (dotimes (i 7)
                 ;; The gutter is drawn here to avoid styling the space in MONTHLY-FORMAT-DATE
                 (push (span " " (if (zerop i) (style) (monthly-default-background monthly)))
                       spans)
                 (push (monthly-format-date monthly current) spans)
                 (setf current (date-add-days current 1)))
               (when (> (rect-height (buffer-area buffer)) y)
                 (buffer-set-line buffer (rect-x days-area) y
                                  (line-with-spans (line nil) (nreverse spans))
                                  (rect-width area)))
               (incf y)))))

(defmethod render ((monthly monthly) area buffer)
  (render (monthly-block monthly) area buffer)
  (let ((area (block-inner (monthly-block monthly) area)))
    (destructuring-bind (month-header days-header days-area)
        (split (layout-vertical (list (if (monthly-show-month-header monthly) 1 0)
                                      (if (monthly-show-weekdays-header monthly) 1 0)
                                      (constraint-fill 1)))
               area)
      (when (monthly-show-month-header monthly)
        (let ((date (monthly-display-date monthly)))
          (render (line (format nil "~A ~D" (month-name (date-month date)) (date-year date))
                        :style (monthly-show-month-header monthly) :alignment :center)
                  month-header buffer)))
      (when (monthly-show-weekdays-header monthly)
        (render (span " Su Mo Tu We Th Fr Sa" (monthly-show-weekdays-header monthly))
                days-header buffer))
      (render-monthly-days monthly area days-area buffer)))
  nil)
