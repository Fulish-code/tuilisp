;;;; src/bar-group.lisp
;;;;
;;;; The bars and the groups of bars of a bar chart. Port of ratatui-widgets/src/barchart/bar.rs
;;;; and bar_group.rs. The drawing of the bars themselves is in bar-chart.lisp.

(in-package #:tuilisp)

(defun utf-8-length (string)
  "The number of bytes STRING takes in UTF-8. Ratatui's bar chart measures some values this way,
as Rust's str::len does."
  (loop for char across string
        for code = (char-code char)
        sum (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4))))

(defun safe-cell (buffer x y)
  "The cell of BUFFER at X, Y, or NIL if it is outside the buffer."
  (and (rect-contains-p (buffer-area buffer) (pos x y))
       (buffer-ref buffer x y)))

;;; Bars

(defstruct (bar (:constructor %make-bar (value label style value-style text-value))
                (:copier nil)
                (:predicate bar-p))
  "A bar of a bar chart: its value, an optional label (a line), the style of the bar, the style
of its value, and a text that is shown instead of the value. Ratatui's Bar."
  (value 0 :type u64 :read-only t)
  (label nil :type (or null line) :read-only t)
  (style (style) :type style :read-only t)
  (value-style (style) :type style :read-only t)
  (text-value nil :type (or null string) :read-only t))

(defun make-bar (value &key label style value-style text-value)
  "A bar of VALUE, an integer from 0 to 2^64-1. LABEL is a line designator shown under the bar,
STYLE and VALUE-STYLE are style designators for the bar and its value, and TEXT-VALUE is a
string shown instead of the value. Ratatui's Bar::new and Bar::with_label with its builder
methods."
  (check-type value u64)
  (check-type text-value (or null string))
  (%make-bar value (and label (ensure-line label)) (ensure-style style) (ensure-style value-style)
             text-value))

(defun bar-with (bar &key (value (bar-value bar)) (label (bar-label bar)) (style (bar-style bar))
                       (value-style (bar-value-style bar)) (text-value (bar-text-value bar)))
  "BAR with some of its parts replaced. The keywords are those of MAKE-BAR, and a part that is not
given stays as it is."
  (make-bar value :label label :style style :value-style value-style :text-value text-value))

(defun ensure-bar (designator)
  "A bar from a designator: a bar, an integer (its value) or a list (LABEL VALUE)."
  (etypecase designator
    (bar designator)
    (integer (make-bar designator))
    (cons (make-bar (second designator) :label (first designator)))))

(defmethod style-of ((bar bar)) (bar-style bar))

(defmethod restyle ((bar bar) style)
  (bar-with bar :style style))

(defmethod print-object ((bar bar) stream)
  (with-debug-output (bar stream)
    (format stream "~D" (bar-value bar))))

(defun bar-render-value-with-different-styles (bar buffer area bar-length default-value-style
                                               bar-style)
  "Draw the value of BAR on the first row of AREA. The part that is over the bar, BAR-LENGTH
bytes of the text, has the style of the value and the rest the style of the bar, as it is over
the background."
  (let* ((text (or (bar-text-value bar) (format nil "~D" (bar-value bar)))))
    (when (plusp (length text))
      (let ((style (patch-style default-value-style (bar-value-style bar))))
        (buffer-set-stringn buffer (rect-x area) (rect-y area) text bar-length style)
        (when (> (utf-8-length text) bar-length)
          ;; the end of the last character that starts before BAR-LENGTH
          (let ((split 0) (bytes 0))
            (loop for char across text
                  while (< bytes bar-length)
                  do (incf bytes (utf-8-length (string char)))
                     (incf split))
            (let ((first-length (utf-8-length (subseq text 0 split))))
              (buffer-set-stringn buffer (+ (rect-x area) first-length) (rect-y area)
                                  (subseq text split)
                                  (sat- (rect-width area) first-length)
                                  (patch-style bar-style (bar-style bar))))))))))

(defun bar-render-value (bar buffer max-width x y default-value-style ticks)
  "Draw the value of BAR centered in MAX-WIDTH columns at X, Y, if it fits (a value that
is as wide as MAX-WIDTH only does if the bar is at least a cell high)."
  (unless (zerop (bar-value bar))
    (let* ((label (or (bar-text-value bar) (format nil "~D" (bar-value bar))))
           (width (string-width label)))
      (when (or (< width max-width) (and (= width max-width) (>= ticks 8)))
        (buffer-set-string buffer (+ x (ash (sat- max-width (utf-8-length label)) -1)) y label
                           (patch-style default-value-style (bar-value-style bar)))))))

(defun bar-render-label (bar buffer max-width x y default-label-style)
  "Draw the label of BAR centered in MAX-WIDTH columns at X, Y."
  (let* ((width (min (if (bar-label bar) (line-width (bar-label bar)) 0) max-width))
         (area (rect (+ x (floor (sat- max-width width) 2)) y width 1)))
    (buffer-set-style buffer area default-label-style)
    (when (bar-label bar)
      (render (bar-label bar) area buffer))))

;;; Groups of bars

(defstruct (bar-group (:constructor %make-bar-group (label bars))
                      (:copier nil)
                      (:predicate bar-group-p))
  "A group of bars with an optional label (a line). Ratatui's BarGroup."
  (label nil :type (or null line) :read-only t)
  (bars #() :type simple-vector :read-only t))

(defun make-bar-group (bars &key label)
  "A group of BARS, a list or vector of bar designators (see ENSURE-BAR), with LABEL, a line
designator or NIL. Ratatui's BarGroup::new and BarGroup::with_label."
  (%make-bar-group (and label (ensure-line label))
                   (map 'simple-vector #'ensure-bar bars)))

(defun bar-group-with (group &key (bars (bar-group-bars group)) (label (bar-group-label group)))
  "GROUP with its bars or its label replaced."
  (make-bar-group bars :label label))

(defun ensure-bar-group (designator)
  "A group from a designator: a group, or a list or vector of bar designators."
  (if (bar-group-p designator) designator (make-bar-group designator)))

(defmethod print-object ((group bar-group) stream)
  (with-debug-output (group stream)
    (format stream "~D bars" (length (bar-group-bars group)))))

(defun bar-group-max (group)
  "The largest value of the bars of GROUP, or NIL if it has none."
  (let ((largest nil))
    (loop for bar across (bar-group-bars group)
          do (when (or (null largest) (> (bar-value bar) largest))
               (setf largest (bar-value bar))))
    largest))

(defun bar-group-render-label (group buffer area default-label-style)
  "Draw the label of GROUP in AREA, aligned as the label says."
  (let ((label (bar-group-label group)))
    (when label
      (let* ((width (line-width label))
             (area (case (line-alignment label)
                     (:center (rect (+ (rect-x area) (floor (sat- (rect-width area) width) 2))
                                    (rect-y area) width (rect-height area)))
                     (:right (rect (+ (rect-x area) (sat- (rect-width area) width))
                                   (rect-y area) width (rect-height area)))
                     (t (rect (rect-x area) (rect-y area) width (rect-height area))))))
        (buffer-set-style buffer area default-label-style)
        (render label area buffer)))))
