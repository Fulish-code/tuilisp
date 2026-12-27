;;;; apps/sqlite-explorer/src/detail.lisp
;;;;
;;;; A window over the screen for a text that does not fit its place: the whole value of a cell.
;;;; It scrolls, and takes every key until it is closed.

(in-package #:tuilisp-sqlite)

(defstruct (detail (:constructor make-detail (title text)))
  title
  text
  (scroll 0)                            ; lines above the view
  (page 1)                              ; lines of the last view
  (lines 1))                            ; lines of the text in the last view

(defun readable (string)
  "STRING with its line breaks kept, its tabs made into spaces and the other control characters
removed."
  (with-output-to-string (out)
    (loop for char across string
          for code = (char-code char)
          do (cond ((= code 10) (write-char char out))
                   ((= code 9) (write-string "    " out))
                   ((or (< code 32) (<= 127 code 159)))
                   (t (write-char char out))))))

(defun show-detail (explorer title text)
  (setf (explorer-detail explorer) (make-detail (printable title) (readable text))))

(defun open-cell (explorer)
  "Show the whole value of the selected cell."
  (let* ((result (explorer-result explorer))
         (row (table-state-selected (explorer-table-state explorer)))
         (name (nth (explorer-column explorer) (result-columns result))))
    (when (and row name (result-rows result))
      (let ((value (nth (explorer-column explorer) (nth row (result-rows result)))))
        (show-detail explorer
                     (format nil "~A, row ~D" name (1+ row))
                     (if (eq value :null) "NULL" (value-text value)))))))

(defun open-row (explorer)
  "Show every column of the selected row, one under the other."
  (let* ((result (explorer-result explorer))
         (row (table-state-selected (explorer-table-state explorer))))
    (when (and row (result-rows result))
      (show-detail
       explorer
       (format nil "Row ~D" (1+ row))
       (format nil "~{~A~^~%~}"
               (loop for name in (result-columns result)
                     for value in (nth row (result-rows result))
                     collect (format nil "~A: ~A" (printable name)
                                     (if (eq value :null) "NULL" (value-text value)))))))))

(defparameter +keys+
  "Tab, Shift+Tab   move the focus
1 or d           the data of the table
2 or s           its schema
r                read the database again
:                go to the SQL line
?                these keys
q                quit (Ctrl+C from anywhere)

In the tables
Up, Down         choose a table
Enter            go to its rows

In the results
arrows or hjkl   move
PageUp/PageDown  a page
Home, End        first and last row
0, $             first and last column
Enter            the whole value of the cell
v                the whole row
/                filter the rows
o                order by the column: up, down, as read
e                export to a CSV file
Esc              back to the tables

In the SQL line
Enter            run
Up, Down         history
Ctrl+A, Ctrl+E   start and end
Ctrl+U, K, W     erase
Esc              leave")

(defun open-help (explorer)
  (show-detail explorer "Keys" +keys+))

(defun detail-key (explorer message)
  (let* ((detail (explorer-detail explorer))
         (last (max 0 (- (detail-lines detail) (detail-page detail)))))
    (flet ((scroll (step)
             (setf (detail-scroll detail) (max 0 (min last (+ (detail-scroll detail) step))))))
      (key-case message
        ((:escape :enter #\q) (setf (explorer-detail explorer) nil))
        ((:up #\k) (scroll -1))
        ((:down #\j) (scroll 1))
        (:page-up (scroll (- (detail-page detail))))
        (:page-down (scroll (detail-page detail)))
        (:home (scroll (- (detail-lines detail))))
        (:end (scroll (detail-lines detail)))))))

(defun draw-detail (explorer frame area)
  (let* ((detail (explorer-detail explorer))
         (popup (rect-centered area '(:percentage 80) '(:percentage 70)))
         (width (max 0 (- (rect-width popup) 2)))
         (body (paragraph (detail-text detail) :wrap :no-trim)))
    (setf (detail-page detail) (max 1 (- (rect-height popup) 2))
          (detail-lines detail) (if (plusp width) (paragraph-line-count body width) 1))
    ;; a smaller window has fewer lines to scroll through
    (setf (detail-scroll detail)
          (min (detail-scroll detail) (max 0 (- (detail-lines detail) (detail-page detail)))))
    (render-widget frame (make-clear) popup)
    (render-widget frame
                   (paragraph (detail-text detail)
                              :wrap :no-trim
                              :scroll (list (detail-scroll detail) 0)
                              :block (bordered-block
                                      :titles (list (format nil "~A  (Esc closes)"
                                                            (detail-title detail)))
                                      :border-type :double
                                      :border-style (style :fg :cyan)))
                   popup)))
