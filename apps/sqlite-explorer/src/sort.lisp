;;;; apps/sqlite-explorer/src/sort.lisp
;;;;
;;;; Filtering and ordering the rows that were read, without asking the database again.

(in-package #:tuilisp-sqlite)

(defun number-value (text)
  "The number that TEXT, a number as sqlite3 writes it in JSON, stands for."
  (or (ignore-errors
       (with-standard-io-syntax
         (let ((*read-eval* nil)
               (*read-default-float-format* 'double-float))
           (let ((value (read-from-string text)))
             (and (realp value) value)))))
      ;; infinity is written as a number too large to be read
      (if (char= (char text 0) #\-) most-negative-double-float most-positive-double-float)))

(defun value< (a b)
  "The order of SQLite: NULL first, then numbers, then text."
  (cond ((eq b :null) nil)
        ((eq a :null) t)
        ((consp a) (or (stringp b) (< (number-value (second a)) (number-value (second b)))))
        ((consp b) nil)
        (t (and (string< a b) t))))

(defun row-matches-p (row text)
  "True if TEXT, in any case, is part of a value of ROW."
  (some (lambda (value)
          (search text (if (eq value :null) "NULL" (value-text value)) :test #'char-equal))
        row))

(defun arrange-rows (explorer)
  "Show the rows that were read as the filter and the order say."
  (let* ((result (explorer-result explorer))
         (text (input-state-text (explorer-filter explorer)))
         (sort (explorer-sort explorer))
         (rows (if (string= text "")
                   (explorer-unsorted explorer)
                   (remove-if-not (lambda (row) (row-matches-p row text))
                                  (explorer-unsorted explorer)))))
    (setf (result-rows result)
          (if sort
              (stable-sort (copy-list rows)
                           (if (eq (cdr sort) :descending)
                               (lambda (a b) (value< b a))
                               #'value<)
                           :key (lambda (row) (nth (car sort) row)))
              rows))
    (table-state-select (explorer-table-state explorer) (and (result-rows result) 0))))

(defun filter-rows (explorer)
  "Arrange the rows again after the filter changed, and say how many are left."
  (arrange-rows explorer)
  (setf (explorer-status explorer)
        (format nil "~D of ~D rows match" (length (result-rows (explorer-result explorer)))
                (length (explorer-unsorted explorer)))))

(defun sort-by-column (explorer)
  "Order the rows by the selected column: ascending, then descending, then as they were read."
  (let ((column (explorer-column explorer))
        (result (explorer-result explorer)))
    (when (result-rows result)
      (let* ((old (explorer-sort explorer))
             (new (cond ((not (eql (car old) column)) (cons column :ascending))
                        ((eq (cdr old) :ascending) (cons column :descending)))))
        (setf (explorer-sort explorer) new)
        (arrange-rows explorer)
        ;; room for the arrow next to the name
        (when new
          (let ((name (nth column (result-columns result))))
            (setf (nth column (explorer-widths explorer))
                  (max (nth column (explorer-widths explorer))
                       (min (+ 2 (string-width (printable name))) +max-column-width+)))))
        (setf (explorer-status explorer)
              (format nil "~:[Rows as read~;Ordered by ~:*~A~]~:[~; (only the rows read)~]"
                      (and new (printable (nth column (result-columns result))))
                      (result-truncated-p result)))))))

(defun header-names (explorer)
  "The names of the columns, the one that orders the rows with an arrow."
  (let ((sort (explorer-sort explorer)))
    (loop for name in (result-columns (explorer-result explorer))
          for index from 0
          collect (if (eql (car sort) index)
                      (format nil "~A ~C" (printable name)
                              (code-char (if (eq (cdr sort) :ascending) #x25B2 #x25BC)))
                      (printable name)))))
