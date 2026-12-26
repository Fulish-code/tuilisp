;;;; apps/sqlite-explorer/src/sort.lisp
;;;;
;;;; Ordering the rows that were read, without asking the database again.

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

(defun sort-by-column (explorer)
  "Order the rows by the selected column: ascending, then descending, then as they were read."
  (let ((column (explorer-column explorer))
        (result (explorer-result explorer)))
    (when (result-rows result)
      (let* ((old (explorer-sort explorer))
             (new (cond ((not (eql (car old) column)) (cons column :ascending))
                        ((eq (cdr old) :ascending) (cons column :descending))))
             (order (if (eq (cdr new) :descending)
                        (lambda (a b) (value< b a))
                        #'value<)))
        (setf (explorer-sort explorer) new
              (result-rows result)
              (if new
                  (stable-sort (copy-list (explorer-unsorted explorer)) order
                               :key (lambda (row) (nth column row)))
                  (explorer-unsorted explorer)))
        ;; room for the arrow next to the name
        (when new
          (let ((name (nth column (result-columns result))))
            (setf (nth column (explorer-widths explorer))
                  (max (nth column (explorer-widths explorer))
                       (min (+ 2 (string-width (printable name))) +max-column-width+)))))
        (table-state-select (explorer-table-state explorer) 0)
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
