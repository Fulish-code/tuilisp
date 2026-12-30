;;;; apps/sqlite-explorer/src/export.lisp
;;;;
;;;; Writing the result on the screen as CSV (RFC 4180) or as JSON, an array of objects. In CSV,
;;;; NULL is an empty field and the empty string is "", so that they can be told apart.

(in-package #:tuilisp-sqlite)

(defun csv-field (value)
  (if (eq value :null)
      ""
      (let ((text (value-text value)))
        (if (or (zerop (length text))
                (find-if (lambda (char) (or (find char ",\"") (member (char-code char) '(10 13))))
                         text))
            (with-output-to-string (out)
              (write-char #\" out)
              (loop for char across text
                    do (when (char= char #\") (write-char char out))
                       (write-char char out))
              (write-char #\" out))
            text))))

(defun write-csv (result stream)
  (flet ((row (values)
           (format stream "~{~A~^,~}~C~C" (mapcar #'csv-field values)
                   (code-char 13) (code-char 10))))
    (row (result-columns result))
    (mapc #'row (result-rows result))))

(defun write-json-string (string stream)
  (write-char #\" stream)
  (loop for char across string
        for code = (char-code char)
        do (cond ((or (char= char #\") (char= char #\\))
                  (write-char #\\ stream)
                  (write-char char stream))
                 ((< code 32) (format stream "\\u~4,'0X" code))
                 (t (write-char char stream))))
  (write-char #\" stream))

(defun write-json (result stream)
  "Write RESULT to STREAM as an array with one object for each row. Numbers stay as sqlite3 wrote
them. Columns that have the same name give the same key twice."
  (flet ((value (value)
           (cond ((eq value :null) (write-string "null" stream))
                 ((and (consp value) (eq (first value) :number))
                  (write-string (second value) stream))
                 (t (write-json-string (value-text value) stream)))))
    (write-char #\[ stream)
    (loop for row in (result-rows result)
          for first = t then nil
          do (unless first (write-char #\, stream))
             (terpri stream)
             (write-char #\{ stream)
             (loop for column in (result-columns result)
                   for cell in row
                   for start = t then nil
                   do (unless start (write-char #\, stream))
                      (write-json-string column stream)
                      (write-char #\: stream)
                      (value cell))
             (write-char #\} stream))
    (format stream "~%]~%")))

(defun file-name-part (string)
  "STRING with what could be a problem in a file name made into hyphens."
  (string-downcase (map 'string (lambda (char) (if (or (alphanumericp char) (find char "_-"))
                                                   char
                                                   #\-))
                        (subseq string 0 (min 60 (length string))))))

(defun open-new-file (directory base type)
  "A stream to a new file BASE.TYPE in DIRECTORY, or BASE-2.TYPE and so on if there is one."
  (loop for number from 1 to 1000
        for name = (format nil "~A~@[-~D~].~A" base (and (> number 1) number) type)
        for stream = (open (merge-pathnames (uiop:parse-native-namestring name) directory)
                           :direction :output :if-exists nil :if-does-not-exist :create
                           :external-format :utf-8)
        when stream return stream
        finally (error 'database-error :message "Too many exported files with that name.")))

(defun export-result (explorer &optional (type "csv"))
  "Write the result on the screen to a new file of TYPE, \"csv\" or \"json\", and say where."
  (let ((result (explorer-result explorer)))
    (when (result-columns result)
      (let ((directory (or (explorer-export-directory explorer) (uiop:getcwd)))
            (base (format nil "~A-~A"
                          (file-name-part
                           (or (pathname-name (uiop:parse-native-namestring
                                               (database-name (explorer-database explorer))))
                               "database"))
                          (file-name-part (explorer-title explorer)))))
        (reporting-errors (explorer)
          (handler-case
              (with-open-stream (stream (open-new-file directory base type))
                (if (equal type "json")
                    (write-json result stream)
                    (write-csv result stream))
                (setf (explorer-status explorer)
                      (format nil "Exported ~D row~:P to ~A" (length (result-rows result))
                              (uiop:native-namestring (truename stream)))))
            ((or file-error stream-error) (condition)
              (error 'database-error
                     :message (format nil "Could not export: ~A" condition)))))))))
