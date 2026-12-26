;;;; apps/sqlite-explorer/src/export.lisp
;;;;
;;;; Writing the result on the screen as CSV (RFC 4180). NULL is an empty field and the empty
;;;; string is "", so that they can be told apart.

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

(defun file-name-part (string)
  "STRING with what could be a problem in a file name made into hyphens."
  (string-downcase (map 'string (lambda (char) (if (or (alphanumericp char) (find char "_-"))
                                                   char
                                                   #\-))
                        (subseq string 0 (min 60 (length string))))))

(defun open-new-file (directory base)
  "A stream to a new file BASE.csv in DIRECTORY, or BASE-2.csv and so on if there is one."
  (loop for number from 1 to 1000
        for name = (format nil "~A~@[-~D~].csv" base (and (> number 1) number))
        for stream = (open (merge-pathnames (uiop:parse-native-namestring name) directory)
                           :direction :output :if-exists nil :if-does-not-exist :create
                           :external-format :utf-8)
        when stream return stream
        finally (error 'database-error :message "Too many exported files with that name.")))

(defun export-result (explorer)
  "Write the result on the screen to a new CSV file and say where."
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
              (with-open-stream (stream (open-new-file directory base))
                (write-csv result stream)
                (setf (explorer-status explorer)
                      (format nil "Exported ~D row~:P to ~A" (length (result-rows result))
                              (uiop:native-namestring (truename stream)))))
            ((or file-error stream-error) (condition)
              (error 'database-error
                     :message (format nil "Could not export: ~A" condition)))))))))
