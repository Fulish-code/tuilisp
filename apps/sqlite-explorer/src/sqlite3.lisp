;;;; apps/sqlite-explorer/src/sqlite3.lisp
;;;;
;;;; The driver that runs the sqlite3 command-line program, one process for each statement.
;;;;
;;;; How user text is kept away from the shell features of sqlite3:
;;;;  - the program is started with a list of arguments, never a command line for a shell;
;;;;  - the file name is absolute and comes after "--", so it is neither an option nor a "file:" URI;
;;;;  - SQL is written to standard input as one line that starts with ";", so it can never be a
;;;;    dot-command (those start a line), and it may not contain a line break;
;;;;  - the file must begin as a database does, because sqlite3 may run a text file as a script;
;;;;  - "-safe" disables ATTACH, VACUUM INTO, extensions and the functions and commands that
;;;;    reach files or programs;
;;;;  - a read-only database is opened with "-readonly" and, on top of that, only accepts a single
;;;;    SELECT, VALUES, WITH, EXPLAIN or PRAGMA statement.

(in-package #:tuilisp-sqlite)

(defparameter *timeout* 10
  "Seconds a statement may run before sqlite3 is stopped.")

(defparameter *max-characters* (* 8 1024 1024)
  "Stop reading a result after this much text, however many rows that is.")

(defparameter +minimum-version+ '(3 37)
  "The first version with -safe.")

(defclass sqlite3-database (database)
  ((program :initarg :program :reader sqlite3-program)))

;;; Finding the program

(defun sqlite3-version (program)
  "The version of PROGRAM as a list of numbers, or NIL if it cannot be run."
  (ignore-errors
   (let* ((output (uiop:run-program (list program "-version") :output :string))
          (word (subseq output 0 (position #\Space output))))
     (mapcar #'parse-integer (uiop:split-string word :separator ".")))))

(defun find-sqlite3 (&optional program)
  "The sqlite3 to run: PROGRAM if it is given, else the TUILISP_SQLITE3 environment variable,
else sqlite3 on the PATH. Signals DATABASE-ERROR with a message that says what to do."
  (let* ((chosen (or program (uiop:getenvp "TUILISP_SQLITE3") "sqlite3"))
         (version (sqlite3-version chosen)))
    (unless version
      (error 'database-error
             :message (format nil "Cannot run sqlite3 (tried ~S). Install the SQLite command-line ~
                                   tools, or give the program with --sqlite3 PATH or the ~
                                   TUILISP_SQLITE3 environment variable." chosen)))
    (when (or (< (first version) (first +minimum-version+))
              (and (= (first version) (first +minimum-version+))
                   (< (second version) (second +minimum-version+))))
      (error 'database-error
             :message (format nil "sqlite3 ~{~D~^.~} is too old: ~{~D~^.~} or newer is needed."
                              version +minimum-version+)))
    chosen))

(defun open-sqlite3 (file &key program (read-only t))
  "A database for the SQLite FILE, which must exist. Signals DATABASE-ERROR if it does not, is
not a database or sqlite3 cannot be run."
  (let ((path (ignore-errors (probe-file (uiop:parse-native-namestring file)))))
    (unless (and path (pathname-name path))
      (error 'database-error :message (format nil "No such database file: ~A" file)))
    (unless (ignore-errors (database-file-p path))
      (error 'database-error :message (format nil "Not a SQLite database: ~A" file)))
    (let ((database (make-instance 'sqlite3-database
                                   :name (uiop:native-namestring path)
                                   :read-only read-only
                                   :program (find-sqlite3 program))))
      (db-objects database)             ; fails here if the file is damaged
      database)))

;;; Looking at the file

(defun database-file-p (path)
  "True if PATH starts as a SQLite database does, or is empty. This matters: given a text file,
newer versions of sqlite3 run it as a script instead of refusing it."
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let* ((magic (map 'vector #'char-code "SQLite format 3"))
           (header (make-array 16 :element-type '(unsigned-byte 8) :initial-element 1))
           (count (read-sequence header stream)))
      (or (zerop count)
          (and (= count 16)
               (zerop (aref header 15))
               (not (mismatch magic header :end2 15)))))))

;;; Looking at SQL

(defun sql-scan (sql)
  "Two values: the first word of SQL in upper case (or NIL) and whether anything other than
comments, spaces and semicolons follows a top-level semicolon."
  (let ((i 0)
        (length (length sql))
        (word nil)
        (semicolon nil)
        (more nil))
    (flet ((skip-to (end from)
             (let ((found (search end sql :start2 from)))
               (setf i (if found (+ found (length end)) length))))
           (token ()
             (when semicolon (setf more t))))
      (loop while (< i length)
            for char = (char sql i)
            do (cond ((and (char= char #\-) (< (1+ i) length) (char= (char sql (1+ i)) #\-))
                      (skip-to (string (code-char 10)) i))
                     ((and (char= char #\/) (< (1+ i) length) (char= (char sql (1+ i)) #\*))
                      (skip-to "*/" (+ i 2)))
                     ((member char '(#\' #\" #\`))
                      (token)
                      (skip-to (string char) (1+ i)))
                     ((char= char #\[)
                      (token)
                      (skip-to "]" (1+ i)))
                     ((char= char #\;)
                      (setf semicolon t)
                      (incf i))
                     ((alpha-char-p char)
                      (token)
                      (let ((end (or (position-if-not #'alpha-char-p sql :start i) length)))
                        (unless word (setf word (string-upcase (subseq sql i end))))
                        (setf i end)))
                     (t (unless (member (char-code char) '(32 9 10 13))
                          (token))
                        (incf i)))))
    (values word more)))

(defun check-statement (sql read-only)
  "Signal an error if SQL may not be sent to sqlite3."
  (when (find-if (lambda (char) (member (char-code char) '(0 10 13))) sql)
    (error 'database-error :message "SQL may not contain line breaks or NUL characters."))
  (multiple-value-bind (word more) (sql-scan sql)
    (when read-only
      (unless (member word '("SELECT" "VALUES" "WITH" "EXPLAIN" "PRAGMA") :test #'equal)
        (error 'read-only-violation
               :message "Read-only: only SELECT, VALUES, WITH, EXPLAIN and PRAGMA (--write allows the rest)."))
      (when more
        (error 'read-only-violation :message "Read-only: one statement at a time.")))))

;;; Running

(defun error-message-from (text)
  "The first line of what sqlite3 wrote on standard error, without the noise."
  (let* ((line (string-trim '(#\Space #\Return #\Newline)
                            (subseq text 0 (position (code-char 10) text))))
         (marker (search "near line 1: " line)))
    (if marker
        (subseq line (+ marker (length "near line 1: ")))
        (if (string= line "") "sqlite3 failed." line))))

(defun read-output (stream limit)
  "The last table that STREAM holds, as a RESULT. Output that is not JSON (EXPLAIN formats its
own) is returned as lines of one column."
  (let ((result (make-result)))
    (loop
      (let ((char (peek-char t stream nil)))
        (cond ((null char) (return result))
              ((char= char #\[)
               (read-char stream)
               (multiple-value-bind (columns rows truncated)
                   (json-read-table stream limit *max-characters*)
                 (setf result (make-result :columns columns :rows rows :truncated-p truncated))
                 (when truncated (return result))))
              (t (let ((lines (loop for line = (read-line stream nil)
                                    for count from 0
                                    while (and line (< count limit))
                                    collect (list (string-right-trim '(#\Return) line)))))
                   (return (make-result :columns '("output") :rows lines)))))))))

(defun run-sql (database sql limit)
  "Send the one-line SQL to a new sqlite3 and read at most LIMIT rows."
  (uiop:with-temporary-file (:pathname errors)
    (let ((process (uiop:launch-program
                    (append (list (sqlite3-program database) "-batch" "-safe" "-json"
                                  "-init" (if (uiop:os-windows-p) "NUL" "/dev/null"))
                            (and (database-read-only-p database) '("-readonly"))
                            (list "--" (database-name database)))
                    :input :stream :output :stream :error-output errors
                    :external-format :utf-8))
          (done nil)
          (timed-out nil)
          (result nil)
          (failure nil))
      (let ((watchdog (bt:make-thread
                       (let ((ticks (ceiling *timeout* 0.05)))
                         (lambda ()
                           (loop repeat ticks
                                 until done
                                 do (sleep 0.05))
                           (unless done
                             (setf timed-out t)
                             (uiop:terminate-process process :urgent t))))
                       :name "sqlite3 watchdog")))
        (unwind-protect
             (progn
               ;; The process may be gone already (a bad file); its message is what matters.
               (ignore-errors
                (let ((input (uiop:process-info-input process)))
                  (format input ";~A~%" sql)
                  (close input)))
               (handler-case
                   (setf result (read-output (uiop:process-info-output process) limit))
                 (error (condition) (setf failure condition))))
          (setf done t)
          (bt:join-thread watchdog)
          (when (and result (result-truncated-p result) (uiop:process-alive-p process))
            (uiop:terminate-process process :urgent t))))
      (let ((code (uiop:wait-process process)))
        (ignore-errors (close (uiop:process-info-output process)))
        (cond (timed-out
               (error 'database-error
                      :message (format nil "Stopped after ~D seconds." *timeout*)))
              ((and result (result-truncated-p result)) result)
              ((not (eql code 0))
               (error 'database-error
                      :message (error-message-from
                                (or (ignore-errors
                                     (uiop:read-file-string errors :external-format :utf-8))
                                    ""))))
              (failure (error 'database-error :message (princ-to-string failure)))
              (t result))))))

;;; The interface

(defun quote-identifier (name)
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for char across name
          do (when (char= char #\") (write-char char out))
             (write-char char out))
    (write-char #\" out)))

(defun internal-query (database sql &optional (limit 100000))
  (check-statement sql (database-read-only-p database))
  (run-sql database sql limit))

(defmethod db-objects ((database sqlite3-database))
  (loop for (name type) in (result-rows
                            (internal-query
                             database
                             "SELECT name, type FROM sqlite_schema WHERE type IN ('table','view') AND name NOT LIKE 'sqlite\\_%' ESCAPE '\\' ORDER BY type, name"))
        collect (cons name (if (equal type "view") :view :table))))

(defun sql-string (string)
  (with-output-to-string (out)
    (write-char #\' out)
    (loop for char across string
          do (when (char= char #\') (write-char char out))
             (write-char char out))
    (write-char #\' out)))

(defmethod db-schema ((database sqlite3-database) name)
  (values
   (loop for (column type not-null default primary-key)
           in (result-rows (internal-query database
                                           (format nil "SELECT name, type, \"notnull\", dflt_value, pk FROM pragma_table_xinfo(~A)"
                                                   (sql-string name))))
         collect (make-column-info :name column :type (value-text type)
                                   :not-null-p (equal (value-text not-null) "1")
                                   :default default
                                   :primary-key (parse-integer (value-text primary-key))))
   ;; the statement that made it first, then those of its indexes and triggers
   (let ((rows (result-rows
                (internal-query
                 database
                 (format nil "SELECT sql FROM sqlite_schema WHERE sql IS NOT NULL AND (name = ~A OR (tbl_name = ~:*~A AND type IN ('index', 'trigger'))) ORDER BY type NOT IN ('table', 'view'), type, name"
                         (sql-string name))))))
     (format nil "~{~A~^;~%~%~}" (mapcar (lambda (row) (value-text (first row))) rows)))))

(defmethod db-row-count ((database sqlite3-database) name)
  (handler-case
      (let ((row (first (result-rows
                         (internal-query database (format nil "SELECT count(*) FROM ~A"
                                                          (quote-identifier name)))))))
        (parse-integer (value-text (first row))))
    (database-error () nil)))

(defmethod db-rows ((database sqlite3-database) name limit)
  (let ((result (internal-query database
                                (format nil "SELECT * FROM ~A" (quote-identifier name))
                                limit)))
    ;; An empty table has no JSON output, so take the column names from the schema.
    (unless (result-columns result)
      (setf (result-columns result)
            (mapcar #'column-info-name (db-schema database name))))
    result))

(defmethod db-query ((database sqlite3-database) sql limit)
  (check-statement sql (database-read-only-p database))
  (run-sql database sql limit))
