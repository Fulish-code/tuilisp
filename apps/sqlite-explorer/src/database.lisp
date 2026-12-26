;;;; apps/sqlite-explorer/src/database.lisp
;;;;
;;;; The interface between the application and a database. The application only uses what is
;;;; here; sqlite3.lisp implements it with the sqlite3 program and another driver could replace it.

(in-package #:tuilisp-sqlite)

(define-condition database-error (error)
  ((message :initarg :message :reader database-error-message))
  (:report (lambda (condition stream)
             (write-string (database-error-message condition) stream))))

(define-condition read-only-violation (database-error) ())

(defstruct result
  "The answer to a query: column names, rows (lists of values: a string, :NULL or
(:NUMBER \"text\")) and whether there were more rows than were read."
  (columns '())
  (rows '())
  (truncated-p nil))

(defun value-text (value)
  "The text of a value of a RESULT; empty for :NULL."
  (cond ((stringp value) value)
        ((eq value :null) "")
        (t (second value))))

(defstruct column-info
  name (type "") (not-null-p nil) (default :null) (primary-key 0))

(defclass database ()
  ((name :initarg :name :reader database-name)
   (read-only :initarg :read-only :initform t :reader database-read-only-p)))

(defgeneric db-objects (database)
  (:documentation "The tables and views, as a list of (NAME . KIND), KIND being :TABLE or :VIEW."))

(defgeneric db-schema (database name)
  (:documentation "Two values for the table or view NAME: a list of COLUMN-INFO and the SQL text
that created it."))

(defgeneric db-row-count (database name)
  (:documentation "The number of rows of NAME, or NIL if it cannot be told."))

(defgeneric db-rows (database name limit)
  (:documentation "A RESULT with at most LIMIT rows of the table or view NAME."))

(defgeneric db-query (database sql limit)
  (:documentation "Run the SQL statement the user typed. Returns a RESULT of at most LIMIT rows.
Signals DATABASE-ERROR, and READ-ONLY-VIOLATION for a statement that a read-only database
does not accept."))
