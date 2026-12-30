;;;; apps/sqlite-explorer/src/ask.lisp
;;;;
;;;; Asking before a statement that changes or drops what is there, in a database open for writing.

(in-package #:tuilisp-sqlite)

(defun destructive-p (sql)
  "True if SQL may lose data: it deletes, updates, replaces, drops or alters, or it is more than
one statement."
  (multiple-value-bind (word more) (sql-scan sql)
    (or more
        (and (member word '("DELETE" "UPDATE" "REPLACE" "DROP" "ALTER") :test #'equal) t)
        (and (equal word "WITH")
             (or (search "delete" sql :test #'char-equal)
                 (search "update" sql :test #'char-equal))
             t))))

(defun submit-query (explorer sql)
  "Run the statement the user entered, after a yes if it may lose data."
  (if (and (not (database-read-only-p (explorer-database explorer)))
           (destructive-p sql))
      (setf (explorer-pending explorer) (cons sql (make-confirm-state)))
      (run-query explorer sql)))

(defun confirm-key (explorer message)
  (destructuring-bind (sql . state) (explorer-pending explorer)
    (case (confirm-handle-event state message)
      (:yes (setf (explorer-pending explorer) nil)
            (run-query explorer sql))
      (:no (setf (explorer-pending explorer) nil
                 (explorer-status explorer) "Not run")))))

(defun draw-confirm (explorer frame)
  (destructuring-bind (sql . state) (explorer-pending explorer)
    (render-stateful-widget frame
                            (make-confirm :title "This changes the database"
                                          :question (format nil "Run ~A?" (printable sql 200))
                                          :yes "Run it" :no "Cancel")
                            (frame-area frame)
                            state)))
