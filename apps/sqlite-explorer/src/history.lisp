;;;; apps/sqlite-explorer/src/history.lisp
;;;;
;;;; The SQL that was run, kept in a file between runs.

(in-package #:tuilisp-sqlite)

;;; Keeping the history between runs

(defun one-line (text)
  "TEXT as a text input would hold it."
  (input-state-text (make-input-state :text text)))

(defun read-history (file)
  "The history kept in FILE, newest first; empty if it cannot be read."
  (or (ignore-errors
       (with-open-file (in file :external-format :utf-8 :if-does-not-exist nil)
         (when in
           (let ((lines '()))
             (loop for line = (read-line in nil)
                   while line
                   do (let ((text (one-line (string-right-trim '(#\Return) line))))
                        (when (plusp (length text))
                          (push text lines))))
             lines))))
      '()))

(defun write-history (file history &optional (limit 500))
  "Keep the newest LIMIT entries of HISTORY, newest first, in FILE. A file that cannot be written
is not an error: the history is only a convenience."
  (ignore-errors
   (ensure-directories-exist file)
   (with-open-file (out file :direction :output :external-format :utf-8
                             :if-exists :supersede :if-does-not-exist :create)
     (dolist (line (reverse (subseq history 0 (min limit (length history)))))
       (write-line line out)))
   t))

