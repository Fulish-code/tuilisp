;;;; apps/sqlite-explorer/src/main.lisp

(in-package #:tuilisp-sqlite)

(defparameter +usage+
  "Usage: sqlite-explorer [--write] [--no-mouse] [--sqlite3 PROGRAM] [--limit ROWS] [--query SQL]
                       [--history FILE | --no-history] DATABASE")

(defparameter +help+
  "Explore a SQLite database on the terminal.

  --write            open it for writing (read-only by default)
  --no-mouse         leave the mouse to the terminal
  --sqlite3 PROGRAM  the sqlite3 to run
  --limit ROWS       the most rows of a result that are shown (500)
  --query SQL        run a statement as soon as it opens
  --history FILE     where the SQL you run is remembered
  --no-history       do not remember it
  --help             say this and leave

Press ? inside the explorer for the keys.")

(defun parse-arguments (arguments)
  "The keyword arguments of RUN for the command line ARGUMENTS, or a string that says what is wrong."
  (let ((file nil)
        (options '()))
    (loop while arguments
          for argument = (pop arguments)
          do (cond ((string= argument "--write") (setf options (list* :read-only nil options)))
                   ((string= argument "--no-mouse") (setf options (list* :mouse nil options)))
                   ((string= argument "--sqlite3")
                    (unless arguments (return-from parse-arguments +usage+))
                    (setf options (list* :sqlite3 (pop arguments) options)))
                   ((string= argument "--limit")
                    (let ((limit (and arguments (ignore-errors (parse-integer (pop arguments))))))
                      (unless (and limit (plusp limit)) (return-from parse-arguments +usage+))
                      (setf options (list* :limit limit options))))
                   ((string= argument "--query")
                    (unless arguments (return-from parse-arguments +usage+))
                    (setf options (list* :query (pop arguments) options)))
                   ((string= argument "--history")
                    (unless arguments (return-from parse-arguments +usage+))
                    (setf options (list* :history (pop arguments) options)))
                   ((string= argument "--no-history") (setf options (list* :history nil options)))
                   ((or file (uiop:string-prefix-p "--" argument))
                    (return-from parse-arguments +usage+))
                   (t (setf file argument))))
    (if file (cons file options) +usage+)))

(defun open-explorer (database &key (limit 500) query)
  "The explorer for DATABASE; with QUERY, its result is what is shown first."
  (let ((explorer (make-explorer database :limit limit)))
    (when query
      (setf (explorer-focus explorer) :results)
      (input-set-text (explorer-input explorer) query)
      (run-query explorer query))
    explorer))

(defun history-file (history)
  "The file for HISTORY: T for the usual place, NIL for none, or a file name."
  (cond ((eq history t) (uiop:xdg-data-home "tuilisp" "sqlite-history"))
        (history (uiop:parse-native-namestring history))))

(defun run (file &key sqlite3 (read-only t) (limit 500) query (history t) (mouse t))
  "Explore the SQLite database FILE on the terminal until q is pressed."
  (let* ((database (open-sqlite3 file :program sqlite3 :read-only read-only))
         (explorer (open-explorer database :limit limit :query query))
         (input (explorer-input explorer))
         (kept (history-file history)))
    (when kept
      (setf (input-state-history input) (read-history kept)))
    (unwind-protect
         (tuilisp-app:run-app explorer :name 'explorer :refresh nil :paste t :mouse mouse)
      (when kept
        (write-history kept (input-state-history input))))))

(defun main (&optional (arguments (uiop:command-line-arguments)))
  "The command line. Returns the exit status."
  (let ((parsed (parse-arguments arguments)))
    (handler-case
        (cond ((member "--help" arguments :test #'string=)
               (format t "~&~A~%~%~A~%" +usage+ +help+) 0)
              ((stringp parsed) (format *error-output* "~&~A~%" parsed) 2)
              (t (apply #'run parsed) 0))
      (database-error (condition)
        (format *error-output* "~&~A~%" condition)
        1))))
