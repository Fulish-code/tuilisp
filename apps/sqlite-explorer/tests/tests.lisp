;;;; apps/sqlite-explorer/tests/tests.lisp

(defpackage #:tuilisp-sqlite/tests
  (:use #:cl #:fiveam #:tuilisp #:tuilisp-sqlite)
  (:shadowing-import-from #:fiveam #:run)
  (:export #:run-tests))

(in-package #:tuilisp-sqlite/tests)

(def-suite explorer-suite)
(in-suite explorer-suite)

(defun run-tests ()
  (run! 'explorer-suite))

(defun key (code &rest modifiers)
  (key-event code :modifiers modifiers))

(test json-output
  (let ((result (tuilisp-sqlite::read-output
                 (make-string-input-stream
                  "[{\"a\":null,\"a\":\"\"},
{\"a\":1.5e+10,\"a\":\"x\\n\\t\\\"\\u00e9\\ud83d\\ude00\"}]")
                 10)))
    (is (equal '("a" "a") (result-columns result)))
    (is (equal '(:null "") (first (result-rows result))))
    (is (equal '(:number "1.5e+10") (first (second (result-rows result)))))
    (is (= 6 (length (second (second (result-rows result))))))
    (is (not (result-truncated-p result)))))

(test json-limit
  (let ((result (tuilisp-sqlite::read-output
                 (make-string-input-stream "[{\"n\":1},{\"n\":2},{\"n\":3}]") 2)))
    (is (= 2 (length (result-rows result))))
    (is (result-truncated-p result))))

(test read-only-statements
  (flet ((allowed (sql)
           (handler-case (progn (tuilisp-sqlite::check-statement sql t) t)
             (database-error () nil))))
    (is (allowed "select ';delete' from t; -- ; drop"))
    (is (allowed "/* x */ WITH a AS (SELECT 1) SELECT * FROM a;"))
    (is (not (allowed "delete from t")))
    (is (not (allowed "select 1; delete from t")))
    (is (not (allowed "attach 'x' as y")))
    (is (not (allowed "vacuum into 'x'")))
    (is (not (allowed ".shell dir")))
    (is (not (allowed (format nil "select 1~%.shell dir"))))))

;;; The application over a database that needs no program

(defclass memory-database (database) ())

(defmethod db-objects ((database memory-database))
  '(("books" . :table) ("cheap" . :view)))

(defmethod db-schema ((database memory-database) name)
  (values (list (make-column-info :name "id" :type "INTEGER" :primary-key 1))
          (format nil "CREATE TABLE ~A (id INTEGER PRIMARY KEY)" name)))

(defmethod db-rows ((database memory-database) name limit)
  (make-result :columns '("id" "title" "a long column name" "another long column")
               :rows (list (list '(:number "1") (format nil "~A one" name) :null "")
                           (list '(:number "2") "two" "中文" "last"))))

(defmethod db-row-count ((database memory-database) name) 2)

(defmethod db-query ((database memory-database) sql limit)
  (when (search "bad" sql)
    (error 'database-error :message "no such table: bad"))
  (make-result :columns '("answer") :rows '(((:number "42")))))

(defun screen (state width height)
  (let* ((backend (make-test-backend width height))
         (terminal (make-terminal backend)))
    (draw terminal (lambda (frame) (app-view state frame)))
    (format nil "~{~A~%~}" (test-backend-lines backend))))

(defun send (state &rest events)
  (dolist (event events)
    (app-update state (if (event-p event) event (key event)))))

(defun memory-explorer ()
  (make-explorer (make-instance 'memory-database :name "shop.db")))

(test browsing
  (let ((state (memory-explorer)))
    (flet ((shows (text &optional (width 62)) (search text (screen state width 16))))
      (is (shows "books one"))
      (is (shows "read-only"))
      (is (shows "2 rows"))
      (send state :down)
      (is (shows "cheap one"))
      (send state #\2)
      (is (shows "CREATE TABLE cheap"))
      (send state #\1 :tab :down :right)
      (is (shows "row 2, title = two"))
      (is (not (shows "another long column")))
      (send state :right :right)
      (is (shows "another long column"))
      (is (eq :quit (app-update state (key #\q)))))))

(test querying
  (let ((state (memory-explorer)))
    (send state :backtab)
    (loop for char across "select q" do (send state char))
    (is (search "select q" (screen state 70 16)))
    (send state :enter)
    (is (search "42" (screen state 70 16)))
    (is (search "1 row in" (screen state 70 16)))
    (send state (key #\u :control))
    (loop for char across "bad" do (send state char))
    (send state :enter)
    (is (search "Error: no such table: bad" (screen state 70 16)))
    (is (search "answer" (screen state 70 16)))))

(test enter-shows-the-whole-cell
  (let ((state (memory-explorer)))
    (send state :enter :right :enter)
    (is (search "title, row 1" (screen state 70 16)))
    (is (search "books one" (screen state 70 16)))
    ;; the window takes the keys until it is closed
    (send state #\q)
    (is (not (search "title, row 1" (screen state 70 16))))
    (send state :enter :escape)
    (is (not (search "title, row 1" (screen state 70 16))))))

(test v-shows-the-whole-row
  (let ((state (memory-explorer)))
    (send state :enter :down #\v)
    (let ((shown (screen state 70 16)))
      (is (search "Row 2" shown))
      (is (search "title: two" shown))
      (is (search "another long column: last" shown)))))

(test a-question-mark-shows-the-keys-and-they-scroll
  (let ((state (memory-explorer)))
    (send state #\?)
    (is (search "move the focus" (screen state 70 16)))
    (send state :end)
    (is (not (search "move the focus" (screen state 70 16))))
    (is (search "Ctrl+U, K, W" (screen state 70 16)))
    (send state :escape)
    (is (search "books one" (screen state 70 16)))))

(test values-are-ordered-as-sqlite-does
  (flet ((before (a b) (tuilisp-sqlite::value< a b)))
    (is (before :null '(:number "-5")))
    (is (before '(:number "9") '(:number "10")))
    (is (before '(:number "1.5e+10") '(:number "9e999")))
    (is (before '(:number "100") "0"))
    (is (before "a" "b"))
    (is (not (before :null :null)))))

(test o-orders-the-rows-by-the-column
  (let ((state (memory-explorer)))
    (flet ((first-id () (second (first (first (tuilisp-sqlite::result-rows
                                               (tuilisp-sqlite::explorer-result state)))))))
      (send state :enter #\o #\o)
      (is (string= "2" (first-id)))
      (is (search (string (code-char #x25BC)) (screen state 70 16)))
      (send state #\o)
      (is (string= "1" (first-id)))
      (is (not (search (string (code-char #x25BC)) (screen state 70 16)))))))

(test csv-fields-are-quoted-only-when-needed
  (flet ((field (value) (tuilisp-sqlite::csv-field value)))
    (is (string= "" (field :null)))
    (is (string= "\"\"" (field "")))
    (is (string= "1.50" (field '(:number "1.50"))))
    (is (string= "plain" (field "plain")))
    (is (string= "\"a,b\"" (field "a,b")))
    (is (string= "\"say \"\"hi\"\"\"" (field "say \"hi\"")))))

(test a-result-as-json
  (let* ((source "[{\"id\":1,\"note\":\"say \\\"hi\\\"\",\"x\":null}]")
         (result (tuilisp-sqlite::read-output (make-string-input-stream source) 10))
         (json (with-output-to-string (out) (tuilisp-sqlite::write-json result out))))
    (is (search "{\"id\":1,\"note\":\"say \\\"hi\\\"\",\"x\":null}" json))))

(test e-exports-the-result-without-replacing-a-file
  (let* ((directory (uiop:ensure-directory-pathname
                     (merge-pathnames (format nil "tuilisp-export-~D" (random 1000000000
                                                                              (make-random-state t)))
                                      (uiop:temporary-directory))))
         (state (make-explorer (make-instance 'memory-database :name "shop.db")
                               :export-directory directory)))
    (ensure-directories-exist directory)
    (unwind-protect
         (progn
           (send state :enter #\e #\e)
           (is (probe-file (merge-pathnames "shop-books.csv" directory)))
           (is (probe-file (merge-pathnames "shop-books-2.csv" directory)))
           (send state #\E)
           (is (probe-file (merge-pathnames "shop-books.json" directory)))
           (is (search "Exported 2 rows" (screen state 100 16)))
           (let ((lines (uiop:read-file-lines (merge-pathnames "shop-books.csv" directory)
                                              :external-format :utf-8)))
             (is (= 3 (length lines)))
             (is (search "id,title,a long column name" (first lines)))
             (is (search "1,books one,,\"\"" (second lines)))))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(test small-and-running
  (let* ((backend (make-test-backend 80 20))
         (app (tuilisp-app:start-app (memory-explorer) :backend backend :refresh nil)))
    (unwind-protect
         (progn
           (tuilisp-app:app-send app (key :down) :wait t)
           (is (search "cheap one" (tuilisp-app:app-screen-string app)))
           (test-backend-resize backend 30 8)
           (tuilisp-app:app-send app (resize-event 30 8) :wait t)
           (is (not (search "cheap one" (tuilisp-app:app-screen-string app))))
           (is (null (tuilisp-app:app-errors app))))
      (tuilisp-app:stop-app app :force t))))

;;; The sqlite3 driver

(defun sqlite3-available ()
  (handler-case (find-sqlite3)
    (database-error () nil)))

(defmacro with-sample ((file) &body body)
  "Run BODY with FILE bound to the name of a sample database, or skip if sqlite3 is missing."
  `(if (not (sqlite3-available))
       (skip "sqlite3 not found (set TUILISP_SQLITE3)")
       (call-with-sample (lambda (,file) ,@body))))

(defun call-with-sample (function)
  (let ((path (merge-pathnames (format nil "tuilisp-sqlite-~D-~D é.db" (get-universal-time)
                                       (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (uiop:run-program (list (find-sqlite3) "-batch" (uiop:native-namestring path))
                             :input (asdf:system-relative-pathname "tuilisp-sqlite"
                                                                   "sample/sample.sql")
                             :external-format :utf-8)
           (funcall function (uiop:native-namestring path)))
      (uiop:delete-file-if-exists path))))

(test sqlite-reading
  (with-sample (file)
    (let ((database (open-sqlite3 file)))
      (is (equal '(("authors" . :table) ("books" . :table) ("sales" . :table)
                   ("best_sellers" . :view))
                 (db-objects database)))
      (let ((result (db-rows database "books" 100)))
        (is (= 7 (length (result-rows result))))
        (is (eq :null (sixth (first (result-rows result)))))
        (is (equal "" (sixth (second (result-rows result)))))
        (is (find (code-char 10) (sixth (third (result-rows result)))))
        (is (equal "ノルウェイの森" (third (fourth (result-rows result))))))
      (is (= 1200 (db-row-count database "sales")))
      (is (result-truncated-p (db-rows database "sales" 50)))
      (is (= 6 (length (db-schema database "books"))))
      (is (equal '("中 'x'") (first (result-rows (db-query database "select '中 ''x'''" 5)))))
      (is (null (result-rows (db-query database "select 1 where 0" 5))))
      (is (result-rows (db-query database "explain query plan select * from books" 50)))
      (signals database-error (db-query database "select * from nowhere" 5)))))

(test sqlite-read-only-cannot-be-bypassed
  (with-sample (file)
    (let ((database (open-sqlite3 file))
          (other (concatenate 'string file ".copy")))
      (dolist (sql (list "delete from sales"
                         "with a as (select 1) delete from sales"
                         (format nil "attach '~A' as x" other)
                         (format nil "vacuum into '~A'" other)
                         "pragma journal_mode=wal"
                         (format nil ".output ~A" other)
                         "select writefile('x', 'y')"
                         "select load_extension('x')"))
        (signals database-error (db-query database sql 5)))
      (is (not (probe-file (uiop:parse-native-namestring other))))
      (is (= 1200 (db-row-count database "sales"))))))

(test sqlite-writing
  (with-sample (file)
    (let ((database (open-sqlite3 file :read-only nil))
          (other (concatenate 'string file ".copy")))
      (db-query database "delete from sales" 5)
      (is (= 0 (db-row-count database "sales")))
      (is (equal '("id" "book_id" "sold_on" "quantity")
                 (result-columns (db-rows database "sales" 5))))
      ;; even a writable database may not reach other files
      (signals database-error (db-query database (format nil "vacuum into '~A'" other) 5))
      (is (not (probe-file (uiop:parse-native-namestring other)))))))

(test sqlite-schema-shows-indexes-and-triggers
  (with-sample (file)
    (let ((database (open-sqlite3 file :read-only nil)))
      (db-query database "create index books_by_title on books(title)" 5)
      (db-query database "create trigger no_delete before delete on books begin select 1; end" 5)
      (let ((sql (nth-value 1 (db-schema database "books"))))
        (is (< (search "CREATE TABLE" sql)
               (search "CREATE INDEX books_by_title" sql)
               (search "CREATE TRIGGER no_delete" sql)))))))

(test sqlite-limits-and-failures
  (signals database-error (open-sqlite3 "no-such-file.db"))
  (with-sample (file)
    (signals database-error (open-sqlite3 file :program "no-such-sqlite3"))
    (signals database-error
      (open-sqlite3 (uiop:native-namestring
                     (asdf:system-relative-pathname "tuilisp-sqlite" "sample/sample.sql"))))
    (let ((database (open-sqlite3 file)))
      (is (= 10 (length (result-rows
                         (db-query database "with recursive c(n) as (select 1 union all select n+1 from c) select n from c" 10)))))
      (let ((tuilisp-sqlite::*timeout* 1))
        (signals database-error
          (db-query database "with recursive c(n) as (select 1 union all select n+1 from c) select count(*) from c" 10))))))

(test the-status-line-says-where-the-column-is
  (let ((state (memory-explorer)))
    (send state :enter :right)
    (is (search "col 2/4" (screen state 80 16)))))

(test zero-and-dollar-go-to-the-ends-of-a-row
  (let ((state (memory-explorer)))
    (send state :enter #\$)
    (is (search "col 4/4" (screen state 80 16)))
    (send state #\0)
    (is (search "col 1/4" (screen state 80 16)))))

(test help-explains-the-options
  (let* ((status nil)
         (text (with-output-to-string (*standard-output*)
                 (setf status (tuilisp-sqlite::main '("--help"))))))
    (is (eql 0 status))
    (is (search "--limit ROWS" text))))

(test a-query-can-be-given-on-the-command-line
  (is (equal '("a.db" :query "select 1")
             (tuilisp-sqlite::parse-arguments '("--query" "select 1" "a.db"))))
  (let ((state (tuilisp-sqlite::open-explorer (make-instance 'memory-database :name "shop.db")
                                              :query "select 42")))
    (is (search "Query result" (screen state 70 16)))
    (is (search "42" (screen state 70 16)))))

(test the-history-is-written-and-read-again
  (let ((file (merge-pathnames (format nil "tuilisp-history-~D" (random 1000000000
                                                                         (make-random-state t)))
                               (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (is (null (tuilisp-sqlite::read-history file)))
           (tuilisp-sqlite::write-history file '("three" "two" "one") 2)
           (is (equal '("three" "two") (tuilisp-sqlite::read-history file))))
      (uiop:delete-file-if-exists file))))

(test the-history-options-are-read
  (is (equal '("a.db" :history nil) (tuilisp-sqlite::parse-arguments '("--no-history" "a.db"))))
  (is (equal '("a.db" :history "h") (tuilisp-sqlite::parse-arguments '("--history" "h" "a.db"))))
  (is (null (tuilisp-sqlite::history-file nil))))

(test slash-filters-the-rows-that-were-read
  (let ((state (memory-explorer)))
    (send state :enter #\/ #\T #\W #\O)
    (is (search "1 of 2 rows match" (screen state 80 16)))
    (is (not (search "books one" (screen state 80 16))))
    (send state :enter #\o)
    (is (search "(filter: TWO)" (screen state 80 16)))
    (is (not (search "books one" (screen state 80 16))))
    (send state #\/ #\z)
    (is (search "0 of 2 rows match" (screen state 80 16)))
    (send state :escape)
    (is (search "books one" (screen state 80 16)))))

(test the-empty-sql-line-says-what-to-do
  (is (search "Enter runs it" (screen (memory-explorer) 70 16))))

(test the-help-line-follows-the-focus
  (let ((state (memory-explorer)))
    (is (search "Enter open" (screen state 90 16)))
    (send state :enter)
    (is (search "/ filter" (screen state 90 16)))))

(defun writable-explorer ()
  (make-explorer (make-instance 'memory-database :name "shop.db" :read-only nil)))

(defun type-sql (state sql)
  (send state #\:)
  (loop for char across sql do (send state char))
  (send state :enter))

(test a-statement-that-loses-data-waits-for-a-yes
  (let ((state (writable-explorer)))
    (type-sql state "delete from books")
    (is (search "Run delete from books?" (screen state 70 16)))
    (send state :enter)                 ; Cancel is chosen at first
    (is (search "Not run" (screen state 70 16)))
    (send state :enter #\y)
    (is (search "1 row in" (screen state 70 16)))))

(test reading-is-not-asked-about
  (let ((state (writable-explorer)))
    (type-sql state "select 1")
    (is (search "1 row in" (screen state 70 16))))
  (is (tuilisp-sqlite::destructive-p "select 1; drop table a"))
  (is (tuilisp-sqlite::destructive-p "-- x
update a set b = 1"))
  (is (not (tuilisp-sqlite::destructive-p "insert into a values ('delete')"))))

(test ctrl-p-runs-a-command-by-name
  (let ((state (memory-explorer)))
    (send state (key #\p :control))
    (is (search "Open cheap" (screen state 70 16)))
    (loop for char across "cheap" do (send state char))
    (send state :enter)
    (is (search "cheap one" (screen state 70 16)))
    (send state (key #\p :control))
    (loop for char across "schema" do (send state char))
    (send state :enter)
    (is (search "CREATE TABLE cheap" (screen state 70 16)))
    (send state (key #\p :control))
    (loop for char across "quit" do (send state char))
    (is (eq :quit (app-update state (key :enter))))))

(defun click (state column row)
  (send state (mouse-event :down :left column row)))

(defun cell-of (state text)
  "The column and row where TEXT is first drawn."
  (let ((lines (uiop:split-string (screen state 70 16) :separator '(#\Newline))))
    (loop for line in lines
          for row from 0
          for column = (search text line)
          when column return (values column row))))

(test a-click-chooses-a-table-a-cell-and-the-sql-line
  (let ((state (memory-explorer)))
    (multiple-value-bind (column row) (cell-of state "cheap (view)")
      (click state column row))
    (is (search "cheap one" (screen state 70 16)))
    (multiple-value-bind (column row) (cell-of state "two")
      (click state column row))
    (is (search "col 2/4  row 2, title = two" (screen state 70 16)))
    (multiple-value-bind (column row) (cell-of state "Enter runs it")
      (click state column row))
    (is (eq :input (tuilisp-sqlite::explorer-focus state)))))

(test the-wheel-moves-what-it-is-over
  (let ((state (memory-explorer)))
    (screen state 70 16)
    (send state (mouse-event :scroll-down nil 3 3))
    (is (search "cheap one" (screen state 70 16)))
    (send state (mouse-event :scroll-down nil 40 4))
    (is (= 1 (table-state-selected (tuilisp-sqlite::explorer-table-state state))))))

(test the-mouse-can-be-left-to-the-terminal
  (is (equal '("a.db" :mouse nil) (tuilisp-sqlite::parse-arguments '("--no-mouse" "a.db")))))
