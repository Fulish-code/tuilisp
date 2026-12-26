;;;; apps/sqlite-explorer/screenshot-data.lisp
;;;;
;;;; Canned answers in place of a database, for the picture that scripts/screenshots.lisp draws:
;;;; neither sqlite3 nor a database file is needed. The rows are those of sample/sample.sql.

(in-package #:tuilisp-sqlite)

(defclass canned-database (database) ())

(defmethod db-objects ((database canned-database))
  '(("authors" . :table) ("books" . :table) ("sales" . :table) ("best_sellers" . :view)))

(defmethod db-schema ((database canned-database) name)
  (values '() ""))

(defmethod db-rows ((database canned-database) name limit)
  (make-result))

(defmethod db-query ((database canned-database) sql limit)
  (make-result
   :columns '("title" "author" "sold" "year" "price")
   :rows (loop for (title author sold year price)
                 in '(("The Dispossessed" "Ursula K. Le Guin" "435" "1974" "11.0")
                      ("Beowulf" "Anonymous" "432" nil "7.5")
                      ("ノルウェイの森" "村上春樹" "432" "1987" "12.0")
                      ("The Cyberiad" "Stanisław Lem" "431" "1965" "9.0")
                      ("Ficciones" "Jorge Luis Borges" "424" "1944" "10.25")
                      ("Solaris" "Stanisław Lem" "424" "1961" "8.75")
                      ("A Wizard of Earthsea" "Ursula K. Le Guin" "422" "1968" "9.5"))
               collect (list title author (list :number sold)
                             (if year (list :number year) :null)
                             (list :number price)))))

;; The clock that times queries always says that two milliseconds passed.
(let ((ticks 0))
  (setf *clock* (lambda () (incf ticks (floor internal-time-units-per-second 500)))))
