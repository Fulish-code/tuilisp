;;;; apps/sqlite-explorer/tuilisp-sqlite.asd

(defsystem "tuilisp-sqlite"
  :description "A terminal explorer for SQLite databases, built on TUILISP. It drives the sqlite3 program."
  :author "Fulish-code"
  :license "MIT"
  :version "0.1.0"
  :homepage "https://github.com/Fulish-code/tuilisp"
  :depends-on ("tuilisp" "tuilisp-app" "bordeaux-threads" "uiop")
  :serial t
  :pathname "src/"
  :components ((:file "package")
               (:file "json")
               (:file "database")
               (:file "sqlite3")
               (:file "history")
               (:file "app")
               (:file "detail")
               (:file "sort")
               (:file "export")
               (:file "ask")
               (:file "commands")
               (:file "mouse")
               (:file "main"))
  :in-order-to ((test-op (test-op "tuilisp-sqlite/tests"))))

(defsystem "tuilisp-sqlite/tests"
  :description "Tests for tuilisp-sqlite. Those that need sqlite3 are skipped without it."
  :author "Fulish-code"
  :license "MIT"
  :depends-on ("tuilisp-sqlite" "fiveam")
  :pathname "tests/"
  :components ((:file "tests"))
  :perform (test-op (op c)
             (unless (symbol-call :tuilisp-sqlite/tests :run-tests)
               (error "tuilisp-sqlite tests failed."))))
