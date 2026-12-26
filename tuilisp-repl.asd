;;;; tuilisp-repl.asd

(defsystem "tuilisp-repl"
  :description "A Lisp REPL in the terminal, drawn with TUILISP."
  :author "Fulish-code"
  :license "MIT"
  :version "0.10.0"
  :homepage "https://github.com/Fulish-code/tuilisp"
  :depends-on ("tuilisp-repl/core" "tuilisp-app" "bordeaux-threads" "trivial-gray-streams")
  :pathname "repl/"
  :components ((:file "run"))
  :in-order-to ((test-op (test-op "tuilisp-repl/tests"))))

(defsystem "tuilisp-repl/core"
  :description "The portable part of the TUILISP REPL: editor, evaluation and widget, to put inside an application."
  :author "Fulish-code"
  :license "MIT"
  :version "0.10.0"
  :depends-on ("tuilisp")
  :serial t
  :pathname "repl/"
  :components ((:file "package")
               (:file "syntax")
               (:file "editor")
               (:file "session")
               (:file "repl")
               (:file "view")))

(defsystem "tuilisp-repl/tests"
  :description "Tests for tuilisp-repl, on the test backend."
  :author "Fulish-code"
  :license "MIT"
  :depends-on ("tuilisp-repl" "fiveam")
  :serial t
  :pathname "tests/"
  :components ((:file "repl")
               (:file "repl-run"))
  :perform (test-op (op c)
             (unless (symbol-call :tuilisp-repl/tests :run-tests)
               (error "tuilisp-repl tests failed."))))
