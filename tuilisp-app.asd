;;;; tuilisp-app.asd

(defsystem "tuilisp-app"
  :description "Runs TUILISP applications in their own thread: hot reloading, a message queue and inspection from the REPL."
  :author "Fulish-code"
  :license "MIT"
  :version "0.10.0"
  :homepage "https://github.com/Fulish-code/tuilisp"
  :depends-on ("tuilisp" "tuilisp-ansi" "bordeaux-threads")
  :serial t
  :pathname "app/"
  :components ((:file "package")
               (:file "app")
               (:file "loop")
               (:file "inspect")
               (:file "documentation"))
  :in-order-to ((test-op (test-op "tuilisp-app/tests"))))

(defsystem "tuilisp-app/tests"
  :description "Tests for tuilisp-app, which run on the test backend and need no terminal."
  :author "Fulish-code"
  :license "MIT"
  :depends-on ("tuilisp-app" "fiveam")
  :serial t
  :pathname "tests/"
  :components ((:file "app-package")
               (:file "app-runtime")
               (:file "app-hot-reload")
               (:file "app-errors")
               (:file "app-inspect")
               (:file "app-examples")
               (:file "gallery"))
  :perform (test-op (op c)
             (unless (symbol-call :tuilisp-app/tests :run-tests)
               (error "tuilisp-app tests failed."))))
