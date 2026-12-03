;;;; tuilisp.asd

(defsystem "tuilisp"
  :description "Immediate-mode terminal user interfaces for Common Lisp, modelled on Ratatui."
  :author "Fulish-code"
  :license "MIT"
  :version "0.1.0"
  :homepage "https://github.com/Fulish-code/tuilisp"
  :depends-on ()
  :serial t
  :pathname "src/"
  :components ((:file "package")
               (:file "version")
               (:file "geometry")
               (:file "palette-data")
               (:file "style")
               (:file "stylize"))
  :in-order-to ((test-op (test-op "tuilisp/tests"))))

(defsystem "tuilisp/tests"
  :description "Test suite for TUILISP."
  :author "Fulish-code"
  :license "MIT"
  :depends-on ("tuilisp" "fiveam")
  :serial t
  :pathname "tests/"
  :components ((:file "package")
               (:file "suite")
               (:file "version")
               (:file "geometry")
               (:file "color")
               (:file "style"))
  :perform (test-op (op c)
             (unless (symbol-call :tuilisp/tests :run-tests)
               (error "TUILISP tests failed."))))
