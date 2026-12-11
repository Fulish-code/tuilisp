;;;; tuilisp-mezzano.asd
;;;;
;;;; The native Mezzano backend. Only "tuilisp-mezzano/pure" and "tuilisp-mezzano/tests" load
;;;; elsewhere; "tuilisp-mezzano" itself needs the Mezzano window system.

(defsystem "tuilisp-mezzano/pure"
  :description "The parts of the Mezzano backend that do not touch Mezzano: palette and key tables."
  :author "Fulish-code"
  :license "MIT"
  :version "0.4.0"
  :homepage "https://github.com/Fulish-code/tuilisp"
  :depends-on ("tuilisp")
  :serial t
  :pathname "mezzano/"
  :components ((:file "package")
               (:file "palette")
               (:file "keys")))

(defsystem "tuilisp-mezzano"
  :description "Native Mezzano backend for TUILISP: cells drawn into a compositor window, input from its events."
  :author "Fulish-code"
  :license "MIT"
  :version "0.4.0"
  :homepage "https://github.com/Fulish-code/tuilisp"
  :depends-on ("tuilisp" "tuilisp-mezzano/pure")
  :serial t
  :pathname "mezzano/"
  :components ((:file "backend")
               (:file "events")
               (:file "terminal")))

(defsystem "tuilisp-mezzano/tests"
  :description "Tests for the parts of tuilisp-mezzano that run on any implementation."
  :author "Fulish-code"
  :license "MIT"
  :depends-on ("tuilisp-mezzano/pure" "fiveam")
  :pathname "tests/"
  :components ((:file "mezzano-pure"))
  :perform (test-op (op c)
             (unless (symbol-call :tuilisp-mezzano/tests :run-tests)
               (error "tuilisp-mezzano tests failed."))))

(defsystem "tuilisp-mezzano/vm-tests"
  :description "Tests that need a Mezzano window; run them inside Mezzano (see tools/mezzano)."
  :author "Fulish-code"
  :license "MIT"
  :depends-on ("tuilisp-mezzano" "fiveam")
  :pathname "mezzano/"
  :components ((:file "tests")))
