;;;; tuilisp-ansi.asd

(defsystem "tuilisp-ansi"
  :description "Real-terminal backend for TUILISP: raw mode, alternate screen and size on Unix and Windows."
  :author "Fulish-code"
  :license "MIT"
  :version "0.4.0"
  :homepage "https://github.com/Fulish-code/tuilisp"
  :depends-on ("tuilisp" "cffi" "babel" "trivial-gray-streams" "uiop")
  :serial t
  :pathname "ansi/"
  :components ((:file "package")
               (:file "ffi")
               (:file "stream")
               (:file "unix")
               (:file "windows")
               (:file "terminal")
               (:file "input"))
  :in-order-to ((test-op (test-op "tuilisp-ansi/tests"))))

(defsystem "tuilisp-ansi/tests"
  :description "Tests for the parts of tuilisp-ansi that need no real terminal."
  :author "Fulish-code"
  :license "MIT"
  :depends-on ("tuilisp-ansi" "fiveam")
  :pathname "tests/"
  :components ((:file "ansi-platform"))
  :perform (test-op (op c)
             (unless (symbol-call :tuilisp-ansi/tests :run-tests)
               (error "tuilisp-ansi tests failed."))))
