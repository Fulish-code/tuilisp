;;;; tuilisp.asd

(defsystem "tuilisp"
  :description "Immediate-mode terminal user interfaces for Common Lisp, modelled on Ratatui."
  :author "Fulish-code"
  :license "MIT"
  :version "0.7.0"
  :homepage "https://github.com/Fulish-code/tuilisp"
  :depends-on ()
  :serial t
  :pathname "src/"
  :components ((:file "package")
               (:file "utils")
               (:file "version")
               (:file "geometry")
               (:file "cassowary")
               (:file "layout")
               (:file "palette-data")
               (:file "style")
               (:file "stylize")
               (:file "unicode-width-data")
               (:file "grapheme-data")
               (:file "unicode")
               (:file "text")
               (:file "symbols-data")
               (:file "symbols")
               (:file "cell")
               (:file "buffer")
               (:file "widget")
               (:file "borders")
               (:file "padding")
               (:file "block")
               (:file "shadow")
               (:file "clear")
               (:file "fill")
               (:file "reflow")
               (:file "paragraph")
               (:file "list-state")
               (:file "diff")
               (:file "backend")
               (:file "test-backend")
               (:file "ansi")
               (:file "terminal")
               (:file "event")
               (:file "input-parser"))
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
               (:file "cassowary")
               (:file "layout")
               (:file "color")
               (:file "style")
               (:file "float")
               (:file "unicode")
               (:file "span")
               (:file "line")
               (:file "text")
               (:file "assert")
               (:file "cell")
               (:file "buffer")
               (:file "widget")
               (:file "symbols")
               (:file "borders")
               (:file "block")
               (:file "clear")
               (:file "reflow")
               (:file "paragraph")
               (:file "list-state")
               (:file "diff")
               (:file "test-backend")
               (:file "ansi")
               (:file "terminal")
               (:file "event")
               (:file "input-parser"))
  :perform (test-op (op c)
             (unless (symbol-call :tuilisp/tests :run-tests)
               (error "TUILISP tests failed."))))
