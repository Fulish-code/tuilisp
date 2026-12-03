;;;; src/version.lisp

(in-package #:tuilisp)

(defun version ()
  "Return the version of TUILISP as a string, as declared in tuilisp.asd."
  (asdf:component-version (asdf:find-system "tuilisp")))
