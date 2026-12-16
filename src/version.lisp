;;;; src/version.lisp

(in-package #:tuilisp)

(defun version ()
  "Return the version of TUILISP as a string, as declared in tuilisp.asd.
Return NIL where ASDF is not available (for example when the sources are loaded without it)."
  (let ((asdf (find-package "ASDF")))
    (when asdf
      (let ((find-system (find-symbol "FIND-SYSTEM" asdf))
            (component-version (find-symbol "COMPONENT-VERSION" asdf)))
        (when (and find-system component-version (fboundp find-system) (fboundp component-version))
          (let ((system (funcall find-system "tuilisp" nil)))
            (when system (funcall component-version system))))))))
