;;;; scripts/run-tests.lisp
;;;;
;;;; Run the test suite from the command line and exit with a status code:
;;;;
;;;;   sbcl --non-interactive --load scripts/run-tests.lisp

(let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (if (probe-file setup)
      (load setup)
      (error "Quicklisp not found at ~A" setup)))

(let ((root (merge-pathnames "../" (make-pathname :name nil :type nil
                                                  :defaults *load-truename*))))
  (push (truename root) asdf:*central-registry*))

(ql:quickload "tuilisp/tests" :silent t)

(uiop:quit (if (uiop:symbol-call :tuilisp/tests :run-tests) 0 1))
