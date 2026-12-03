;;;; scripts/run-tests.lisp
;;;;
;;;; Run the test suite from the command line and exit with a status code
;;;; (0: all passed, 1: some test failed, 2: the system could not be loaded):
;;;;
;;;;   sbcl --non-interactive --load scripts/run-tests.lisp
;;;;   ccl --batch --load scripts/run-tests.lisp
;;;;   ecl --load scripts/run-tests.lisp

(defpackage #:tuilisp-test-runner
  (:use #:cl))

(in-package #:tuilisp-test-runner)

(defun quit-with (code)
  (if (find-package "UIOP")
      (funcall (intern "QUIT" "UIOP") code)
      (progn (format *error-output* "~&Exiting with status ~D~%" code)
             (finish-output *error-output*)
             #+ecl (ext:quit code)
             #+ccl (ccl:quit code)
             #+sbcl (sb-ext:exit :code code :abort t))))

(handler-case
    (progn
      (let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
        (if (probe-file setup)
            (load setup)
            (error "Quicklisp not found at ~A" setup)))
      (let ((root (merge-pathnames "../" (make-pathname :name nil :type nil
                                                        :defaults *load-truename*))))
        (push (truename root) (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF"))))
      (funcall (find-symbol "QUICKLOAD" "QL") "tuilisp/tests" :silent t))
  (error (condition)
    (format *error-output* "~&Could not load the test system: ~A~%" condition)
    (quit-with 2)))

(quit-with (if (funcall (find-symbol "RUN-TESTS" "TUILISP/TESTS")) 0 1))
