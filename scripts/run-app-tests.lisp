;;;; scripts/run-app-tests.lisp
;;;;
;;;; Run the tests of tuilisp-app, which need threads (SBCL, CCL or any implementation that
;;;; Bordeaux-Threads supports) and no terminal. Exit status: 0 all passed, 1 some failed, 2 the
;;;; system could not be loaded.
;;;;
;;;;   sbcl --non-interactive --load scripts/run-app-tests.lisp < /dev/null

(defpackage #:tuilisp-app-test-runner
  (:use #:cl))

(in-package #:tuilisp-app-test-runner)

(defun quit-with (code)
  (if (find-package "UIOP")
      (funcall (intern "QUIT" "UIOP") code)
      (progn (finish-output *error-output*)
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
      (funcall (find-symbol "QUICKLOAD" "QL") "tuilisp-app/tests" :silent t))
  (error (condition)
    (format *error-output* "~&Could not load the test system: ~A~%" condition)
    (quit-with 2)))

(quit-with (if (funcall (find-symbol "RUN-TESTS" "TUILISP-APP/TESTS")) 0 1))
