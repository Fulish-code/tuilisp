;;;; scripts/run-repl-tests.lisp
;;;;
;;;; Run the tests of tuilisp-repl, which need threads and no terminal. Exit status: 0 all passed,
;;;; 1 some failed, 2 the system could not be loaded.
;;;;
;;;;   sbcl --non-interactive --load scripts/run-repl-tests.lisp < /dev/null

(handler-case
    (progn
      (let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
        (if (probe-file setup)
            (load setup)
            (error "Quicklisp not found at ~A" setup)))
      (push (truename (merge-pathnames "../" (make-pathname :name nil :type nil
                                                            :defaults *load-truename*)))
            (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF")))
      (funcall (find-symbol "QUICKLOAD" "QL") "tuilisp-repl/tests" :silent t))
  (error (condition)
    (format *error-output* "~&Could not load the test system: ~A~%" condition)
    (funcall (find-symbol "QUIT" "UIOP") 2)))

(funcall (find-symbol "QUIT" "UIOP")
         (if (funcall (find-symbol "RUN-TESTS" "TUILISP-REPL/TESTS")) 0 1))
