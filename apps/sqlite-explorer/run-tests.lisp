;;;; apps/sqlite-explorer/run-tests.lisp
;;;;
;;;;   sbcl --non-interactive --load apps/sqlite-explorer/run-tests.lisp < /dev/null
;;;;
;;;; Exit status: 0 all passed, 1 some failed, 2 the system could not be loaded. The tests that
;;;; need sqlite3 take it from TUILISP_SQLITE3 or the PATH; without it they are skipped.

(require "asdf")

(handler-case
    (progn
      (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
      (let ((here (make-pathname :name nil :type nil :defaults *load-truename*)))
        (dolist (directory (list here (truename (merge-pathnames "../../" here))))
          (push directory (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF")))))
      (funcall (find-symbol "QUICKLOAD" "QL") "tuilisp-sqlite/tests" :silent t))
  (error (condition)
    (format *error-output* "~&Could not load the test system: ~A~%" condition)
    (uiop:quit 2)))

(uiop:quit (if (funcall (find-symbol "RUN-TESTS" "TUILISP-SQLITE/TESTS")) 0 1))
