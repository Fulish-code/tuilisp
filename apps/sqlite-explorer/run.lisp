;;;; apps/sqlite-explorer/run.lisp
;;;;
;;;;   sbcl --script apps/sqlite-explorer/run.lisp [--write] [--sqlite3 PROGRAM] DATABASE

(require "asdf")
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(let ((here (make-pathname :name nil :type nil :defaults *load-truename*)))
  (dolist (directory (list here (truename (merge-pathnames "../../" here))))
    (push directory (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF")))))
(funcall (find-symbol "QUICKLOAD" "QL") "tuilisp-sqlite" :silent t)
(uiop:quit (funcall (find-symbol "MAIN" "TUILISP-SQLITE")))
