;;;; tools/pty/repl-probe.lisp
;;;;
;;;; What drive-repl.py runs inside the pseudo-terminal.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (truename (merge-pathnames "../../" (make-pathname :name nil :type nil
                                                         :defaults *load-truename*)))
      (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF")))
(funcall (find-symbol "QUICKLOAD" "QL") "tuilisp-repl" :silent t)
(funcall (find-symbol "REPL" "TUILISP-REPL") :history-file nil)
(write-line "PROBE-EXITED")
