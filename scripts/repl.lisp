;;;; scripts/repl.lisp
;;;;
;;;; Open the TUILISP REPL. Needs Quicklisp for the dependencies.
;;;;
;;;;   sbcl --load scripts/repl.lisp

(let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (if (probe-file setup)
      (load setup)
      (error "Quicklisp not found at ~A" setup)))

(push (truename (merge-pathnames "../" (make-pathname :name nil :type nil
                                                      :defaults *load-truename*)))
      (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF")))

(funcall (find-symbol "QUICKLOAD" "QL") "tuilisp-repl" :silent t)
(funcall (find-symbol "REPL" "TUILISP-REPL"))
(funcall (find-symbol "QUIT" "UIOP"))
