;;;; tools/mezzano/run-mezzano-tests.lisp
;;;;
;;;; Load the Mezzano backend and run its tests inside Mezzano: the tests of tests/mezzano-pure.lisp
;;;; and those of mezzano/tests.lisp, which open windows and so need the compositor. The summary
;;;; goes to *RESULT-FILE*, which the host reads (`mz.py mezzano-tests`).
;;;;
;;;;   (load "REMOTE:/mnt/d/TUILISP/tools/mezzano/run-mezzano-tests.lisp")

(defvar cl-user::*tuilisp-root* "REMOTE:/mnt/d/TUILISP/")
(defvar cl-user::*result-file* "REMOTE:/mnt/d/mezzano-vm/result.txt")

(load (concatenate 'string cl-user::*tuilisp-root* "tools/mezzano/loader.lisp"))

(with-open-file (out cl-user::*result-file* :direction :output :if-exists :supersede)
  (let ((*standard-output* (make-broadcast-stream *standard-output* out)))
    (handler-case
        (progn
          (unless (find-package "FIVEAM")
            (load (concatenate 'string cl-user::*tuilisp-root* "tools/mezzano/mini-fiveam.lisp")))
          (load (concatenate 'string cl-user::*tuilisp-root* "tools/mezzano/load-backend.lisp"))
          ;; the mini runner runs every test it knows: start from none
          (setf (symbol-value (find-symbol "*TESTS*" "FIVEAM")) '())
          (load (concatenate 'string cl-user::*tuilisp-root* "tests/mezzano-pure.lisp"))
          (cl-user::load-system-files (cl-user::asd-files "tuilisp-mezzano.asd"
                                                          "tuilisp-mezzano/vm-tests"))
          (format t "~&Loaded. Running.~%")
          (funcall (find-symbol "RUN!" "FIVEAM")))
      (error (condition)
        (format t "~&ERROR: ~A~%" condition)))
    (finish-output out)))
