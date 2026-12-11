;;;; tools/mezzano/run-tests.lisp
;;;;
;;;; Load TUILISP and its tests into Mezzano straight from the file server and run them. The
;;;; summary goes to the file given in *RESULT-FILE*, which the host reads.
;;;;
;;;;   (load "REMOTE:/mnt/d/TUILISP/tools/mezzano/run-tests.lisp")

(defvar cl-user::*tuilisp-root* "REMOTE:/mnt/d/TUILISP/")
(defvar cl-user::*result-file* "REMOTE:/mnt/d/mezzano-vm/result.txt")

(load (concatenate 'string cl-user::*tuilisp-root* "tools/mezzano/loader.lisp"))

(with-open-file (out cl-user::*result-file* :direction :output :if-exists :supersede)
  (let ((*standard-output* (make-broadcast-stream *standard-output* out)))
    (handler-case
        (progn
          (load (concatenate 'string cl-user::*tuilisp-root* "tools/mezzano/mini-fiveam.lisp"))
          (cl-user::load-system-files (cl-user::asd-files "tuilisp.asd" "tuilisp"))
          (cl-user::load-system-files (cl-user::asd-files "tuilisp.asd" "tuilisp/tests"))
          (format t "~&Loaded. Running.~%")
          (funcall (find-symbol "RUN-TESTS" "TUILISP/TESTS")))
      (error (condition)
        (format t "~&ERROR: ~A~%" condition)))
    (finish-output out)))
