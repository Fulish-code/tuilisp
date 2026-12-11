;;;; tools/mezzano/eval.lisp
;;;;
;;;; Evaluate every form in the host file D:\mezzano-vm\in.lisp, in package CL-USER, and write
;;;; what they print and return to D:\mezzano-vm\out.txt, ending with a "<<done>>" line. Errors
;;;; are reported in the file and never leave Mezzano in its debugger. Run by `mz.py eval`.

(with-open-file (out "REMOTE:/mnt/d/mezzano-vm/out.txt" :direction :output :if-exists :supersede)
  (let ((*standard-output* (make-broadcast-stream *standard-output* out))
        (*package* (find-package "CL-USER")))
    (handler-case
        (with-open-file (in "REMOTE:/mnt/d/mezzano-vm/in.lisp")
          (loop for form = (read in nil in)
                until (eq form in)
                do (handler-case
                       (let ((values (multiple-value-list (eval form))))
                         (format t "~&=> ~{~S~^ ; ~}~%" values))
                     (error (condition)
                       (format t "~&ERROR: ~A~%" condition)))))
      (error (condition)
        (format t "~&ERROR (reading): ~A~%" condition)))
    (format t "~&<<done>>~%")
    (finish-output out)))
