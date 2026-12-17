;;;; scripts/profile-pipeline.lisp
;;;;
;;;; SBCL ONLY. Profiles the rendering pipeline with sb-sprof, in the allocation and the CPU
;;;; modes, for the scenarios of scripts/bench-pipeline.lisp at 200x60, and prints the flat
;;;; report of each. The core library has no SBCL-specific code; this script is the only place
;;;; that uses sb-sprof.
;;;;
;;;;   sbcl --non-interactive --load scripts/profile-pipeline.lisp
;;;;
;;;; The top entries of the last run are summarised in docs/performance.md.
;;;;
;;;; sb-sprof does not work on SBCL for Windows (its functions are not defined there): run it on
;;;; Linux or in WSL. In the allocation mode the report only names the allocation routines of the
;;;; runtime and no caller, so for what allocates use the bytes consed of scripts/bench-pipeline.lisp
;;;; scenario by scenario. In the CPU mode, "pthread_sigmask" and similar entries are the cost of
;;;; the profiler itself.

#-sbcl (error "scripts/profile-pipeline.lisp needs SBCL (sb-sprof).")

(require :sb-sprof)

(defvar cl-user::*tuilisp-bench-library* t)
(load (merge-pathnames "bench-pipeline.lisp" *load-truename*))

(in-package #:tuilisp-bench)

(defparameter *profiled-scenarios*
  `(("frame, heavy update (ANSI writer)" . ,(lambda () (terminal-frames 200 60 :heavy :ansi)))
    ("frame, sparse update (ANSI writer)" . ,(lambda () (terminal-frames 200 60 :sparse :ansi)))
    ("frame, full redraw (test backend)" . ,(lambda () (terminal-frames 200 60 :full :test)))
    ("buffer-diff, sparse" . ,(lambda () (diff-alone 200 60 8)))
    ("buffer-diff, heavy" . ,(lambda () (diff-alone 200 60 t)))
    ("ANSI writer, heavy" . ,(lambda () (writer-alone 200 60 t)))
    ("widgets: list + table + chart" . ,(lambda () (typical-screen 200 60)))))

(defun profile-scenario (name make-function mode seconds)
  (let ((function (funcall make-function))
        (count 0))
    (format t "~&~%==== ~A, ~(~A~) mode ====~%" name mode)
    (sb-sprof:with-profiling (:mode mode :sample-interval 0.0005 :max-samples 100000
                              :threads :all :report nil)
      (let ((start (get-internal-real-time)))
        (loop while (< (seconds-since start) seconds)
              do (funcall function) (incf count))))
    (format t "~D frames~%" count)
    (sb-sprof:report :type :flat :max (if (eq mode :cpu) 24 6))
    (sb-sprof:reset)))

(dolist (mode '(:cpu :alloc))
  (dolist (scenario *profiled-scenarios*)
    (profile-scenario (car scenario) (cdr scenario) mode 3)))
