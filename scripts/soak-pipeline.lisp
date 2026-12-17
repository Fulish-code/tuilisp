;;;; scripts/soak-pipeline.lisp
;;;;
;;;; SBCL ONLY. Draws many thousands of frames with random changes through a terminal on the ANSI
;;;; backend and on the test backend, and checks that the memory the program keeps stays flat: the
;;;; heap after a full garbage collection is compared at the start and after every batch of
;;;; frames. It also prints the time of the slowest frames, which shows pauses. It exits with
;;;; status 1 if the retained memory grows by more than the allowed amount.
;;;;
;;;;   sbcl --non-interactive --load scripts/soak-pipeline.lisp
;;;;
;;;; The core library has no SBCL-specific code; the heap functions live only in this script.

#-sbcl (error "scripts/soak-pipeline.lisp needs SBCL (it reads the size of the heap).")

(defvar cl-user::*tuilisp-bench-library* t)
(load (merge-pathnames "bench-pipeline.lisp" *load-truename*))

(in-package #:tuilisp-bench)

(defparameter *batches* 8)
(defparameter *frames-per-batch* 1500)
(defparameter *allowed-growth* (* 256 1024)
  "Bytes the retained heap may grow between the end of the warm-up and the end of the run.")

(defun retained-bytes ()
  (sb-ext:gc :full t)
  (sb-kernel:dynamic-usage))

(defun random-frame-function (width height backend-kind)
  "A function that draws a frame where a random part of the screen changes, now and then also all
of it, and some cells hold a wide character."
  (let* ((rows (make-phase-rows width height))
         (stream (make-broadcast-stream))
         (backend (ecase backend-kind
                    (:test (make-test-backend width height))
                    (:ansi (make-ansi-backend stream :size (size width height)))))
         (terminal (make-terminal backend))
         (random (make-random-state nil))
         (wide (coerce (list (code-char #x4E16)) 'string)))
    (lambda ()
      (draw terminal
            (lambda (frame)
              (let ((buffer (frame-buffer frame)))
                (fill-buffer buffer rows (if (zerop (random 20 random)) (random 100 random) 0))
                (dotimes (i (random 40 random))
                  (buffer-set-string buffer (random (max 1 (- width 4)) random)
                                     (random height random)
                                     (if (zerop (random 4 random)) wide "*#")
                                     (svref *styles* (random (length *styles*) random))))))))))

(defun soak (width height backend-kind)
  (format t "~&~Dx~D, ~(~A~) backend: ~D frames in ~D batches~%" width height backend-kind
          (* *batches* *frames-per-batch*) *batches*)
  (let ((function (random-frame-function width height backend-kind))
        (slowest 0)
        (times (make-array (* *batches* *frames-per-batch*)))
        (count 0)
        (baseline nil)
        (last nil))
    ;; warm-up: compilation of lazy things, caches, the heap settling
    (dotimes (i 500) (funcall function))
    (setf baseline (retained-bytes))
    (format t "  retained after warm-up: ~:D bytes~%" baseline)
    (dotimes (batch *batches*)
      (dotimes (i *frames-per-batch*)
        (let ((start (get-internal-real-time)))
          (funcall function)
          (let ((elapsed (- (get-internal-real-time) start)))
            (setf (svref times count) elapsed)
            (incf count)
            (setf slowest (max slowest elapsed)))))
      (setf last (retained-bytes))
      (format t "  batch ~D: retained ~:D bytes (~@:D since warm-up)~%" (1+ batch) last
              (- last baseline)))
    (let* ((sorted (sort times #'<))
           (ms (lambda (units) (/ (* 1000.0 units) internal-time-units-per-second))))
      (format t "  frame time: median ~,3F ms, 99th percentile ~,3F ms, slowest ~,3F ms~%"
              (funcall ms (aref sorted (floor (length sorted) 2)))
              (funcall ms (aref sorted (floor (* 99 (length sorted)) 100)))
              (funcall ms slowest)))
    (let ((growth (- last baseline)))
      (when (> growth *allowed-growth*)
        (format t "  FAIL: the retained memory grew by ~:D bytes (allowed ~:D)~%" growth
                *allowed-growth*)
        (return-from soak nil))
      (format t "  ok: the retained memory is flat~%")
      t)))

(let ((ok t))
  (dolist (size '((80 24) (200 60)))
    (dolist (kind '(:ansi :test))
      (unless (soak (first size) (second size) kind)
        (setf ok nil))))
  (sb-ext:exit :code (if ok 0 1) :abort t))
