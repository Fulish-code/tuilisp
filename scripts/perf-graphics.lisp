;;;; scripts/perf-graphics.lisp
;;;;
;;;; A small performance check of the graphics widgets: renders a chart, a canvas with the world
;;;; map and a calendar many times at 80x24 and 200x60 and prints the time of each. It asserts
;;;; nothing; it is there to notice slowdowns.
;;;;
;;;;   sbcl --non-interactive --load scripts/perf-graphics.lisp
;;;;   ccl --batch --load scripts/perf-graphics.lisp
;;;;   ecl --load scripts/perf-graphics.lisp

(let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (if (probe-file setup)
      (load setup)
      (error "Quicklisp not found at ~A" setup)))
(let ((root (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
  (push (truename root) (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF"))))
(funcall (find-symbol "QUICKLOAD" "QL") "tuilisp" :silent t)

(defpackage #:tuilisp-perf
  (:use #:cl #:tuilisp))

(in-package #:tuilisp-perf)

(defun sine-data (phase)
  (loop for i from 0 to 200 collect (list (* i 0.05d0) (sin (+ (* i 0.05d0) phase)))))

(defun make-demo-chart (phase)
  (make-chart (list (make-dataset :name "line" :data (sine-data phase) :graph-type :line
                                  :marker :braille :style (style :fg :cyan))
                    (make-dataset :name "scatter" :data (sine-data (+ phase 1)) :marker :dot
                                  :style (style :fg :yellow))
                    (make-dataset :name "bars" :data (loop for i to 10 collect (list i (sin i)))
                                  :graph-type :bar :marker :block))
              :block (bordered-block :titles '("Chart"))
              :x-axis (make-axis :title "x" :bounds '(0 10) :labels '("0" "5" "10"))
              :y-axis (make-axis :title "y" :bounds '(-1 1) :labels '("-1" "0" "1"))))

(defun make-map-canvas (marker resolution)
  (make-canvas :marker marker :x-bounds '(-180 180) :y-bounds '(-90 90)
               :paint (lambda (context)
                        (canvas-context-draw context (make-world-map :resolution resolution))
                        (canvas-context-draw context (make-circle 0 0 40)))))

(defun time-renders (name width height count widget-function)
  (let* ((area (rect 0 0 width height))
         (buffer (buffer area))
         (start (get-internal-real-time)))
    (dotimes (i count)
      (render (funcall widget-function i) area buffer))
    (let ((seconds (/ (float (- (get-internal-real-time) start) 1d0)
                      internal-time-units-per-second)))
      (format t "~&~28A ~3Dx~2D  ~5D renders  ~8,3F s  ~8,3F ms each~%" name width height count
              seconds (/ (* 1000 seconds) count)))))

(defun run ()
  (format t "~&~A ~A~%" (lisp-implementation-type) (lisp-implementation-version))
  (dolist (size '((80 24 300) (200 60 100)))
    (destructuring-bind (width height count) size
      (time-renders "chart (3 datasets)" width height count #'make-demo-chart)
      (time-renders "canvas, braille, low map" width height count
                    (lambda (i) (declare (ignore i)) (make-map-canvas :braille :low)))
      (time-renders "canvas, braille, high map" width height count
                    (lambda (i) (declare (ignore i)) (make-map-canvas :braille :high)))
      (time-renders "canvas, half block, high map" width height count
                    (lambda (i) (declare (ignore i)) (make-map-canvas :half-block :high)))
      (time-renders "calendar" width height count
                    (lambda (i) (declare (ignore i))
                      (make-monthly (date 2024 2 1) :show-month-header (style)
                                                    :show-weekdays-header (style)
                                                    :block (bordered-block)))))))

(run)
