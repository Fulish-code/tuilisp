;;;; scripts/bench-pipeline.lisp
;;;;
;;;; Times the rendering pipeline at 80x24 and 200x60: a frame through a Terminal on the test
;;;; backend (full redraw, sparse update, heavy update), BUFFER-DIFF alone, the ANSI writer alone,
;;;; and the widgets of a typical screen (list, table and chart). For each scenario it prints
;;;; ms per frame, frames per second and bytes consed per frame. It asserts nothing.
;;;;
;;;;   sbcl --non-interactive --load scripts/bench-pipeline.lisp
;;;;   ccl --batch --load scripts/bench-pipeline.lisp
;;;;   ecl --load scripts/bench-pipeline.lisp
;;;;
;;;; Every scenario runs in several rounds of enough frames to last about a quarter of a second;
;;;; the table shows the median round. Bytes consed are only counted on SBCL (the column shows
;;;; "n/a" elsewhere). The scenarios that draw through a Terminal include the time to fill the
;;;; buffer, which the "fill only" rows measure by themselves: subtract it to get the pipeline.
;;;; Timings are noisy on a busy machine: run it more than once.

(let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (if (probe-file setup)
      (load setup)
      (error "Quicklisp not found at ~A" setup)))
(let ((root (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
  (push (truename root) (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF"))))
(funcall (find-symbol "QUICKLOAD" "QL") "tuilisp" :silent t)

(defpackage #:tuilisp-bench
  (:use #:cl #:tuilisp))

(in-package #:tuilisp-bench)

;;; Measuring

(defun bytes-consed ()
  "Bytes allocated so far, or NIL where this script does not know how to ask."
  #+sbcl (sb-ext:get-bytes-consed)
  #-sbcl nil)

(defun seconds-since (start)
  (/ (float (- (get-internal-real-time) start) 1d0) internal-time-units-per-second))

(defun median (numbers)
  (let ((sorted (sort (copy-list numbers) #'<)))
    (nth (floor (length sorted) 2) sorted)))

(defvar *rounds* 7)
(defvar *round-seconds* 0.25d0)

(defun calibrate (function)
  "How many calls of FUNCTION take about *ROUND-SECONDS*."
  (funcall function)
  (let ((count 1))
    (loop
      (let ((start (get-internal-real-time)))
        (dotimes (i count) (funcall function))
        (let ((seconds (seconds-since start)))
          (when (>= seconds (/ *round-seconds* 4))
            (return (max 1 (round (* count (/ *round-seconds* seconds))))))
          (setf count (* count 4)))))))

(defun measure (function)
  "Call FUNCTION many times. Returns the median milliseconds and bytes consed per call (NIL where
not known) and the number of calls per round."
  (let ((count (calibrate function))
        (times '())
        (bytes '()))
    (dotimes (round *rounds*)
      (let ((consed (bytes-consed))
            (start (get-internal-real-time)))
        (dotimes (i count) (funcall function))
        (push (/ (* 1000 (seconds-since start)) count) times)
        (when consed
          (push (/ (- (bytes-consed) consed) count) bytes))))
    (values (median times) (and bytes (median bytes)) count)))

(defvar *results* '())

(defun report (label size function)
  (multiple-value-bind (ms bytes) (measure function)
    (push (list label size ms bytes) *results*)
    (format t "~&~40A ~7A ~9,3F ms ~9,0F fps ~12A~%" label size ms (/ 1000 ms)
            (if bytes (format nil "~:D B" (round bytes)) "n/a"))
    (finish-output)))

;;; Content: styled text that is cheap to produce

(defparameter *styles*
  (coerce (loop for i below 24
                collect (style :fg (rgb (mod (* i 37) 256) (mod (* i 91) 256) (mod (* i 53) 256))
                               :bg (if (evenp i) :black (indexed (mod (* i 11) 256)))
                               :add-modifier (case (mod i 4) (0 :bold) (1 :italic) (t nil))))
          'simple-vector))

(defparameter *phases* 16)

(defun make-phase-rows (width height)
  "WIDTH-column strings for each of *PHASES* frames and HEIGHT rows, with different content."
  (let ((rows (make-array (list *phases* height))))
    (dotimes (phase *phases* rows)
      (dotimes (y height)
        (setf (aref rows phase y)
              (let ((string (make-string width)))
                (dotimes (x width string)
                  (setf (char string x)
                        (if (zerop (mod (+ x y phase) 7))
                            #\Space
                            (code-char (+ 33 (mod (+ (* x 7) (* y 3) (* phase 11)) 90))))))))))))

(defparameter +segment+ 10)

(defun fill-buffer (buffer rows phase)
  "Write the strings of RPHASE into BUFFER in styled segments of +SEGMENT+ columns."
  (let* ((phase (mod phase *phases*))
         (height (array-dimension rows 1))
         (width (rect-width (buffer-area buffer))))
    (dotimes (y height)
      (let ((string (aref rows phase y)))
        (loop for x from 0 below width by +segment+
              do (buffer-set-string buffer x y
                                    (subseq string x (min width (+ x +segment+)))
                                    (svref *styles* (mod (+ (floor x +segment+) y phase)
                                                         (length *styles*)))))))))

;;; The scenarios

(defun terminal-frames (width height kind backend-kind)
  "A function that draws one frame of KIND (:full, :sparse or :heavy) through a terminal."
  (let* ((rows (make-phase-rows width height))
         (stream (make-string-output-stream))
         (backend (ecase backend-kind
                    (:test (make-test-backend width height))
                    (:ansi (make-ansi-backend stream :size (size width height)))))
         (terminal (make-terminal backend))
         (blank-style (svref *styles* 3))
         (frame 0))
    ;; the sparse screen is drawn once, and then only a few cells change per frame
    (when (eq kind :sparse)
      (draw terminal (lambda (f) (fill-buffer (frame-buffer f) rows 0))))
    (lambda ()
      (incf frame)
      (draw terminal
            (ecase kind
              (:full (lambda (f)
                       (fill-buffer (frame-buffer f) rows 0)))
              (:heavy (lambda (f)
                        (fill-buffer (frame-buffer f) rows frame)))
              (:sparse (lambda (f)
                         (let ((buffer (frame-buffer f)))
                           (fill-buffer buffer rows 0)
                           ;; a clock, a counter and a progress mark change per frame
                           (buffer-set-string buffer (- width 12) 0
                                              (format nil "~10,'0D" (mod frame 1000000000))
                                              blank-style)
                           (buffer-set-string buffer 2 (1- height)
                                              (if (evenp frame) "-" "+") blank-style)
                           (buffer-set-string buffer (mod frame (- width 4)) (floor height 2)
                                              "****" blank-style))))))
      (when (eq kind :full)
        ;; forget the screen, so that the next frame has to send everything again
        (clear terminal))
      (when (eq backend-kind :ansi)
        (get-output-stream-string stream)))))

(defun fill-only (width height)
  (let ((rows (make-phase-rows width height))
        (buffer (buffer (rect 0 0 width height)))
        (frame 0))
    (lambda ()
      (incf frame)
      (fill-buffer buffer rows frame))))

(defun random-buffer-pair (width height changes)
  "Two buffers of the same area; CHANGES cells differ, or all of them if CHANGES is T."
  (let* ((rows (make-phase-rows width height))
         (prev (buffer (rect 0 0 width height)))
         (next (buffer (rect 0 0 width height))))
    (fill-buffer prev rows 0)
    (fill-buffer next rows (if (eq changes t) 1 0))
    (unless (eq changes t)
      (dotimes (i changes)
        (let ((cell (buffer-ref next (mod (* i 37) width) (mod (* i 11) height))))
          (cell-set-symbol cell "#"))))
    (values prev next)))

(defun diff-alone (width height changes)
  (multiple-value-bind (prev next) (random-buffer-pair width height changes)
    (lambda () (buffer-diff prev next))))

(defun writer-alone (width height changes)
  (multiple-value-bind (prev next) (random-buffer-pair width height changes)
    (let ((diff (buffer-diff prev next))
          (stream (make-string-output-stream))
          (backend nil))
      (setf backend (make-ansi-backend stream :size (size width height)))
      (lambda ()
        (backend-draw backend diff)
        (get-output-stream-string stream)))))

(defun output-bytes (width height changes)
  (multiple-value-bind (prev next) (random-buffer-pair width height changes)
    (let* ((stream (make-string-output-stream))
           (backend (make-ansi-backend stream :size (size width height))))
      (backend-draw backend (buffer-diff prev next))
      (length (get-output-stream-string stream)))))

(defun typical-screen (width height)
  "A function that renders a list, a table and a chart that share a WIDTH x HEIGHT buffer."
  (let* ((buffer (buffer (rect 0 0 width height)))
         (areas (split (layout-horizontal (list (constraint-percentage 30)
                                         (constraint-percentage 70)))
                (rect 0 0 width height)))
         (left (first areas))
         (right (split (layout-vertical (list (constraint-percentage 50)
                                       (constraint-percentage 50)))
              (second areas)))
         (items (loop for i below 100 collect (format nil "Item number ~D of the list" i)))
         (list (make-list-widget items :block (bordered-block :titles '("List"))
                                       :highlight-symbol ">> " :highlight-style :reversed))
         (list-state (make-list-state :selected 5))
         (rows (loop for i below 60
                     collect (list (format nil "~D" i) (format nil "host-~D" i)
                                   (if (evenp i) "up" "down") (format nil "~D ms" (* i 3)))))
         (table (make-table rows (list 4 12 6 (constraint-fill 1))
                            :header (make-table-row '("Id" "Host" "State" "Latency")
                                                    :style :bold)
                            :block (bordered-block :titles '("Table"))
                            :row-highlight-style :reversed))
         (table-state (make-table-state :selected 3))
         (frame 0))
    (lambda ()
      (incf frame)
      (let ((chart (make-chart
                    (list (make-dataset :name "line" :marker :braille :graph-type :line
                                        :style (style :fg :cyan)
                                        :data (loop for i from 0 to 100
                                                    collect (list (* i 0.1d0)
                                                                  (sin (+ (* i 0.1d0)
                                                                          (* frame 0.1d0)))))))
                    :block (bordered-block :titles '("Chart"))
                    :x-axis (make-axis :bounds '(0 10) :labels '("0" "5" "10"))
                    :y-axis (make-axis :bounds '(-1 1) :labels '("-1" "0" "1")))))
        (buffer-reset buffer)
        (render-stateful list left buffer list-state)
        (render-stateful table (first right) buffer table-state)
        (render chart (second right) buffer)))))

(defun run ()
  (format t "~&~A ~A, ~D rounds of about ~,2F s~%~%" (lisp-implementation-type)
          (lisp-implementation-version) *rounds* *round-seconds*)
  (format t "~&~40A ~7A ~12A ~14A ~12A~%" "scenario" "size" "ms/frame" "frames/s" "consed/frame")
  (dolist (dimensions '((80 24) (200 60)))
    (destructuring-bind (width height) dimensions
      (let ((size (format nil "~Dx~D" width height))
            (sparse-changes 8))
        (report "fill only (no terminal)" size (fill-only width height))
        (report "frame, full redraw (test backend)" size
                (terminal-frames width height :full :test))
        (report "frame, sparse update (test backend)" size
                (terminal-frames width height :sparse :test))
        (report "frame, heavy update (test backend)" size
                (terminal-frames width height :heavy :test))
        (report "frame, sparse update (ANSI writer)" size
                (terminal-frames width height :sparse :ansi))
        (report "frame, heavy update (ANSI writer)" size
                (terminal-frames width height :heavy :ansi))
        (report "buffer-diff, sparse" size (diff-alone width height sparse-changes))
        (report "buffer-diff, heavy" size (diff-alone width height t))
        (report "ANSI writer, sparse" size (writer-alone width height sparse-changes))
        (report "ANSI writer, heavy" size (writer-alone width height t))
        (report "widgets: list + table + chart" size (typical-screen width height))
        (format t "~&  ANSI output of one frame: ~:D characters sparse, ~:D heavy~%~%"
                (output-bytes width height sparse-changes) (output-bytes width height t)))))
  (format t "~&Frame budget for 60 fps: 16.7 ms.~%"))

;; scripts/profile-pipeline.lisp loads this file for its scenarios and sets this variable
(unless (boundp 'cl-user::*tuilisp-bench-library*)
  (run))
