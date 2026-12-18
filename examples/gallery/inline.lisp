;;;; examples/gallery/inline.lisp
;;;;
;;;; Port of Ratatui's examples/apps/inline: a list of downloads in an inline viewport, that is, a
;;;; strip of the terminal below the cursor instead of the alternate screen. Four workers take ten
;;;; downloads; each finished download is printed above the viewport with INSERT-BEFORE (and so
;;;; stays in the scrollback), and the program ends when they are all done. q or Ctrl+C quits
;;;; early.
;;;;
;;;; What differs: the original runs a thread per worker and sends events through channels, with
;;;; random sizes. Here there are no threads: a :TICK message that a subscription sends advances
;;;; every worker, and the sizes are a fixed list. The gauges are the same widgets (a Gauge for
;;;; the overall progress and a LineGauge per worker). The viewport is :INLINE 8 and it goes to
;;;; RUN-APP, which hands the terminal to the application as APP-TERMINAL, so UPDATE can call
;;;; INSERT-BEFORE through the registered application.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-app")' --load examples/gallery/inline.lisp \
;;;;        --eval '(tuilisp-gallery-inline:main)' --eval '(quit)'

(defpackage #:tuilisp-gallery-inline
  (:use #:cl #:tuilisp)
  (:export #:main #:downloads #:viewport-height))

(in-package #:tuilisp-gallery-inline)

(defparameter *viewport-height* 8)
(defparameter *sizes* '(120 340 75 410 230 60 500 150 280 90)
  "The size of each download, in steps.")
(defparameter *worker-count* 4)

(defun finished-line (id)
  "The line printed above the viewport when the download ID is done."
  (line (list (span "Finished " (style :fg :green)) (span (format nil "download ~D" (1+ id))
                                                           (style :add-modifier :bold)))))

(defun print-above (id)
  "Print the line of the finished download ID above the viewport, if there is a terminal."
  (let* ((app (tuilisp-app:find-app 'downloads))
         (terminal (and app (tuilisp-app:app-terminal app))))
    (when terminal
      (insert-before terminal 1
                     (lambda (buffer)
                       (render (finished-line id) (buffer-area buffer) buffer))))))

(define-app downloads
    ((pending (loop for i below (length *sizes*) collect i))   ; ids not started yet
     (workers (make-array *worker-count* :initial-element nil)) ; (id . progress) or nil
     (done 0))
  (:minimum-size 20 4)
  (:init (state)
    (dotimes (w *worker-count*)
      (setf (aref workers w) (and pending (cons (pop pending) 0)))))
  (:subscriptions (state) (list (list 0.1 :tick)))
  (:update (state message)
    (let ((result (if (eq message :tick)
                      (progn (dotimes (w *worker-count*)
                               (let ((job (aref workers w)))
                                 (when job
                                   (incf (cdr job) 10)
                                   (when (>= (cdr job) (nth (car job) *sizes*))
                                     (print-above (car job))
                                     (incf done)
                                     (setf (aref workers w)
                                           (and pending (cons (pop pending) 0)))))))
                             nil)
                      (key-case message
                        (#\q :quit)))))
      (or result (when (= done (length *sizes*)) :quit))))
  (:view (state frame)
    (with-layout (:vertical 2 (:fill 1) :in frame) (top body)
      (render-widget frame
                     (make-gauge :block (make-block :titles (list (format nil "Downloads: ~D/~D done"
                                                                          done (length *sizes*))))
                                 :ratio (/ done (length *sizes*))
                                 :gauge-style (style :fg :blue))
                     top)
      (let ((jobs (coerce workers 'list)))
        (loop for job in jobs
              for row in (rect-rows body)
              do (when job
                   (render-widget
                    frame
                    (make-line-gauge :ratio (min 1 (/ (cdr job) (nth (car job) *sizes*)))
                                     :label (format nil "Download ~2D" (1+ (car job)))
                                     :filled-style (style :fg :cyan)
                                     :filled-symbol "█" :unfilled-symbol "░")
                    row)))))))

(defun main ()
  "Run the inline example in the lower part of the terminal."
  (tuilisp-app:run-app 'downloads :viewport (list :inline *viewport-height*)))
