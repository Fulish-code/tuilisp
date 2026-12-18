;;;; examples/gallery/chart.lisp
;;;;
;;;; Port of Ratatui's examples/apps/chart: an animated chart of two sine signals whose window
;;;; slides along the x axis, a bar chart made with a dataset of the :BAR kind, and a line chart
;;;; of two points with its legend at the top left. q quits; space pauses the animation.
;;;;
;;;; What differs: the signals are not iterators that are drained and refilled on every tick. The
;;;; state is only the tick number, and the data of a frame is computed from it (a sine is a
;;;; function of x), so the view is a pure function of the state and a tick can be replayed. The
;;;; scatter chart of the original, which only has three tables of numbers, is left out.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-app")' --load examples/gallery/chart.lisp \
;;;;        --eval '(tuilisp-gallery-chart:main)' --eval '(quit)'

(defpackage #:tuilisp-gallery-chart
  (:use #:cl #:tuilisp)
  (:export #:main #:charts #:signal-points))

(in-package #:tuilisp-gallery-chart)

(defun signal-points (first-index count interval period scale)
  "COUNT points of a sine signal starting at the sample FIRST-INDEX: (x y) with x = index * INTERVAL
and y = sin(x / PERIOD) * SCALE."
  (loop for index from first-index below (+ first-index count)
        for x = (* index interval)
        collect (list x (* scale (sin (/ x period))))))

(defparameter *bar-data*
  '((0 0.4) (10 2.9) (20 13.5) (30 41.1) (40 80.1) (50 100.0) (60 80.1) (70 41.1) (80 13.5)
    (90 2.9) (100 0.4)))

(defun centered-title (text)
  (line (cyan (bold text)) :alignment :center))

(defun ruler (&rest labels)
  "Axis labels: the first and last in bold."
  (loop for label in labels
        for i from 0
        collect (if (member i (list 0 (1- (length labels)))) (bold label) label)))

(define-app charts
    ((tick 0)
     (paused nil))
  (:minimum-size 40 12)
  (:subscriptions (state)
    (unless paused (list (list 0.25d0 :tick))))
  (:update (state message)
    (if (eq message :tick)
        (incf tick)
        (key-case message
          (#\q :quit)
          (#\space (setf paused (not paused))))))
  (:view (state frame)
    (let ((low tick)
          (high (+ tick 20)))
      (with-layout (:vertical (:fill 1) (:fill 1) :in frame) (top bottom)
        (with-layout (:horizontal (:fill 1) 29 :in top) (animated bar-chart)
          (render-widget
           frame
           (make-chart
            (list (make-dataset :name "data2" :marker :dot :style (style :fg :cyan)
                                :data (signal-points (* 5 tick) 200 0.2d0 3 18))
                  (make-dataset :name "data3" :marker :braille :style (style :fg :yellow)
                                :data (signal-points (* 10 tick) 200 0.1d0 2 10)))
            :block (bordered-block :titles (list (if paused "Animated (paused)" "Animated")))
            :x-axis (make-axis :title "X Axis" :style (style :fg :gray)
                               :bounds (list low high)
                               :labels (ruler (format nil "~D" low)
                                              (format nil "~D" (+ low 10))
                                              (format nil "~D" high)))
            :y-axis (make-axis :title "Y Axis" :style (style :fg :gray)
                               :bounds '(-20 20) :labels (ruler "-20" "0" "20")))
           animated)
          (render-widget
           frame
           (make-chart
            (list (make-dataset :marker :half-block :style (style :fg :blue) :graph-type :bar
                                :data *bar-data*))
            :block (bordered-block :titles (list (centered-title "Bar chart")))
            :x-axis (make-axis :style (style :fg :gray) :bounds '(0 100)
                               :labels (ruler "0" "50" "100.0"))
            :y-axis (make-axis :style (style :fg :gray) :bounds '(0 100)
                               :labels (ruler "0" "50" "100.0"))
            :hidden-legend-constraints (list (constraint-ratio 1 2) (constraint-ratio 1 2)))
           bar-chart))
        (render-widget
         frame
         (make-chart
          (list (make-dataset :name (italic "Line from only 2 points") :marker :braille
                              :style (style :fg :yellow) :graph-type :line
                              :data '((1 1) (4 4))))
          :block (bordered-block :titles (list (centered-title "Line chart")))
          :x-axis (make-axis :title "X Axis" :style (style :fg :gray) :bounds '(0 5)
                             :labels (ruler "0" "2.5" "5.0"))
          :y-axis (make-axis :title "Y Axis" :style (style :fg :gray) :bounds '(0 5)
                             :labels (ruler "0" "2.5" "5.0"))
          :legend-position :top-left
          :hidden-legend-constraints (list (constraint-ratio 1 2) (constraint-ratio 1 2)))
         bottom)))))

(defun main ()
  "Run the chart example on the terminal."
  (tuilisp-app:run-app 'charts))
