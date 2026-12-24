;;;; examples/dashboard.lisp
;;;;
;;;; A service dashboard that puts several widgets on one screen: tabs, gauges, a sparkline, a
;;;; chart, a bar chart and a table. The numbers are made up, and are functions of a tick counter,
;;;; so a given tick always draws the same screen (the picture at the top of the README is tick 42).
;;;; Left/right or Tab switch tabs, up/down select a service, space pauses, q quits.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-app")' --load examples/dashboard.lisp \
;;;;        --eval '(tuilisp-dashboard:main)' --eval '(quit)'

(defpackage #:tuilisp-dashboard
  (:use #:cl #:tuilisp)
  (:export #:main #:dashboard #:make-dashboard))

(in-package #:tuilisp-dashboard)

(defparameter *tabs* '("Overview" "Services" "Traffic"))

(defparameter *services*
  '(("api-gateway" "eu-west" :up 12)
    ("auth" "eu-west" :up 8)
    ("billing" "us-east" :degraded 143)
    ("search" "us-east" :up 31)
    ("mailer" "ap-south" :down 0)
    ("metrics" "ap-south" :up 19)))

(defun wave (tick index &key (base 50) (amplitude 30) (period 9))
  "A value that moves smoothly with TICK + INDEX, the same every time."
  (let ((x (/ (+ tick index) (float period 1d0))))
    (round (+ base (* amplitude (sin x)) (* 0.4d0 amplitude (sin (* 2.7d0 x)))))))

(defun panel (title &optional (color :dark-gray))
  (make-block :borders :all :border-type :rounded :border-style (style :fg color)
              :titles (list (line (span (format nil " ~A " title)
                                        (style :fg :white :add-modifier :bold))))))

(defun render-gauges (frame area tick)
  (with-layout (:horizontal (:fill 1) (:fill 1) (:fill 1) :in area) (cpu memory disk)
    (loop for (title color value target)
            in (list (list "CPU" :green (wave tick 0 :base 58 :amplitude 24) cpu)
                     (list "Memory" :magenta (wave tick 40 :base 71 :amplitude 12) memory)
                     (list "Disk" :yellow (wave tick 90 :base 38 :amplitude 5) disk))
          do (render-widget frame (make-gauge :block (panel title color)
                                              :gauge-style (style :fg color :bg :black)
                                              :percent (max 0 (min 100 value))
                                              :use-unicode t)
                            target))))

(defun render-requests (frame area tick)
  (render-widget frame
                 (make-sparkline :block (panel "Requests per second" :cyan)
                                 :style (style :fg :cyan)
                                 :data (loop for i below 200
                                             collect (max 1 (wave tick i :base 40 :amplitude 26
                                                                         :period 4))))
                 area))

(defun latency-points (tick offset base amplitude)
  (loop for i from 0 to 120
        for x = (* i 0.5d0)
        collect (list x (+ base (* amplitude (sin (/ (+ x tick offset) 6d0)))
                           (* 0.35d0 amplitude (sin (/ (+ x (* 2 tick)) 2.3d0)))))))

(defun render-latency (frame area tick)
  (render-widget
   frame
   (make-chart
    (list (make-dataset :name "p99" :marker :braille :graph-type :line
                        :style (style :fg :light-magenta)
                        :data (latency-points tick 0 130 34))
          (make-dataset :name "p50" :marker :braille :graph-type :line
                        :style (style :fg :light-green)
                        :data (latency-points tick 20 55 16)))
    :block (panel "Latency (ms)" :blue)
    :x-axis (make-axis :style (style :fg :dark-gray) :bounds '(0 60)
                       :labels '("-60s" "-30s" "now"))
    :y-axis (make-axis :style (style :fg :dark-gray) :bounds '(0 200)
                       :labels '("0" "100" "200")))
   area))

(defun render-errors (frame area tick)
  (render-widget frame
                 (make-bar-chart
                  :block (panel "Errors by day" :red)
                  :bar-width 3 :bar-gap 1
                  :bar-style (style :fg :light-red)
                  :value-style (style :fg :black :bg :light-red :add-modifier :bold)
                  :data (list (make-bar-group
                               (loop for day in '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")
                                     for i from 0 by 11
                                     collect (list day (max 1 (wave tick i :base 14 :amplitude 9
                                                                           :period 5)))))))
                 area))

(defun service-row (service)
  (destructuring-bind (name region status latency) service
    (multiple-value-bind (text color)
        (ecase status
          (:up (values "● up" :light-green))
          (:degraded (values "● degraded" :light-yellow))
          (:down (values "● down" :light-red)))
      (make-table-row (list name region
                            (line (span text (style :fg color)))
                            (if (eq status :down) "-" (format nil "~D ms" latency)))))))

(defun render-services (frame area table-state)
  (render-stateful-widget
   frame
   (make-table (mapcar #'service-row *services*)
               (list (constraint-fill 2) (constraint-fill 1) 12 8)
               :header (make-table-row '("Service" "Region" "Status" "Latency")
                                       :style (style :fg :cyan :add-modifier :bold))
               :block (panel "Services")
               :row-highlight-style (style :bg (rgb 49 56 72) :add-modifier :bold)
               :highlight-symbol "▌ ")
   area table-state))

(define-app dashboard
    ((tab 0)
     (tick 42)
     (paused nil)
     (table-state (make-table-state :selected 2)))
  (:minimum-size 80 24)
  (:subscriptions (state)
    (unless paused (list (list 0.5 :tick))))
  (:update (state message)
    (if (eq message :tick)
        (incf tick)
        (key-case message
          ((#\q :escape) :quit)
          (#\space (setf paused (not paused)))
          ((:right #\l :tab) (setf tab (mod (1+ tab) (length *tabs*))))
          ((:left #\h) (setf tab (mod (1- tab) (length *tabs*))))
          ((:down #\j) (table-state-select-next table-state))
          ((:up #\k) (table-state-select-previous table-state)))))
  (:view (state frame)
    (with-layout (:vertical 3 (:fill 1) 1 :in frame) (header body footer)
      (render-widget frame (make-tabs *tabs* :selected tab
                                             :highlight-style (style :fg :black :bg :light-cyan
                                                                     :add-modifier :bold)
                                             :block (panel "TUILISP dashboard" :cyan))
                     header)
      (ecase tab
        (0 (with-layout (:vertical 3 5 (:fill 1) 9 :in body) (gauges requests middle services)
             (render-gauges frame gauges tick)
             (render-requests frame requests tick)
             (with-layout (:horizontal (:fill 1) 31 :in middle) (latency errors)
               (render-latency frame latency tick)
               (render-errors frame errors tick))
             (render-services frame services table-state)))
        (1 (render-services frame body table-state))
        (2 (with-layout (:vertical 5 (:fill 1) :in body) (requests latency)
             (render-requests frame requests tick)
             (render-latency frame latency tick))))
      (render-widget frame (line (span " left/right tab   up/down select   space pause   q quit"
                                       (style :fg :dark-gray)))
                     footer))))

(defun main ()
  "Run the dashboard on the terminal."
  (tuilisp-app:run-app 'dashboard))
