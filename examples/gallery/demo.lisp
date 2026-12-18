;;;; examples/gallery/demo.lisp
;;;;
;;;; Port of Ratatui's examples/apps/demo, the classic three-tab tour: a tab of gauges, a
;;;; sparkline, a list of events, a bar chart and a text; a tab with a table of servers beside a
;;;; world map; and a tab with the table of colors. Left/right (h/l) or Tab switch tabs, up/down
;;;; move through the list of tasks, t toggles the enhanced graphics (Unicode blocks, braille and
;;;; thick lines), q quits.
;;;;
;;;; What differs: the original feeds its sparkline and bar chart with random signals on every
;;;; tick. The signals here are functions of the tick number, so the screen is reproducible, and
;;;; the tick is a message sent by a subscription. The charts of the first tab (the list of
;;;; events, the bar chart, the two charts of sines) are cut to the list, the bar chart and the
;;;; text, which fit a 80x24 terminal.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-app")' --load examples/gallery/demo.lisp \
;;;;        --eval '(tuilisp-gallery-demo:main)' --eval '(quit)'

(defpackage #:tuilisp-gallery-demo
  (:use #:cl #:tuilisp)
  (:export #:main #:demo))

(in-package #:tuilisp-gallery-demo)

(defparameter *tab-titles* '("Tab0" "Tab1" "Tab2"))

(defparameter *tasks* (loop for i from 1 to 24 collect (format nil "Item~D" i)))

(defparameter *logs*
  '(("Event1" "INFO") ("Event2" "INFO") ("Event3" "CRITICAL") ("Event4" "ERROR") ("Event5" "INFO")
    ("Event6" "WARNING") ("Event7" "INFO") ("Event8" "ERROR") ("Event9" "INFO") ("Event10" "INFO")))

(defparameter *events*
  '(("B1" 9) ("B2" 12) ("B3" 5) ("B4" 8) ("B5" 2) ("B6" 4) ("B7" 5) ("B8" 9) ("B9" 14)
    ("B10" 15) ("B11" 1) ("B12" 0)))

(defparameter *servers*
  '(("NorthAmerica-1" "New York City" "Up" 40.71 -74.0)
    ("Europe-1" "Paris" "Failure" 48.85 2.35)
    ("SouthAmerica-1" "Sao Paulo" "Up" -23.54 -46.62)
    ("Asia-1" "Singapore" "Up" 1.35 103.86)))

(defparameter *colors*
  '(:reset :black :red :green :yellow :blue :magenta :cyan :gray :dark-gray :light-red
    :light-green :light-yellow :light-blue :light-magenta :light-cyan :white))

(define-style heading :yellow)
(define-style up-style :green)
(define-style failure-style :red :crossed-out)

(defun sparkline-points (tick)
  "Sixty values that move with TICK, made without random numbers."
  (loop for i below 60
        collect (mod (* 7 (+ i tick) (1+ (mod (+ i tick) 5))) 11)))

(defun titled (title) (bordered-block :titles (list title)))

(defun render-gauges (frame area tick fancy)
  (let ((progress (/ (mod tick 100) 100)))
    (render-widget frame (titled "Graphs") area)
    (with-layout (:vertical 2 3 2 :in area :margin 1) (gauge sparkline line-gauge)
      (render-widget frame (make-gauge :block (make-block :titles '("Gauge:"))
                                       :gauge-style (compose-style :magenta :on :black :italic :bold)
                                       :use-unicode fancy
                                       :label (format nil "~,2F%" (* 100 progress))
                                       :ratio progress)
                     gauge)
      (render-widget frame (make-sparkline :block (make-block :titles '("Sparkline:"))
                                           :style (style :fg :green)
                                           :data (sparkline-points tick)
                                           :bar-set (if fancy +bar-nine-levels+ +bar-three-levels+))
                     sparkline)
      (let ((symbol (if fancy
                        (line-set-horizontal +line-thick+)
                        (line-set-horizontal +line-normal+))))
        (render-widget frame (make-line-gauge :block (make-block :titles '("LineGauge:"))
                                              :filled-style (style :fg :magenta)
                                              :filled-symbol symbol :unfilled-symbol symbol
                                              :ratio progress)
                       line-gauge)))))

(defun log-item (entry)
  (destructuring-bind (event level) entry
    (make-list-item (line (list (span (format nil "~8A" level)
                                      (style :fg (cond ((string= level "ERROR") :red)
                                                       ((string= level "CRITICAL") :magenta)
                                                       ((string= level "WARNING") :yellow)
                                                       (t :blue))))
                                (span event))))))

(defun render-charts (frame area task-state tick)
  (with-layout (:horizontal (:percentage 50) (:percentage 50) :in area) (left right)
    (render-stateful-widget frame
                            (make-list-widget (mapcar #'make-list-item *tasks*)
                                              :block (titled "List") :highlight-symbol "> "
                                              :highlight-style (style :add-modifier :bold))
                            left task-state)
    (with-layout (:vertical (:percentage 50) (:percentage 50) :in right) (logs chart)
      (render-widget frame (make-list-widget (mapcar #'log-item *logs*)
                                             :block (titled "Events"))
                     logs)
      (render-widget frame
                     (make-bar-chart :block (titled "Bar chart") :bar-width 3 :bar-gap 1
                                     :bar-style (style :fg :green)
                                     :value-style (style :fg :black :bg :green)
                                     :data (list (make-bar-group
                                                  (loop for (label value) in *events*
                                                        collect (list label (+ value (mod tick 3)))))))
                     chart))))

(defun render-text (frame area)
  (render-widget frame
                 (paragraph (list "This is a paragraph with several lines. You can change the color."
                                  (line (list (span "Use ")
                                              (styled "colors, " :red)
                                              (styled "different" :green :bold)
                                              (span " styles, ")
                                              (styled "and so on" :on :blue)))
                                  "Wrapped and scrolled by the paragraph widget.")
                            :wrap :trim
                            :block (bordered-block :titles (list (styled "Footer" :magenta :italic))))
                 area))

(defun render-first-tab (frame area task-state tick fancy)
  (with-layout (:vertical 9 (:min 8) 5 :in area) (gauges charts text)
    (render-gauges frame gauges tick fancy)
    (render-charts frame charts task-state tick)
    (render-text frame text)))

(defun render-second-tab (frame area fancy)
  (with-layout (:horizontal (:percentage 30) (:percentage 70) :in area) (table-area map-area)
    (render-widget
     frame
     (make-table (loop for (name location status) in *servers*
                       collect (make-table-row (list name location status)
                                               :style (if (string= status "Up") up-style failure-style)))
                 '(15 15 10)
                 :header (make-table-row '("Server" "Location" "Status")
                                         :style heading :bottom-margin 1)
                 :block (titled "Servers"))
     table-area)
    (render-widget
     frame
     (make-canvas
      :block (titled "World") :marker (if fancy :braille :dot)
      :x-bounds '(-180 180) :y-bounds '(-90 90)
      :paint (lambda (context)
               (canvas-context-draw context (make-world-map :resolution :high :color :white))
               (canvas-context-layer context)
               (canvas-context-draw context (make-rectangle 0 30 10 10 :color :yellow))
               (destructuring-bind (&optional name location status latitude longitude)
                   (third *servers*)
                 (declare (ignore name location status))
                 (canvas-context-draw context (make-circle longitude latitude 10 :color :green)))
               (loop for (first . others) on *servers*
                     do (loop for other in others
                              do (canvas-context-draw
                                  context (make-canvas-line (fifth first) (fourth first)
                                                            (fifth other) (fourth other)
                                                            :color :yellow))))
               (loop for (nil nil status latitude longitude) in *servers*
                     do (canvas-context-print context longitude latitude
                                              (span "X" (style :fg (if (string= status "Up")
                                                                       :green :red)))))))
     map-area)))

(defun render-third-tab (frame area)
  (with-layout (:horizontal (:ratio 1 2) (:ratio 1 2) :in area) (table-area _)
    (render-widget
     frame
     (make-table (loop for color in *colors*
                       collect (list (format nil "~A: " (substitute #\Space #\- (string-capitalize color)))
                                     (span "Foreground" (style :fg color))
                                     (span "Background" (style :bg color))))
                 (list (constraint-ratio 1 3) (constraint-ratio 1 3) (constraint-ratio 1 3))
                 :block (titled "Colors"))
     table-area)))

(define-app demo
    ((tab 0)
     (tick 0)
     (fancy t)
     (task-state (make-list-state :selected 0)))
  (:minimum-size 60 20)
  (:subscriptions (state) (list (list 0.25 :tick)))
  (:update (state message)
    (if (eq message :tick)
        (incf tick)
        (key-case message
          (#\q :quit)
          ((:right #\l :tab) (setf tab (mod (1+ tab) 3)))
          ((:left #\h) (setf tab (mod (1- tab) 3)))
          ((:down #\j) (list-state-select-next task-state))
          ((:up #\k) (list-state-select-previous task-state))
          (#\t (setf fancy (not fancy))))))
  (:view (state frame)
    (with-layout (:vertical 3 (:min 0) :in frame) (header body)
      (render-widget frame (make-tabs *tab-titles* :selected tab
                                                   :highlight-style (style :fg :yellow)
                                                   :block (titled "TUILISP Demo"))
                     header)
      (ecase tab
        (0 (render-first-tab frame body task-state tick fancy))
        (1 (render-second-tab frame body fancy))
        (2 (render-third-tab frame body))))))

(defun main ()
  "Run the demo on the terminal."
  (tuilisp-app:run-app 'demo))
