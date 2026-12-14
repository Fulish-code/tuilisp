;;;; examples/graphics.lisp
;;;;
;;;; The graphics widgets together: an animated sine wave on a chart, the world map on a canvas
;;;; with a marker that travels around the equator, and a calendar. Left/right change the month
;;;; of the calendar, space pauses the animation, m changes the marker of the map, q or Ctrl+C
;;;; quits.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-ansi")' --load examples/graphics.lisp --eval '(quit)'

(defpackage #:tuilisp-graphics
  (:use #:cl #:tuilisp)
  (:import-from #:tuilisp-ansi #:with-ansi-terminal)
  (:export #:main))

(in-package #:tuilisp-graphics)

(defparameter *markers* '(:braille :half-block :dot :block))

(defstruct app
  (frame 0)
  (paused nil)
  (marker 0)
  (month (date-with-day (date-today) 1))
  (quit nil))

(defun sine-points (phase)
  "Points of a sine wave and of a wave that is a third of its size, moved by PHASE."
  (loop for i from 0 to 200
        for x = (* i 0.05d0)
        collect (list x (sin (+ x phase)))))

(defun render-chart-panel (app area buffer)
  (let ((phase (* 0.1d0 (app-frame app))))
    (render (make-chart
             (list (make-dataset :name "sin(x + t)" :data (sine-points phase)
                                 :marker :braille :graph-type :line
                                 :style (style :fg :cyan))
                   (make-dataset :name "points" :marker :dot :graph-type :scatter
                                 :data (loop for i from 0 to 20
                                             for x = (* i 0.5d0)
                                             collect (list x (* 0.5d0 (cos (+ x phase)))))
                                 :style (style :fg :yellow))
                   (make-dataset :name "bars" :marker :block :graph-type :bar
                                 :data (loop for i from 0 to 10
                                             collect (list i (* 0.3d0 (sin (+ i phase)))))
                                 :style (style :fg :dark-gray)))
             :block (bordered-block :titles '("Chart"))
             :x-axis (make-axis :title "x" :bounds '(0 10)
                                :labels '("0" "2.5" "5" "7.5" "10")
                                :style (style :fg :gray))
             :y-axis (make-axis :title "y" :bounds '(-1.2 1.2)
                                :labels '("-1" "0" "1")
                                :style (style :fg :gray)))
            area buffer)))

(defun render-map-panel (app area buffer)
  (let ((longitude (- (mod (* 3 (app-frame app)) 360) 180)))
    (render (make-canvas :block (bordered-block :titles '("World map"))
                         :marker (nth (app-marker app) *markers*)
                         :x-bounds '(-180 180) :y-bounds '(-90 90)
                         :paint (lambda (context)
                                  (canvas-context-draw
                                   context (make-world-map :resolution :high :color :green))
                                  (canvas-context-layer context)
                                  (canvas-context-draw
                                   context (make-circle longitude 0 8 :color :red))
                                  (canvas-context-print context longitude 0
                                                        (span "*" (style :fg :yellow)))
                                  (canvas-context-print context -175 -85
                                                        (span (string-downcase
                                                               (symbol-name
                                                                (nth (app-marker app) *markers*)))
                                                              (style :fg :dark-gray)))))
            area buffer)))

(defun render-calendar-panel (app area buffer)
  (let* ((month (app-month app))
         (today (date-today))
         (calendar (make-monthly month
                                 :events (lambda (date)
                                           (cond ((date= date today)
                                                  (style :fg :black :bg :yellow))
                                                 ((member (date-weekday date) '(0 6))
                                                  (style :fg :light-red))))
                                 :show-month-header (style :add-modifier :bold :fg :cyan)
                                 :show-weekdays-header (style :fg :blue)
                                 :show-surrounding (style :fg :dark-gray)
                                 :block (bordered-block :titles '("Calendar"))))
         (target (rect-centered-horizontally
                  (rect (rect-x area) (rect-y area) (rect-width area)
                        (min (rect-height area) (monthly-height calendar)))
                  (monthly-width calendar))))
    (render calendar target buffer)))

(defun render-app (frame app)
  (let ((buffer (frame-buffer frame)))
    (destructuring-bind (body footer) (split (layout-vertical (list (constraint-fill 1) 1))
                                             (frame-area frame))
      (destructuring-bind (top bottom) (split (layout-vertical (list (constraint-percentage 50)
                                                                     (constraint-fill 1)))
                                              body)
        (destructuring-bind (chart calendar) (split (layout-horizontal
                                                     (list (constraint-fill 1) 27))
                                                    top)
          (render-chart-panel app chart buffer)
          (render-calendar-panel app calendar buffer))
        (render-map-panel app bottom buffer))
      (buffer-set-string buffer (rect-x footer) (rect-y footer)
                         "left/right month  space pause  m marker  q quit"
                         (style :fg :dark-gray)))))

(defun change-month (app delta)
  (setf (app-month app) (date-add-days (app-month app) (if (plusp delta) 31 -1))
        (app-month app) (date-with-day (app-month app) 1)))

(defun handle-key (app event)
  (let ((code (key-event-code event))
        (control (has-key-modifier-p (key-event-modifiers event) :control)))
    (cond ((and control (eql code #\c)) (setf (app-quit app) t))
          (control nil)
          ((eql code :right) (change-month app 1))
          ((eql code :left) (change-month app -1))
          ((eql code #\Space) (setf (app-paused app) (not (app-paused app))))
          ((eql code #\m) (setf (app-marker app) (mod (1+ (app-marker app)) (length *markers*))))
          ((eql code #\q) (setf (app-quit app) t)))))

(defun run (terminal events)
  (let ((app (make-app)))
    (handler-case
        (loop until (app-quit app)
              do (draw terminal (lambda (frame) (render-app frame app)))
                 ;; wait a twentieth of a second for a key, then draw the next frame
                 (let ((event (poll-event events 0.05)))
                   (when (and (typep event 'key-event) (not (eq (key-event-kind event) :release)))
                     (handle-key app event)))
                 (unless (app-paused app)
                   (incf (app-frame app))))
      (event-source-closed () nil))))

(defun main ()
  (with-ansi-terminal (terminal :events events)
    (run terminal events)))
