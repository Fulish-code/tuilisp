;;;; examples/data-widgets.lisp
;;;;
;;;; A tabbed tour of the data widgets: a list with a scrollbar, a table with a selected row, two
;;;; gauges, a sparkline and a bar chart. Left/right or Tab switch tabs, up/down move the selection
;;;; (or change the ratio of the gauges, +/- do too), q or Ctrl+C quits.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-ansi")' --load examples/data-widgets.lisp --eval '(quit)'

(defpackage #:tuilisp-data-widgets
  (:use #:cl #:tuilisp)
  (:import-from #:tuilisp-ansi #:with-ansi-terminal)
  (:export #:main))

(in-package #:tuilisp-data-widgets)

(defparameter *tab-titles* '("List" "Table" "Gauges" "Charts"))

(defparameter *item-count* 200)

(defstruct app
  (tab 0)
  (list-state (make-list-state :selected 0))
  (scrollbar-state (make-scrollbar-state *item-count*))
  (table-state (make-table-state :selected 0))
  (percent 40)
  (quit nil))

(defun item-label (index)
  (format nil "Item number ~D" index))

(defun host-rows ()
  (loop for i below 60
        collect (list (format nil "~D" i) (format nil "host-~2,'0D" i)
                      (if (zerop (mod i 3)) "down" "up") (format nil "~D ms" (* 7 (mod i 11))))))

(defun sample-data (percent)
  (loop for i below 120
        collect (when (/= 7 (mod i 13))
                  (+ 1 (mod (* (+ i percent) 37) 23)))))

(defun render-list-tab (app area buffer)
  (let ((state (app-list-state app)))
    (render-stateful (make-list-widget (loop for i below *item-count* collect (item-label i))
                                       :block (bordered-block :titles '("Items"))
                                       :highlight-style (style :fg :black :bg :cyan)
                                       :highlight-symbol ">> ")
                     area buffer state)
    (setf (scrollbar-state-position (app-scrollbar-state app)) (or (list-state-selected state) 0))
    (render-stateful (make-scrollbar :vertical-right) (block-inner (bordered-block) area) buffer
                     (app-scrollbar-state app))))

(defun render-table-tab (app area buffer)
  (render-stateful (make-table (host-rows) (list 4 12 6 (constraint-fill 1))
                               :header (make-table-row '("Id" "Host" "State" "Latency")
                                                       :style (style :add-modifier :bold))
                               :block (bordered-block :titles '("Hosts"))
                               :row-highlight-style (style :fg :black :bg :yellow)
                               :highlight-symbol "> ")
                   area buffer (app-table-state app)))

(defun render-gauges-tab (app area buffer)
  (destructuring-bind (top bottom)
      (split (layout-vertical (list 3 3) :margin 1) area)
    (render (make-gauge :percent (app-percent app) :use-unicode t
                        :block (bordered-block :titles '("Gauge"))
                        :gauge-style (style :fg :green :bg :black))
            top buffer)
    (render (make-line-gauge :ratio (/ (app-percent app) 100)
                             :block (bordered-block :titles '("Line gauge"))
                             :filled-style (style :fg :magenta))
            bottom buffer)))

(defun render-charts-tab (app area buffer)
  (destructuring-bind (top bottom)
      (split (layout-vertical (list 4 (constraint-fill 1))) area)
    (render (make-sparkline :data (sample-data (app-percent app))
                            :block (bordered-block :titles '("Sparkline (gaps are absent values)"))
                            :style (style :fg :yellow)
                            :absent-value-symbol "."
                            :absent-value-style (style :fg :red))
            top buffer)
    (render (make-bar-chart :block (bordered-block :titles '("Bar chart"))
                            :data (list (make-bar-group (list '("Mon" 4) '("Tue" 9) '("Wed" 6)
                                                              '("Thu" 12) '("Fri" 3))
                                                        :label "Week 1")
                                        (make-bar-group (list '("Mon" 7) '("Tue" 2) '("Wed" 10)
                                                              (list "Thu" (app-percent app))
                                                              '("Fri" 8))
                                                        :label "Week 2"))
                            :bar-width 5 :bar-gap 1 :group-gap 3
                            :bar-style (style :fg :cyan) :value-style (style :fg :black :bg :cyan))
            bottom buffer)))

(defun render-app (frame app)
  (let ((buffer (frame-buffer frame)))
    (destructuring-bind (tabs body footer)
        (split (layout-vertical (list 3 (constraint-fill 1) 1)) (frame-area frame))
      (render (make-tabs *tab-titles* :selected (app-tab app)
                                      :block (bordered-block :titles '("Data widgets")))
              tabs buffer)
      (ecase (app-tab app)
        (0 (render-list-tab app body buffer))
        (1 (render-table-tab app body buffer))
        (2 (render-gauges-tab app body buffer))
        (3 (render-charts-tab app body buffer)))
      (buffer-set-string buffer (rect-x footer) (rect-y footer)
                         "left/right tab  up/down select or change  q quit" (style :fg :dark-gray)))))

(defun move-selection (app delta)
  (flet ((move (select-next select-previous state)
           (if (plusp delta) (funcall select-next state) (funcall select-previous state))))
    (ecase (app-tab app)
      (0 (move #'list-state-select-next #'list-state-select-previous (app-list-state app)))
      (1 (move #'table-state-select-next #'table-state-select-previous (app-table-state app)))
      ((2 3) (setf (app-percent app) (max 0 (min 100 (+ (app-percent app) (* 5 delta)))))))))

(defun handle-key (app event)
  (let ((code (key-event-code event))
        (control (has-key-modifier-p (key-event-modifiers event) :control)))
    (cond ((and control (eql code #\c)) (setf (app-quit app) t))
          (control nil)
          ((member code '(:right :tab))
           (setf (app-tab app) (mod (1+ (app-tab app)) (length *tab-titles*))))
          ((eql code :left)
           (setf (app-tab app) (mod (1- (app-tab app)) (length *tab-titles*))))
          ((member code '(:down #\+ #\=)) (move-selection app 1))
          ((member code '(:up #\-)) (move-selection app -1))
          ((eql code #\q) (setf (app-quit app) t)))))

(defun run (terminal events)
  (let ((app (make-app)))
    (handler-case
        (loop until (app-quit app)
              do (draw terminal (lambda (frame) (render-app frame app)))
                 (let ((event (read-event events)))
                   (when (and (typep event 'key-event)
                              (not (eq (key-event-kind event) :release)))
                     (handle-key app event))))
      (event-source-closed () nil))))

(defun main ()
  (with-ansi-terminal (terminal :events events)
    (run terminal events)))
