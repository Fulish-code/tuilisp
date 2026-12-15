;;;; examples/data-widgets-idiomatic.lisp
;;;;
;;;; data-widgets.lisp written with the idiomatic API: DEFINE-APP, KEY-CASE, WITH-LAYOUT,
;;;; WITH-STYLES and DEFINE-WIDGET, run by tuilisp-app. Left/right or Tab switch tabs, up/down
;;;; move the selection (or change the ratio of the gauges, +/- do too), q or Ctrl+C quits.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-app")' --load examples/data-widgets-idiomatic.lisp \
;;;;        --eval '(tuilisp-data-widgets-idiomatic:main)' --eval '(quit)'

(defpackage #:tuilisp-data-widgets-idiomatic
  (:use #:cl #:tuilisp)
  (:export #:main #:data-widgets))

(in-package #:tuilisp-data-widgets-idiomatic)

(defparameter *tab-titles* '("List" "Table" "Gauges" "Charts"))
(defparameter *item-count* 200)

(define-widget hint ((text ""))
  (:render (area buffer)
    (buffer-set-string buffer (rect-x area) (rect-y area) text (compose-style :dark-gray))))

(defun titled (title) (bordered-block :titles (list title)))

(defun host-rows ()
  (loop for i below 60
        collect (list (format nil "~D" i) (format nil "host-~2,'0D" i)
                      (if (zerop (mod i 3)) "down" "up") (format nil "~D ms" (* 7 (mod i 11))))))

(defun sample-data (percent)
  (loop for i below 120
        collect (when (/= 7 (mod i 13)) (+ 1 (mod (* (+ i percent) 37) 23)))))

(define-app data-widgets
    ((tab 0)
     (list-state (make-list-state :selected 0))
     (scrollbar-state (make-scrollbar-state *item-count*))
     (table-state (make-table-state :selected 0))
     (percent 40))
  (:update (state message)
    (flet ((move (delta)
             (case tab
               (0 (if (plusp delta)
                      (list-state-select-next list-state)
                      (list-state-select-previous list-state)))
               (1 (if (plusp delta)
                      (table-state-select-next table-state)
                      (table-state-select-previous table-state)))
               (t (setf percent (max 0 (min 100 (+ percent (* 5 delta)))))))))
      (key-case message
        (#\q :quit)
        ((:right :tab) (setf tab (mod (1+ tab) 4)))
        (:left (setf tab (mod (1- tab) 4)))
        ((:down #\+ #\=) (move 1))
        ((:up #\-) (move -1)))))
  (:view (state frame)
    (with-styles ((selected :black :on :cyan) (bold :bold) (cyan :cyan) (yellow :yellow))
      (with-layout (:vertical 3 (:fill 1) 1 :in frame) (tabs body footer)
        (render-widget frame (make-tabs *tab-titles* :selected tab :block (titled "Data widgets"))
                       tabs)
        (render-widget frame (make-hint :text "left/right tab  up/down select or change  q quit")
                       footer)
        (ecase tab
          (0 (render-stateful-widget
              frame
              (make-list-widget (loop for i below *item-count*
                                      collect (format nil "Item number ~D" i))
                                :block (titled "Items") :highlight-style selected
                                :highlight-symbol ">> ")
              body list-state)
             (setf (scrollbar-state-position scrollbar-state)
                   (or (list-state-selected list-state) 0))
             (render-stateful-widget frame (make-scrollbar :vertical-right)
                                     (block-inner (bordered-block) body) scrollbar-state))
          (1 (render-stateful-widget
              frame
              (make-table (host-rows) (list 4 12 6 (constraint-fill 1))
                          :header (make-table-row '("Id" "Host" "State" "Latency") :style bold)
                          :block (titled "Hosts") :highlight-symbol "> "
                          :row-highlight-style (compose-style :black :on :yellow))
              body table-state))
          (2 (with-layout (:vertical 3 3 :in body :margin 1) (top bottom)
               (render-widget frame (make-gauge :percent percent :use-unicode t
                                                :block (titled "Gauge")
                                                :gauge-style (compose-style :green :on :black))
                              top)
               (render-widget frame (make-line-gauge :ratio (/ percent 100)
                                                     :block (titled "Line gauge")
                                                     :filled-style (compose-style :magenta))
                              bottom)))
          (3 (with-layout (:vertical 4 (:fill 1) :in body) (top bottom)
               (render-widget frame (make-sparkline :data (sample-data percent) :style yellow
                                                    :block (titled "Sparkline (gaps: absent)")
                                                    :absent-value-symbol "."
                                                    :absent-value-style (compose-style :red))
                              top)
               (render-widget
                frame
                (make-bar-chart :block (titled "Bar chart") :bar-width 5 :bar-gap 1 :group-gap 3
                                :bar-style cyan :value-style selected
                                :data (list (make-bar-group '(("Mon" 4) ("Tue" 9) ("Wed" 6)
                                                              ("Thu" 12) ("Fri" 3))
                                                            :label "Week 1")
                                            (make-bar-group `(("Mon" 7) ("Tue" 2) ("Wed" 10)
                                                              ("Thu" ,percent) ("Fri" 8))
                                                            :label "Week 2")))
                bottom))))))))

(defun main ()
  "Run the tour on the terminal."
  (tuilisp-app:run-app 'data-widgets))
