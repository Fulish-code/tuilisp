;;;; examples/gallery/gauges.lisp
;;;;
;;;; Port of Ratatui's examples/apps/gauge: four gauges with a title each (a percentage, a ratio
;;;; with a custom label, and the same ratio drawn without and with partial Unicode blocks). Enter
;;;; or space starts the progress, r resets it, q or Escape quits.
;;;;
;;;; What differs: Ratatui advances the first two gauges by one terminal column per frame, which
;;;; needs the terminal width in the update function. An application here is driven by messages,
;;;; so the progress advances by a fixed step on every :TICK that a subscription sends (and only
;;;; while it runs), and the view stays a function of the state. The gauges are written with
;;;; WITH-STYLES and TITLED, a function that makes the block.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-app")' --load examples/gallery/gauges.lisp \
;;;;        --eval '(tuilisp-gallery-gauges:main)' --eval '(quit)'

(defpackage #:tuilisp-gallery-gauges
  (:use #:cl #:tuilisp)
  (:export #:main #:gauges))

(in-package #:tuilisp-gallery-gauges)

(defun titled (title)
  "A block with TITLE in the middle and a blank line above and below, as the example has."
  (make-block :titles (list (line title :alignment :center))
              :padding (padding-vertical 1)))

(define-app gauges
    ((running nil)
     (percent 0)       ; the first two gauges, from 0 to 100
     (slow 400))     ; the last two, in tenths of a percent from 400 to 1000
  (:minimum-size 30 12)
  (:subscriptions (state)
    (when running (list (list 0.05 :tick))))
  (:update (state message)
    (if (eq message :tick)
        (setf percent (min 100 (+ percent 2))
              slow (min 1000 (+ slow 5)))
        (key-case message
          ((#\q :escape) :quit)
          ((:enter #\space) (setf running t))
          (#\r (setf running nil percent 0 slow 400)))))
  (:view (state frame)
    (with-styles ((label :bold :italic (tailwind :slate 200)))
      (with-layout (:vertical 2 (:min 0) 1 :in frame) (header body footer)
        (render-widget frame (paragraph "TUILISP Gauge Example" :alignment :center
                                        :style (compose-style :bold (tailwind :slate 200)))
                       header)
        (render-widget frame (paragraph (if running "Running, r resets, q quits"
                                            "Press ENTER to start")
                                        :alignment :center
                                        :style (compose-style :bold (tailwind :slate 200)))
                       footer)
        (with-layout (:vertical (:ratio 1 4) (:ratio 1 4) (:ratio 1 4) (:ratio 1 4) :in body)
            (one two three four)
          (render-widget frame (make-gauge :block (titled "Gauge with percentage")
                                           :gauge-style (tailwind :red 800) :percent percent)
                         one)
          (render-widget frame (make-gauge :block (titled "Gauge with ratio and custom label")
                                           :gauge-style (tailwind :green 800)
                                           :ratio (/ percent 100)
                                           :label (span (format nil "~,1F/100" percent) label))
                         two)
          (render-widget frame (make-gauge :block (titled "Gauge with ratio (no unicode)")
                                           :gauge-style (tailwind :blue 800) :ratio (/ slow 1000)
                                           :label (format nil "~,1F%" (/ slow 10)))
                         three)
          (render-widget frame (make-gauge :block (titled "Gauge with ratio (unicode)")
                                           :gauge-style (tailwind :orange 800) :ratio (/ slow 1000)
                                           :label (format nil "~,1F%" (/ slow 10))
                                           :use-unicode t)
                         four))))))

(defun main ()
  "Run the gauges example on the terminal."
  (tuilisp-app:run-app 'gauges))
