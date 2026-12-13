;;;; tests/gauge.lisp
;;;;
;;;; Ported from ratatui-widgets/src/gauge.rs and ratatui/tests/widgets_gauge.rs. The tests of
;;;; the deprecated LineGauge::gauge_style and LineGauge::line_set are not ported, as the
;;;; library does not have those methods. The integration tests draw into a buffer instead of a
;;;; terminal with a test backend.

(in-package #:tuilisp/tests)

(def-suite gauge :in tuilisp)
(in-suite gauge)

(test gauge-invalid-percentage
  (signals error (make-gauge :percent 110))
  (signals error (make-gauge :percent -1)))

(test gauge-invalid-ratio
  (signals error (make-gauge :ratio 1.1))
  (signals error (make-gauge :ratio -0.5))
  (signals error (make-line-gauge :ratio 1.1))
  (signals error (make-line-gauge :ratio -0.5)))

(test gauge-ratios
  (is (= 0.43d0 (gauge-ratio (make-gauge :percent 43))))
  (is (= 0.5d0 (gauge-ratio (make-gauge :ratio 1/2))))
  (is (= 0.25d0 (gauge-ratio (gauge-with (make-gauge :percent 43) :ratio 0.25))))
  (is (= 0.5d0 (gauge-ratio (gauge-with (make-gauge :ratio 0.25) :percent 50))))
  (is (= 0.25d0 (gauge-ratio (gauge-with (make-gauge :ratio 0.25) :use-unicode t)))))

(test gauge-can-be-stylized
  (is (equalp (style :fg :black :bg :white :add-modifier :bold :sub-modifier :dim)
              (gauge-style (not-dim (bold (on-white (black (make-gauge)))))))))

(test line-gauge-can-be-stylized
  (is (equalp (style :fg :black :bg :white :add-modifier :bold :sub-modifier :dim)
              (line-gauge-style (not-dim (bold (on-white (black (make-line-gauge)))))))))

(test line-gauge-symbols
  (is (string= (u #x25B0) (line-gauge-filled-symbol (make-line-gauge :filled-symbol (u #x25B0)))))
  (is (string= (u #x25B1)
               (line-gauge-unfilled-symbol (make-line-gauge :unfilled-symbol (u #x25B1))))))

(test line-gauge-default
  (let ((gauge (make-line-gauge)))
    (is (null (line-gauge-block gauge)))
    (is (= 0d0 (line-gauge-ratio gauge)))
    (is (null (line-gauge-label gauge)))
    (is (equalp (style) (line-gauge-style gauge)))
    (is (string= (u #x2500) (line-gauge-filled-symbol gauge)))
    (is (string= (u #x2500) (line-gauge-unfilled-symbol gauge)))
    (is (equalp (style) (line-gauge-filled-style gauge)))
    (is (equalp (style) (line-gauge-unfilled-style gauge)))))

(test gauge-render-in-minimal-buffer
  (let ((buffer (buffer (rect 0 0 1 1))))
    ;; this does not fail, even if the buffer is too small to render the gauge
    (render (make-gauge :percent 50) (buffer-area buffer) buffer)
    (assert-buffer= (lines-buffer "5") buffer)))

(test line-gauge-render-in-minimal-buffer
  (let ((buffer (buffer (rect 0 0 1 1))))
    (render (make-line-gauge :ratio 0.5) (buffer-area buffer) buffer)
    (assert-buffer= (lines-buffer " ") buffer)))

(test gauge-render-in-zero-size-buffer
  (let ((buffer (buffer (rect-zero))))
    (render (make-gauge :percent 50) (buffer-area buffer) buffer)
    (render (make-line-gauge :ratio 0.5) (buffer-area buffer) buffer)
    (is (rect-empty-p (buffer-area buffer)))))

;;; ratatui/tests/widgets_gauge.rs

(defun margin-areas (area)
  "Two areas, one above the other, in AREA with a margin of 2."
  (split (layout-vertical (list (constraint-percentage 50) (constraint-percentage 50)) :margin 2)
         area))

(test widgets-gauge-renders
  (let* ((area (rect 0 0 40 10))
         (buffer (buffer area))
         (areas (margin-areas area)))
    (render (make-gauge :block (bordered-block :titles '("Percentage"))
                        :gauge-style (style :bg :blue :fg :red) :use-unicode t :percent 43)
            (first areas) buffer)
    (render (make-gauge :block (bordered-block :titles '("Ratio"))
                        :gauge-style (style :bg :blue :fg :red) :use-unicode t
                        :ratio 0.5113139343131d0)
            (second areas) buffer)
    (let ((expected (buffer-from-lines
                     (list "                                        "
                           "                                        "
                           (u "  " #x250C "Percentage" (rep #x2500 24) #x2510 "  ")
                           (u "  " #x2502 (rep #x2588 14) #x258B "43%" (rep #x20 16) #x2502 "  ")
                           (u "  " #x2514 (rep #x2500 34) #x2518 "  ")
                           (u "  " #x250C "Ratio" (rep #x2500 29) #x2510 "  ")
                           (u "  " #x2502 (rep #x2588 15) "51%" (rep #x20 16) #x2502 "  ")
                           (u "  " #x2514 (rep #x2500 34) #x2518 "  ")
                           "                                        "
                           "                                        "))))
      (buffer-set-style expected (rect 3 3 34 1) (style :fg :red :bg :blue))
      (buffer-set-style expected (rect 3 6 15 1) (style :fg :red :bg :blue))
      ;; the filled part of the gauge only covers the 5 and the 1, not the % symbol
      (buffer-set-style expected (rect 18 6 2 1) (style :fg :blue :bg :red))
      (buffer-set-style expected (rect 20 6 17 1) (style :fg :red :bg :blue))
      (assert-buffer= expected buffer))))

(test widgets-gauge-renders-no-unicode
  (let* ((area (rect 0 0 40 10))
         (buffer (buffer area))
         (areas (margin-areas area)))
    (render (make-gauge :block (bordered-block :titles '("Percentage")) :percent 43
                        :use-unicode nil)
            (first areas) buffer)
    (render (make-gauge :block (bordered-block :titles '("Ratio")) :ratio 0.2113139343131d0
                        :use-unicode nil)
            (second areas) buffer)
    (assert-buffer= (buffer-from-lines
                     (list "                                        "
                           "                                        "
                           (u "  " #x250C "Percentage" (rep #x2500 24) #x2510 "  ")
                           (u "  " #x2502 (rep #x2588 15) "43%" (rep #x20 16) #x2502 "  ")
                           (u "  " #x2514 (rep #x2500 34) #x2518 "  ")
                           (u "  " #x250C "Ratio" (rep #x2500 29) #x2510 "  ")
                           (u "  " #x2502 (rep #x2588 7) (rep #x20 8) "21%" (rep #x20 16) #x2502 "  ")
                           (u "  " #x2514 (rep #x2500 34) #x2518 "  ")
                           "                                        "
                           "                                        "))
                    buffer)))

(test widgets-gauge-applies-styles
  (let ((buffer (buffer (rect 0 0 12 5))))
    (render (make-gauge :block (bordered-block :titles (list (span "Test" (style :fg :red))))
                        :gauge-style (style :fg :blue :bg :red) :percent 43
                        :label (span "43%" (style :fg :green :add-modifier :bold)))
            (buffer-area buffer) buffer)
    (let ((expected (buffer-from-lines
                     (list (u #x250C "Test" (rep #x2500 6) #x2510)
                           (u #x2502 (rep #x2588 4) "      " #x2502)
                           (u #x2502 (rep #x2588 3) "43%    " #x2502)
                           (u #x2502 (rep #x2588 4) "      " #x2502)
                           (u #x2514 (rep #x2500 10) #x2518)))))
      ;; title
      (buffer-set-style expected (rect 1 0 4 1) (style :fg :red))
      ;; gauge area
      (buffer-set-style expected (rect 1 1 10 3) (style :fg :blue :bg :red))
      ;; filled area
      (buffer-set-style expected (rect 1 1 4 3) (style :fg :blue :bg :red))
      ;; label: the foreground and the modifier of its style; "4" is in the filled area, so its
      ;; background is the foreground of the gauge style
      (buffer-set-style expected (rect 4 2 1 1) (style :fg :green :bg :blue :add-modifier :bold))
      ;; "3%" is not in the filled area, so its background is the background of the gauge style
      (buffer-set-style expected (rect 5 2 2 1) (style :fg :green :bg :red :add-modifier :bold))
      (assert-buffer= expected buffer))))

(test widgets-gauge-supports-large-labels
  (let ((buffer (buffer (rect 0 0 10 1))))
    (render (make-gauge :percent 43 :label "43333333333333333333333333333%")
            (buffer-area buffer) buffer)
    (assert-buffer= (lines-buffer "4333333333") buffer)))

(test widgets-line-gauge-renders
  (let ((buffer (buffer (rect 0 0 20 6))))
    (render (make-line-gauge :filled-style (style :fg :green) :unfilled-style (style :fg :white)
                             :ratio 0.43)
            (rect 0 0 20 1) buffer)
    ;; custom (same) symbols for filled and unfilled parts
    (render (make-line-gauge :block (bordered-block :titles '("Gauge 2"))
                             :filled-style (style :fg :green) :filled-symbol (u #x2501)
                             :unfilled-symbol (u #x2501) :ratio 0.2113139343131d0)
            (rect 0 1 20 3) buffer)
    ;; default symbol for the filled part, but empty for the unfilled part
    (render (make-line-gauge :unfilled-symbol " " :ratio 0.5) (rect 0 4 20 1) buffer)
    ;; different custom symbols for the filled and unfilled parts
    (render (make-line-gauge :filled-symbol (u #x2588) :unfilled-symbol (u #x2591) :ratio 0.8)
            (rect 0 5 20 1) buffer)
    (let ((expected (buffer-from-lines
                     (list (u " 43% " (rep #x2500 15))
                           (u #x250C "Gauge 2" (rep #x2500 11) #x2510)
                           (u #x2502 " 21% " (rep #x2501 13) #x2502)
                           (u #x2514 (rep #x2500 18) #x2518)
                           (u " 50% " (rep #x2500 7) "        ")
                           (u " 80% " (rep #x2588 12) (rep #x2591 3))))))
      (loop for col from 5 below 11 do (cell-set-fg (buffer-ref expected col 0) :green))
      (loop for col from 11 below 20 do (cell-set-fg (buffer-ref expected col 0) :white))
      (loop for col from 6 below 8 do (cell-set-fg (buffer-ref expected col 2) :green))
      (assert-buffer= expected buffer))))

;;; Things Ratatui does not test

(test line-gauge-default-label-rounds-ties-to-even
  (flet ((label-of (ratio)
           (let ((buffer (buffer (rect 0 0 4 1))))
             (render (make-line-gauge :ratio ratio) (buffer-area buffer) buffer)
             (buffer-line-string buffer 0))))
    (is (string= "  0%" (label-of 0)))
    (is (string= " 12%" (label-of 0.125)))
    (is (string= " 38%" (label-of 0.375)))
    (is (string= "100%" (label-of 1)))))

(test gauge-with-block-and-filled-ratios
  (let ((buffer (buffer (rect 0 0 10 1))))
    (render (make-gauge :ratio 1 :label "") (buffer-area buffer) buffer)
    ;; the cell after the label is drawn as the label area, as in Ratatui (its test is x > end)
    (assert-buffer= (lines-buffer (u (rep #x2588 5) " " (rep #x2588 4))) buffer))
  (let ((buffer (buffer (rect 0 0 10 1))))
    (render (make-gauge :ratio 0 :label "" :use-unicode t) (buffer-area buffer) buffer)
    (assert-buffer= (lines-buffer "          ") buffer))
  (let ((buffer (buffer (rect 0 0 10 1))))
    (render (make-gauge :ratio 0.55 :label "" :use-unicode t) (buffer-area buffer) buffer)
    (assert-buffer= (lines-buffer (u (rep #x2588 5) #x258C "    ")) buffer)))
