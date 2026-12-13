;;;; tests/bar-chart.lisp
;;;;
;;;; Ported from ratatui-widgets/src/barchart.rs, barchart/bar.rs and barchart/bar_group.rs, and
;;;; ratatui/tests/widgets_barchart.rs, which draws into a buffer here instead of a terminal with a
;;;; test backend. Rust's &[("foo", 1)] data is a list of (label value) pairs.

(in-package #:tuilisp/tests)

(def-suite bar-chart :in tuilisp)
(in-suite bar-chart)

(defun chart-buffer (chart width height &optional (area (rect 0 0 width height)))
  "The buffer WIDTH by HEIGHT in which CHART is rendered in AREA."
  (let ((buffer (buffer (rect 0 0 width height))))
    (render chart area buffer)
    buffer))

(defun pairs-chart (pairs &rest keys)
  "A chart with one group of the (label value) PAIRS."
  (apply #'make-bar-chart :data (list pairs) keys))

(defun full (string)
  "STRING with the full block in place of each #."
  (substitute (code-char #x2588) #\# string))

(defun full-lines (&rest lines)
  "A buffer of LINES, where each # is a full block."
  (buffer-from-lines (mapcar (lambda (line) (substitute (code-char #x2588) #\# line)) lines)))

(defun blanks (count)
  (make-string count :initial-element #\Space))

(defun set-fg (buffer x y color)
  (cell-set-fg (buffer-ref buffer x y) color))

;;; bar.rs and bar_group.rs

(test bar-new
  (let ((bar (bar-with (make-bar 42) :label "Label")))
    (is (equalp (line "Label") (bar-label bar)))
    (is (= 42 (bar-value bar)))))

(test bar-with-label
  (let ((bar (make-bar 42 :label "Label")))
    (is (equalp (line "Label") (bar-label bar)))
    (is (= 42 (bar-value bar)))))

(test bar-stylized
  (is (equalp (style :fg :red :add-modifier :bold) (bar-style (bold (red (make-bar 0)))))))

(test bar-designators
  (is (= 3 (bar-value (ensure-bar 3))))
  (is (equalp (line "a") (bar-label (ensure-bar '("a" 4)))))
  (is (= 4 (bar-value (ensure-bar '("a" 4)))))
  (signals type-error (make-bar -1)))

(test bar-group-new
  (let ((group (make-bar-group (list (make-bar 1 :label "Label1") (make-bar 2 :label "Label2"))
                               :label (line "Group1"))))
    (is (equalp (line "Group1") (bar-group-label group)))
    (is (= 2 (length (bar-group-bars group))))))

;;; barchart.rs

(test bar-chart-default
  (assert-buffer= (buffer-from-lines (make-list 3 :initial-element "          "))
                  (chart-buffer (make-bar-chart) 10 3)))

(test bar-chart-horizontal-empty-does-not-fail
  (chart-buffer (make-bar-chart :direction :horizontal :data '(())) 10 3))

(test bar-chart-constructors-ignore-empty-groups
  (is (zerop (length (bar-chart-data (make-bar-chart :data (list (make-bar-group '())))))))
  (let ((chart (make-bar-chart :data (list (make-bar-group '()) (make-bar-group (list 1))))))
    (is (= 1 (length (bar-chart-data chart))))
    (is (= 1 (bar-value (svref (bar-group-bars (svref (bar-chart-data chart) 0)) 0))))))

(test bar-chart-data
  (assert-buffer= (full-lines "  #       " "1 2       " "f b       ")
                  (chart-buffer (pairs-chart '(("foo" 1) ("bar" 2))) 10 3)))

(test bar-chart-block
  (assert-buffer= (buffer-from-lines
                   (list (u #x2554 "Block" (rep #x2550 3) #x2557)
                         (u #x2551 "  " #x2588 "     " #x2551)
                         (u #x2551 "1 2     " #x2551)
                         (u #x2551 "f b     " #x2551)
                         (u #x255A (rep #x2550 8) #x255D)))
                  (chart-buffer (pairs-chart '(("foo" 1) ("bar" 2))
                                             :block (bordered-block :border-type :double
                                                                    :titles '("Block")))
                                10 5)))

(test bar-chart-max
  (let ((data '(("foo" 1) ("bar" 2) ("baz" 100))))
    (assert-buffer= (full-lines "    #     " "    #     " "f b b     ")
                    (chart-buffer (pairs-chart data) 10 3))
    (assert-buffer= (full-lines "  # #     " "1 2 #     " "f b b     ")
                    (chart-buffer (pairs-chart data :max 2) 10 3))))

(test bar-chart-bar-style
  (let ((expected (full-lines "  #       " "1 2       " "f b       ")))
    (dolist (x '(0 2))
      (dolist (y '(0 1))
        (set-fg expected x y :red)))
    (assert-buffer= expected
                    (chart-buffer (pairs-chart '(("foo" 1) ("bar" 2)) :bar-style (style :fg :red))
                                  10 3))))

(test bar-chart-bar-width
  (assert-buffer= (lines-buffer (u "    " (rep #x2588 3) "   ")
                                (u #x2588 "1" #x2588 " " #x2588 "2" #x2588 "   ")
                                "foo bar   ")
                  (chart-buffer (pairs-chart '(("foo" 1) ("bar" 2)) :bar-width 3) 10 3)))

(test bar-chart-bar-gap
  (assert-buffer= (full-lines "   #      " "1  2      " "f  b      ")
                  (chart-buffer (pairs-chart '(("foo" 1) ("bar" 2)) :bar-gap 2) 10 3)))

(test bar-chart-bar-set
  (assert-buffer= (full-lines "    #     " (u "  " #x2584 " 3     ") "f b b     ")
                  (chart-buffer (pairs-chart '(("foo" 0) ("bar" 1) ("baz" 3))
                                             :bar-set +bar-three-levels+)
                                10 3)))

(defparameter *nine-bars* '(("a" 0) ("b" 1) ("c" 2) ("d" 3) ("e" 4) ("f" 5) ("g" 6) ("h" 7) ("i" 8)))

(test bar-chart-bar-set-nine-levels
  (assert-buffer= (lines-buffer "                  "
                                (u "  " #x2581 " " #x2582 " " #x2583 " " #x2584 " " #x2585 " "
                                   #x2586 " " #x2587 " 8 ")
                                "a b c d e f g h i ")
                  (chart-buffer (pairs-chart *nine-bars* :bar-set +bar-nine-levels+) 18 3
                                (rect 0 1 18 2))))

(test bar-chart-value-style
  (let ((expected (lines-buffer (u "    " (rep #x2588 3) "   ")
                                (u #x2588 "1" #x2588 " " #x2588 "2" #x2588 "   ")
                                "foo bar   ")))
    (set-fg expected 1 1 :red)
    (set-fg expected 5 1 :red)
    (assert-buffer= expected
                    (chart-buffer (pairs-chart '(("foo" 1) ("bar" 2)) :bar-width 3
                                                                      :value-style (style :fg :red))
                                  10 3))))

(test bar-chart-label-style
  (let ((expected (full-lines "  #       " "1 2       " "f b       ")))
    (set-fg expected 0 2 :red)
    (set-fg expected 2 2 :red)
    (assert-buffer= expected
                    (chart-buffer (pairs-chart '(("foo" 1) ("bar" 2))
                                               :label-style (style :fg :red))
                                  10 3))))

(test bar-chart-style
  (let ((expected (full-lines "  #       " "1 2       " "f b       ")))
    (dotimes (x 10)
      (dotimes (y 3)
        (set-fg expected x y :red)))
    (assert-buffer= expected
                    (chart-buffer (pairs-chart '(("foo" 1) ("bar" 2)) :style (style :fg :red))
                                  10 3))))

(test bar-chart-can-be-stylized
  (is (equalp (style :fg :black :bg :white :add-modifier :bold)
              (bar-chart-style (bold (on-white (black (make-bar-chart))))))))

(test bar-chart-empty-group
  (let ((chart (bar-chart-add-data
                (bar-chart-add-data (make-bar-chart) (make-bar-group '() :label "invisible"))
                (make-bar-group '(1 2) :label "G"))))
    (assert-buffer= (full-lines "  #" "1 2" "G  ") (chart-buffer chart 3 3))))

(defun test-barchart ()
  (make-bar-chart
   :data (list (make-bar-group '(2 3 4) :label "G1") (make-bar-group '(3 4 5) :label "G2"))
   :group-gap 1 :direction :horizontal :bar-gap 0))

(test bar-chart-horizontal-bars
  (assert-buffer= (lines-buffer (u "2" #x2588 "   ") (u "3" (rep #x2588 2) "  ")
                                (u "4" (rep #x2588 3) " ") "G1   "
                                (u "3" (rep #x2588 2) "  ") (u "4" (rep #x2588 3) " ")
                                (u "5" (rep #x2588 4)) "G2   ")
                  (chart-buffer (test-barchart) 5 8)))

(test bar-chart-horizontal-bars-no-space-for-group-label
  (assert-buffer= (lines-buffer (u "2" #x2588 "   ") (u "3" (rep #x2588 2) "  ")
                                (u "4" (rep #x2588 3) " ") "G1   "
                                (u "3" (rep #x2588 2) "  ") (u "4" (rep #x2588 3) " ")
                                (u "5" (rep #x2588 4)))
                  (chart-buffer (test-barchart) 5 7)))

(test bar-chart-horizontal-bars-no-space-for-all-bars
  (assert-buffer= (lines-buffer (u "2" #x2588 "   ") (u "3" (rep #x2588 2) "  ")
                                (u "4" (rep #x2588 3) " ") "G1   " (u "3" (rep #x2588 2) "  "))
                  (chart-buffer (test-barchart) 5 5)))

(defun check-horizontal-label-wider-than-bar (bar-color)
  (let* ((bar (make-bar 2 :text-value "label" :value-style (style :fg :red)
                          :style (and bar-color (style :fg bar-color))))
         (chart (make-bar-chart :data (list (make-bar-group (list bar 5)))
                                :direction :horizontal :bar-style (style :fg :yellow)
                                :value-style (style :add-modifier :italic) :bar-gap 0))
         (expected (lines-buffer "label" (u "5" (rep #x2588 4)))))
    ;; the second line has a yellow foreground and an italic 5
    (cell-set-style (buffer-ref expected 0 1) (style :add-modifier :italic))
    (dotimes (x 5)
      (set-fg expected x 1 :yellow))
    ;; the first two characters of "label" are italic and red, as the bar is 2 long; the rest has
    ;; the style of the bar
    (dotimes (x 2)
      (cell-set-style (buffer-ref expected x 0) (style :fg :red :add-modifier :italic)))
    (loop for x from 2 below 5 do (set-fg expected x 0 (or bar-color :yellow)))
    (assert-buffer= expected (chart-buffer chart 5 2))))

(test bar-chart-horizontal-bars-label-width-greater-than-bar-without-style
  (check-horizontal-label-wider-than-bar nil))

(test bar-chart-horizontal-bars-label-width-greater-than-bar-with-style
  (check-horizontal-label-wider-than-bar :white))

(test bar-chart-horizontal-label
  (assert-buffer= (lines-buffer (u "Jan 10" #x2588 "   ") (u "Feb 20" (rep #x2588 4))
                                "Mar 5     ")
                  (chart-buffer (pairs-chart '(("Jan" 10) ("Feb" 20) ("Mar" 5))
                                             :direction :horizontal :bar-gap 0)
                                10 3)))

(test bar-chart-group-label-style
  (let ((chart (make-bar-chart :data (list (make-bar-group '(2) :label (red (span "G1"))))
                               :group-gap 1 :direction :horizontal
                               :label-style (style :fg :yellow :add-modifier :bold)))
        (expected (lines-buffer (u "2" (rep #x2588 4)) "G1   ")))
    ;; G1 is bold because of the label style of the chart and red because of its own
    (dotimes (x 2)
      (cell-set-style (buffer-ref expected x 1) (style :fg :red :add-modifier :bold)))
    (assert-buffer= expected (chart-buffer chart 5 2))))

(test bar-chart-group-label-center
  (let* ((bars '(("a" 1) ("b" 2) ("c" 3) ("c" 4)))
         (chart (make-bar-chart
                 :data (list (make-bar-group bars :label (line "G1" :alignment :center))
                             (make-bar-group bars :label (line "G2" :alignment :center))))))
    (assert-buffer= (lines-buffer (u "    " #x2582 " " #x2588 "     " #x2582)
                                  (u "  " #x2584 " " #x2588 " " #x2588 "   " #x2584 " " #x2588)
                                  (u #x2586 " 2 3 4 " #x2586 " 2 3")
                                  "a b c c a b c"
                                  "  G1     G2  ")
                    (chart-buffer chart 13 5))))

(test bar-chart-group-label-right
  (assert-buffer= (lines-buffer (u "  " #x2588) (u #x2586 " 5") "  G")
                  (chart-buffer (make-bar-chart
                                 :data (list (make-bar-group '(2 5) :label (line "G" :alignment :right))))
                                3 3)))

(test bar-chart-unicode-as-value
  (let ((chart (make-bar-chart
                :data (list (make-bar-group (list (make-bar 123 :label "B1" :text-value (u #x5199))
                                                  (make-bar 321 :label "B2" :text-value (u #x5199))
                                                  (make-bar 333 :label "B2" :text-value (u #x5199)))))
                :bar-width 3 :bar-gap 1)))
    (assert-buffer= (lines-buffer (u "    " (rep #x2586 3) " " (rep #x2588 3))
                                  (u "    " (rep #x2588 3) " " (rep #x2588 3))
                                  (u (rep #x2583 3) " " (rep #x2588 3) " " (rep #x2588 3))
                                  (u #x5199 #x2588 " " #x5199 #x2588 " " #x5199 #x2588)
                                  "B1  B2  B2 ")
                    (chart-buffer chart 11 5))))

(test bar-chart-handles-zero-width
  (let ((buffer (chart-buffer (pairs-chart '(("A" 1)) :bar-width 0 :bar-gap 0) 0 10)))
    (is (rect-empty-p (buffer-area buffer)))))

(defun group-of-nine (&optional (label "Group"))
  (make-bar-group *nine-bars* :label label))

(test bar-chart-single-line
  (assert-buffer= (lines-buffer (u "  " #x2581 " " #x2582 " " #x2583 " " #x2584 " " #x2585 " " #x2586
                                   " " #x2587 " 8"))
                  (chart-buffer (make-bar-chart :data (list (group-of-nine))) 17 1)))

(test bar-chart-two-lines
  (assert-buffer= (lines-buffer "                 "
                                (u "  " #x2581 " " #x2582 " " #x2583 " " #x2584 " " #x2585 " " #x2586
                                   " " #x2587 " 8")
                                "a b c d e f g h i")
                  (chart-buffer (make-bar-chart :data (list (group-of-nine))) 17 3
                                (rect 0 1 17 2))))

(test bar-chart-three-lines
  (assert-buffer= (lines-buffer (u "  " #x2581 " " #x2582 " " #x2583 " " #x2584 " " #x2585 " " #x2586
                                   " " #x2587 " 8")
                                "a b c d e f g h i"
                                "      Group      ")
                  (chart-buffer (make-bar-chart
                                 :data (list (group-of-nine (line "Group" :alignment :center))))
                                17 3)))

(test bar-chart-three-lines-double-width
  (assert-buffer= (lines-buffer (u "   1" #x2581 " 2" #x2582 " 3" #x2583 " 4" #x2584 " 5" #x2585
                                   " 6" #x2586 " 7" #x2587 " 8" #x2588)
                                "a  b  c  d  e  f  g  h  i "
                                "          Group           ")
                  (chart-buffer (make-bar-chart
                                 :data (list (group-of-nine (line "Group" :alignment :center)))
                                 :bar-width 2)
                                26 3)))

(test bar-chart-four-lines
  (assert-buffer= (lines-buffer (u "          " #x2582 " " #x2584 " " #x2586 " " #x2588)
                                (u "  " #x2582 " " #x2584 " " #x2586 " 4 5 6 7 8")
                                "a b c d e f g h i"
                                "      Group      ")
                  (chart-buffer (make-bar-chart
                                 :data (list (group-of-nine (line "Group" :alignment :center))))
                                17 4)))

(test bar-chart-two-lines-without-bar-labels
  (assert-buffer= (lines-buffer "                 "
                                (u "  " #x2581 " " #x2582 " " #x2583 " " #x2584 " " #x2585 " " #x2586
                                   " " #x2587 " 8")
                                "      Group      ")
                  (chart-buffer (make-bar-chart
                                 :data (list (make-bar-group '(0 1 2 3 4 5 6 7 8)
                                                             :label (line "Group" :alignment :center))))
                                17 3 (rect 0 1 17 2))))

(test bar-chart-one-line-with-more-bars
  (assert-buffer= (lines-buffer
                   (u "        " #x2581 " " #x2581 " " #x2581 " " #x2581 " " #x2582 " " #x2582 " "
                      #x2582 " " #x2583 " " #x2583 " " #x2583 " " #x2583 " " #x2584 " " #x2584 " "
                      #x2584 " " #x2584 " " #x2585 " " #x2585 " " #x2585 " " #x2586 " " #x2586 " "
                      #x2586 " " #x2586 " " #x2587 " " #x2587 " " #x2587 " " #x2588))
                  (chart-buffer (make-bar-chart :data (list (make-bar-group (loop for i below 30
                                                                                   collect i))))
                                59 1)))

(test bar-chart-first-bar-of-the-group-is-half-outside-view
  (let ((chart (make-bar-chart :data (list '(("a" 1) ("b" 2)) '(("a" 1) ("b" 2))) :bar-width 2)))
    (assert-buffer= (lines-buffer (u "   " (rep #x2588 2) "  ") (u "   " (rep #x2588 2) "  ")
                                  (u (rep #x2584 2) " " (rep #x2588 2) "  ")
                                  (u (rep #x2588 2) " " (rep #x2588 2) "  ")
                                  (u "1" #x2588 " 2" #x2588 "  ")
                                  "a  b   ")
                    (chart-buffer chart 7 6))))

(test bar-chart-handles-u64-max-value
  (let ((chart (make-bar-chart :data (list (list (1- (expt 2 64)))) :max (1- (expt 2 64)))))
    (assert-buffer= (buffer-from-lines (make-list 5 :initial-element (u #x2588 "    "))) (chart-buffer chart 5 5))))

(test bar-chart-keeps-integer-precision-for-large-values
  (let ((chart (make-bar-chart :data (list (list (- (expt 2 64) 2))) :max (1- (expt 2 64)))))
    (assert-buffer= (lines-buffer (u #x2587)) (chart-buffer chart 1 1))))

(test bar-chart-new
  (let* ((bars (list (make-bar 1 :label "Red") (make-bar 2 :label "Green")))
         (chart (make-bar-chart :data (list bars)))
         (updated (bar-chart-add-data chart '(("Blue" 3)))))
    (is (= 1 (length (bar-chart-data chart))))
    (is (= 2 (length (bar-group-bars (svref (bar-chart-data chart) 0)))))
    (is (= 2 (length (bar-chart-data updated))))
    (is (equalp (line "Blue") (bar-label (svref (bar-group-bars (svref (bar-chart-data updated) 1)) 0))))))

(test bar-chart-regression-1928
  (let* ((nbsp (u #x202F))
         (chart (make-bar-chart
                 :data (list (make-bar-group (loop for value below 5
                                                   collect (make-bar value :text-value nbsp))))
                 :bar-gap 0 :direction :horizontal)))
    (assert-buffer= (lines-buffer (u #x202F "   ") (u #x202F "   ") (u #x202F #x2588 "  ")
                                  (u #x202F (rep #x2588 2) " ") (u #x202F (rep #x2588 3)))
                    (chart-buffer chart 4 5))))

(test bar-chart-render-in-minimal-buffer
  (dolist (direction '(:horizontal :vertical))
    (assert-buffer= (lines-buffer " ")
                    (chart-buffer (pairs-chart '(("A" 1) ("B" 2)) :bar-width 3 :bar-gap 1
                                                                  :direction direction)
                                  1 1))))

(test bar-chart-render-in-zero-size-buffer
  (dolist (direction '(:horizontal :vertical))
    (chart-buffer (pairs-chart '(("A" 1) ("B" 2)) :bar-width 3 :bar-gap 1 :direction direction)
                  0 0)))

;;; widgets_barchart.rs

(test widgets-barchart-not-full-below-max-value
  (assert-buffer=
   (buffer-from-lines
    (list (u #x250C (rep #x2500 28) #x2510)
          (u #x2502 (blanks 14) (rep #x2587 7) (rep #x2588 7) #x2502)
          (u #x2502 (blanks 14) (rep #x2588 14) #x2502)
          (u #x2502 (blanks 14) (rep #x2588 14) #x2502)
          (u #x2502 (blanks 7) (rep #x2584 7) (rep #x2588 14) #x2502)
          (u #x2502 (blanks 7) (rep #x2588 21) #x2502)
          (u #x2502 (blanks 7) (rep #x2588 21) #x2502)
          (u #x2502 (blanks 7) (rep #x2588 2) "50" (rep #x2588 5) "99" (rep #x2588 5) "100"
             (rep #x2588 2) #x2502)
          (u #x2502 " empty  half  almost  full  " #x2502)
          (u #x2514 (rep #x2500 28) #x2518)))
   (chart-buffer (pairs-chart '(("empty" 0) ("half" 50) ("almost" 99) ("full" 100))
                              :block (bordered-block) :max 100 :bar-width 7 :bar-gap 0)
                 30 10)))

(test widgets-barchart-group
  (let* ((chart (bar-chart-add-data
                 (bar-chart-add-data
                  (bar-chart-add-data
                   (bar-chart-add-data
                    (make-bar-chart :block (bordered-block) :group-gap 2 :bar-width 4 :bar-gap 1)
                    (make-bar-group (list (make-bar 10 :label "C1" :style (style :fg :red)
                                                       :value-style (style :fg :blue))
                                          (make-bar 20 :style (style :fg :green)
                                                       :text-value "20M"))
                                    :label "Mar"))
                   '(("C1" 50) ("C2" 40)))
                  '(("C1" 60) ("C2" 90)))
                 '(("xx" 10) ("xx" 10))))
         (expected (buffer-from-lines
                    (list (u #x250C (rep #x2500 33) #x2510)
                          (u #x2502 (blanks 29) (rep #x2588 4) #x2502)
                          (u #x2502 (blanks 29) (rep #x2588 4) #x2502)
                          (u #x2502 (blanks 24) (rep #x2585 4) " " (rep #x2588 4) #x2502)
                          (u #x2502 (blanks 12) (rep #x2587 4) (blanks 8) (rep #x2588 4) " "
                             (rep #x2588 4) #x2502)
                          (u #x2502 (blanks 12) (rep #x2588 4) " " (rep #x2588 4) "   "
                             (rep #x2588 4) " " (rep #x2588 4) #x2502)
                          (u #x2502 "     " (rep #x2584 4) "   " (rep #x2588 4) " " (rep #x2588 4)
                             "   " (rep #x2588 4) " " (rep #x2588 4) #x2502)
                          (u #x2502 #x2586 "10" #x2586 " 20M" #x2588 "   " #x2588 "50" #x2588 " "
                             #x2588 "40" #x2588 "   " #x2588 "60" #x2588 " " #x2588 "90" #x2588
                             #x2502)
                          (u #x2502 " C1          C1   C2     C1   C2 " #x2502)
                          (u #x2502 "Mar                              " #x2502)
                          (u #x2514 (rep #x2500 33) #x2518)))))
    (loop for y from 1 below 8
          do (loop for x from 1 below 5
                   do (set-fg expected x y :red)
                      (set-fg expected (+ x 5) y :green)))
    (set-fg expected 2 7 :blue)
    (set-fg expected 3 7 :blue)
    (assert-buffer= expected (chart-buffer chart 35 11))))
