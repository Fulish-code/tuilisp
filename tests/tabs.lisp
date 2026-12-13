;;;; tests/tabs.lisp
;;;;
;;;; Ported from ratatui-widgets/src/tabs.rs. The tests of the width in CJK terminals are not
;;;; ported: the library has no CJK widths.

(in-package #:tuilisp/tests)

(def-suite tabs :in tuilisp)
(in-suite tabs)

(defparameter *default-highlight-style* (style :add-modifier :reversed))

(defun four-tabs (&rest keys)
  (apply #'make-tabs '("Tab1" "Tab2" "Tab3" "Tab4") keys))

(defun tabs-case (tabs area expected)
  "Render TABS in AREA and compare the buffer with EXPECTED."
  (let ((buffer (buffer area)))
    (render tabs area buffer)
    (assert-buffer= expected buffer)))

(test tabs-new
  (let ((tabs (four-tabs)))
    (is (null (tabs-block tabs)))
    (is (every #'line= (list (line "Tab1") (line "Tab2") (line "Tab3") (line "Tab4"))
               (tabs-titles tabs)))
    (is (eql 0 (tabs-selected tabs)))
    (is (equalp (style) (tabs-style tabs)))
    (is (equalp *default-highlight-style* (tabs-highlight-style tabs)))
    (is (span= (span (u #x2502)) (tabs-divider tabs)))
    (is (line= (line " ") (tabs-padding-left tabs)))
    (is (line= (line " ") (tabs-padding-right tabs)))))

(test tabs-default
  (let ((tabs (make-tabs '())))
    (is (null (tabs-titles tabs)))
    (is (null (tabs-selected tabs)))
    (is (equalp *default-highlight-style* (tabs-highlight-style tabs)))))

(test tabs-select
  (is (eql 2 (tabs-selected (four-tabs :selected 2))))
  (is (null (tabs-selected (four-tabs :selected nil))))
  (is (eql 1 (tabs-selected (tabs-with (four-tabs) :selected 1)))))

(test tabs-select-before-titles
  ;; the selection survives new titles, limited to the last one
  (let ((tabs (tabs-with (make-tabs '() :selected 1) :titles '("Tab1" "Tab2"))))
    (is (eql 1 (tabs-selected tabs))))
  (is (eql 1 (tabs-selected (tabs-with (four-tabs :selected 3) :titles '("a" "b")))))
  (is (eql 0 (tabs-selected (tabs-with (make-tabs '()) :titles '("a" "b")))))
  (is (null (tabs-selected (tabs-with (four-tabs) :titles '()))))
  (is (eql 4 (tabs-selected (tabs-with (four-tabs) :titles '("a") :selected 4)))))

(test tabs-collect
  (let ((tabs (make-tabs (loop for i below 5 collect (format nil "Tab~D" i)))))
    (is (every #'line= (loop for i below 5 collect (line (format nil "Tab~D" i)))
               (tabs-titles tabs)))))

(defun reversed-at (buffer x y width)
  (buffer-set-style buffer (rect x y width 1) *default-highlight-style*)
  buffer)

(test tabs-render-new
  (let ((expected (buffer-from-lines (list (u " Tab1 " #x2502 " Tab2 " #x2502 " Tab3 " #x2502 " Tab4    ")))))
    (tabs-case (four-tabs) (rect 0 0 30 1) (reversed-at expected 1 0 4))))

(test tabs-render-no-padding
  (let ((expected (buffer-from-lines (list (u "Tab1" #x2502 "Tab2" #x2502 "Tab3" #x2502 "Tab4           ")))))
    (tabs-case (four-tabs :padding-left "" :padding-right "") (rect 0 0 30 1)
               (reversed-at expected 0 0 4))))

(test tabs-render-left-padding
  (let ((expected (buffer-from-lines (list (u "---Tab1 " #x2502 "---Tab2 " #x2502 "---Tab3 " #x2502
                                              "---Tab4      ")))))
    (tabs-case (four-tabs :padding-left "---") (rect 0 0 40 1) (reversed-at expected 3 0 4))))

(test tabs-render-right-padding
  (let ((expected (buffer-from-lines (list (u " Tab1++" #x2502 " Tab2++" #x2502 " Tab3++" #x2502
                                              " Tab4++         ")))))
    (tabs-case (four-tabs :padding-right "++") (rect 0 0 40 1) (reversed-at expected 1 0 4))))

(test tabs-render-more-padding
  (let ((expected (buffer-from-lines (list (u "---Tab1++" #x2502 "---Tab2++" #x2502 "---Tab3++"
                                              #x2502)))))
    (tabs-case (four-tabs :padding-left "---" :padding-right "++") (rect 0 0 30 1)
               (reversed-at expected 3 0 4))))

(test tabs-render-with-block
  (let ((expected (buffer-from-lines (list (u #x250C "Tabs" (rep #x2500 24) #x2510)
                                           (u #x2502 " Tab1 " #x2502 " Tab2 " #x2502 " Tab3 " #x2502 " Tab4  " #x2502)
                                           (u #x2514 (rep #x2500 28) #x2518)))))
    (tabs-case (four-tabs :block (bordered-block :titles '("Tabs"))) (rect 0 0 30 3)
               (reversed-at expected 2 1 4))))

(test tabs-render-style
  (let ((expected (buffer-from-lines (list (red (u " Tab1 " #x2502 " Tab2 " #x2502 " Tab3 " #x2502 " Tab4    "))))))
    (buffer-set-style expected (rect 1 0 4 1) (patch-style *default-highlight-style* (style :fg :red)))
    (tabs-case (four-tabs :style (style :fg :red)) (rect 0 0 30 1) expected)))

(test tabs-render-select
  (let ((tabs (four-tabs)))
    ;; first tab selected
    (tabs-case (tabs-with tabs :selected 0) (rect 0 0 30 1)
               (buffer-from-lines (list (line (list " " (reversed "Tab1")
                                                    (u " " #x2502 " Tab2 " #x2502 " Tab3 " #x2502 " Tab4    "))))))
    ;; second tab selected
    (tabs-case (tabs-with tabs :selected 1) (rect 0 0 30 1)
               (buffer-from-lines (list (line (list (u " Tab1 " #x2502 " ") (reversed "Tab2")
                                                    (u " " #x2502 " Tab3 " #x2502 " Tab4    "))))))
    ;; last tab selected
    (tabs-case (tabs-with tabs :selected 3) (rect 0 0 30 1)
               (buffer-from-lines (list (line (list (u " Tab1 " #x2502 " Tab2 " #x2502 " Tab3 " #x2502 " ")
                                                    (reversed "Tab4") "    ")))))
    ;; out of bounds selects no tab, and so does deselecting
    (dolist (selected '(4 nil))
      (tabs-case (tabs-with tabs :selected selected) (rect 0 0 30 1)
                 (buffer-from-lines (list (u " Tab1 " #x2502 " Tab2 " #x2502 " Tab3 " #x2502 " Tab4    ")))))))

(test tabs-render-style-and-selected
  (let ((tabs (four-tabs :style (style :fg :red) :highlight-style (style :add-modifier :underlined)
                         :selected 0)))
    (tabs-case tabs (rect 0 0 30 1)
               (buffer-from-lines (list (line (list (red " ") (underlined (red "Tab1"))
                                                    (red (u " " #x2502 " Tab2 " #x2502 " Tab3 " #x2502 " Tab4    "))))))))
  )

(test tabs-render-divider
  (let ((expected (buffer-from-lines (list " Tab1 -- Tab2 -- Tab3 -- Tab4 "))))
    (tabs-case (four-tabs :divider "--") (rect 0 0 30 1) (reversed-at expected 1 0 4))))

(test tabs-can-be-stylized
  (is (equalp (style :fg :black :bg :white :add-modifier :bold :sub-modifier :italic)
              (tabs-style (not-italic (bold (on-white (black (make-tabs '("")))))))))
  (is (equalp (style :fg :red) (style-of (tabs-with (make-tabs '()) :style (style :fg :red))))))

(test tabs-render-in-minimal-buffer
  (let ((buffer (buffer (rect 0 0 1 1)))
        (tabs (four-tabs :selected 1 :divider "|")))
    ;; this does not fail, even if the buffer is too small to render the tabs
    (render tabs (buffer-area buffer) buffer)
    (assert-buffer= (lines-buffer " ") buffer)))

(test tabs-render-in-zero-size-buffer
  (let ((buffer (buffer (rect-zero)))
        (tabs (four-tabs :selected 1 :divider "|")))
    (render tabs (buffer-area buffer) buffer)
    (is (rect-empty-p (buffer-area buffer)))))

(test tabs-width
  (is (= (string-width (u " A " #x2502 " BB " #x2502 " CCC ")) (tabs-width (make-tabs '("A" "BB" "CCC")))))
  (is (= (string-width (u "A" #x2502 "BB" #x2502 "CCC"))
         (tabs-width (make-tabs '("A" "BB" "CCC") :padding-left "" :padding-right ""))))
  (is (= (string-width "XAYY--XBBYY--XCCCYY")
         (tabs-width (make-tabs '("A" "BB" "CCC") :divider "--" :padding-left "X"
                                                  :padding-right "YY"))))
  (is (= 0 (tabs-width (make-tabs '()))))
  (is (= (string-width (u " " #x4F60 " " #x2502 " " #x597D " " #x2502 " " #x4E16 #x754C " "))
         (tabs-width (make-tabs (list (u #x4F60) (u #x597D) (u #x4E16 #x754C)))))))
