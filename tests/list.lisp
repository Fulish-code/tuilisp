;;;; tests/list.lisp
;;;;
;;;; Ported from ratatui-widgets/src/list.rs, list/item.rs and list/rendering.rs. The tests that
;;;; Rust runs once per rstest case run each case here.

(in-package #:tuilisp/tests)

(def-suite list :in tuilisp)
(in-suite list)

(defun sp (content &rest style-keys)
  "A span of CONTENT with the style made from STYLE-KEYS."
  (span content (apply #'style style-keys)))

(defun widget-buffer (widget width height)
  "The buffer WIDTH by HEIGHT in which WIDGET is rendered."
  (let ((buffer (buffer (rect 0 0 width height))))
    (render widget (buffer-area buffer) buffer)
    buffer))

(defun stateful-buffer (widget state width height)
  "The buffer WIDTH by HEIGHT in which WIDGET is rendered with STATE."
  (let ((buffer (buffer (rect 0 0 width height))))
    (render-stateful widget (buffer-area buffer) buffer state)
    buffer))

(defun lines-buffer (&rest lines)
  (buffer-from-lines lines))

(defparameter *items-0-to-5* '("Item 0" "Item 1" "Item 2" "Item 3" "Item 4" "Item 5"))

;;; list/item.rs

(test list-item-new-from-designators
  (let ((item (make-list-item "Test item")))
    (is (text= (text "Test item") (list-item-content item)))
    (is (equalp (style) (list-item-style item))))
  (let* ((span (span "Test item" (style :fg :blue)))
         (item (make-list-item span)))
    (is (text= (text span) (list-item-content item))))
  (let* ((line (line (list (span "Test " (style :fg :blue)) (span "item" (style :fg :red)))))
         (item (make-list-item line)))
    (is (text= (text line) (list-item-content item))))
  (let* ((lines (list (line (list (span "Test " (style :fg :blue)) (span "item" (style :fg :red))))
                      (line (list (span "Second " (style :fg :green))
                                  (span "line" (style :fg :yellow))))))
         (item (make-list-item lines)))
    (is (text= (text lines) (list-item-content item))))
  (let ((item (ensure-list-item "Test item")))
    (is (text= (text "Test item") (list-item-content item)))
    (is (eq item (ensure-list-item item))))
  (let ((item (ensure-list-item (list (line "l1") (line "l2")))))
    (is (text= (text (list (line "l1") (line "l2"))) (list-item-content item)))))

(test list-item-style
  (let ((item (make-list-item "Test item" :style (style :bg :red))))
    (is (text= (text "Test item") (list-item-content item)))
    (is (equalp (style :bg :red) (list-item-style item)))))

(test list-item-height-and-width
  (is (= 1 (list-item-height (make-list-item "Test item"))))
  (is (= 2 (list-item-height (make-list-item (format nil "Test item~%Second line")))))
  (is (= 9 (list-item-width (make-list-item "Test item")))))

(test list-item-can-be-stylized
  (is (equalp (style :fg :black :bg :white :add-modifier :bold :sub-modifier :dim)
              (list-item-style (not-dim (bold (on-white (black (make-list-item ""))))))))
  (is (equalp (style :bg :red)
              (style-of (list-item-with (make-list-item "a") :style (style :bg :red))))))

;;; list.rs

(test collect-list-from-vector-and-list
  (is (= 3 (list-widget-length (make-list-widget (coerce '("Item0" "Item1" "Item2") 'vector)))))
  (is (equalp (list-items (make-list-widget '("Item0" "Item1" "Item2")))
              (list-items (make-list-widget #("Item0" "Item1" "Item2"))))))

(test list-length-and-emptiness
  (is (list-widget-empty-p (make-list-widget '())))
  (is (not (list-widget-empty-p (make-list-widget '("a")))))
  (is (= 0 (list-widget-length (make-list-widget nil)))))

(test list-can-be-stylized
  (is (equalp (style :fg :black :bg :white :add-modifier :bold :sub-modifier :dim)
              (list-style (not-dim (bold (on-white (black (make-list-widget '())))))))))

(test list-no-style
  (let ((list (make-list-widget (list (make-list-item (text "Item 1")))
                                :highlight-symbol ">>" :highlight-spacing :always)))
    (assert-buffer= (lines-buffer "  Item 1  ") (widget-buffer list 10 1))))

(test list-styled-text
  (let ((list (make-list-widget (list (make-list-item (bold (text "Item 1"))))
                                :highlight-symbol ">>" :highlight-spacing :always)))
    (assert-buffer= (lines-buffer (line (list (span "  ") (sp "Item 1  " :add-modifier :bold))))
                    (widget-buffer list 10 1))))

(test list-styled-list-item
  (let ((list (make-list-widget (list (make-list-item (text "Item 1")
                                                      :style (style :add-modifier :italic)))
                                :highlight-symbol ">>" :highlight-spacing :always)))
    (assert-buffer= (lines-buffer (line (list (sp "  Item 1  " :add-modifier :italic))))
                    (widget-buffer list 10 1))))

(test list-styled-text-and-list-item
  (let ((list (make-list-widget (list (make-list-item (bold (text "Item 1"))
                                                      :style (style :add-modifier :italic)))
                                :highlight-symbol ">>" :highlight-spacing :always)))
    (assert-buffer= (lines-buffer (line (list (sp "  " :add-modifier :italic)
                                              (sp "Item 1  " :add-modifier '(:bold :italic)))))
                    (widget-buffer list 10 1))))

(test list-styled-highlight
  (let* ((item (make-list-item (bold (text "Item 1")) :style (style :add-modifier :italic)))
         (state (make-list-state :selected 0))
         (list (make-list-widget (list item) :highlight-symbol ">>"
                                             :highlight-style (style :fg :red))))
    (assert-buffer= (lines-buffer (line (list (sp ">>" :add-modifier :italic :fg :red)
                                              (sp "Item 1  " :add-modifier '(:bold :italic)
                                                              :fg :red))))
                    (stateful-buffer list state 10 1))))

(test list-style-inheritance
  (let* ((items (list (make-list-item (text "Item 1"))
                      (make-list-item (text "Item 2" :style (style :add-modifier :bold)))
                      (make-list-item (text "Item 3") :style (style :add-modifier :italic))
                      (make-list-item (text "Item 4" :style (style :add-modifier :bold))
                                      :style (style :add-modifier :italic))
                      (make-list-item (text "Item 5" :style (style :add-modifier :bold))
                                      :style (style :add-modifier :italic))))
         (state (make-list-state :selected 4))
         (list (make-list-widget items :highlight-symbol ">>" :highlight-style (style :fg :red)
                                       :style (style :bg :blue))))
    (assert-buffer=
     (lines-buffer (line (list (sp "  Item 1  " :bg :blue)))
                   (line (list (sp "  " :bg :blue) (sp "Item 2  " :add-modifier :bold :bg :blue)))
                   (line (list (sp "  Item 3  " :add-modifier :italic :bg :blue)))
                   (line (list (sp "  " :add-modifier :italic :bg :blue)
                               (sp "Item 4  " :add-modifier '(:bold :italic) :bg :blue)))
                   (line (list (sp ">>" :add-modifier :italic :fg :red :bg :blue)
                               (sp "Item 5  " :add-modifier '(:bold :italic) :fg :red :bg :blue))))
     (stateful-buffer list state 10 5))))

(test list-render-in-minimal-buffer
  (let* ((buffer (buffer (rect 0 0 1 1)))
         (state (make-list-state :selected nil))
         (list (make-list-widget '("Item 1" "Item 2" "Item 3"))))
    (render-stateful list (buffer-area buffer) buffer state)
    (assert-buffer= (lines-buffer "I") buffer)))

(test list-render-in-zero-size-buffer
  (let* ((buffer (buffer (rect-zero)))
         (state (make-list-state :selected nil))
         (list (make-list-widget '("Item 1" "Item 2" "Item 3"))))
    (render-stateful list (buffer-area buffer) buffer state)
    (is (rect-empty-p (buffer-area buffer)))))

;;; list/rendering.rs

(test list-empty
  (let ((state (make-list-state)))
    (list-state-select-first state)
    (render-stateful (make-list-widget '()) (rect 0 0 10 1) (buffer (rect 0 0 10 1)) state)
    (is (null (list-state-selected state)))))

(test list-single-item
  (let ((state (make-list-state))
        (list (make-list-widget '("Item 1")))
        (buffer (buffer (rect 0 0 10 1))))
    (flet ((check (move)
             (funcall move state)
             (render-stateful list (buffer-area buffer) buffer state)
             (is (eql 0 (list-state-selected state)))))
      (check #'list-state-select-first)
      (check #'list-state-select-last)
      (check #'list-state-select-previous)
      (check #'list-state-select-next))))

(test list-does-not-render-in-small-space
  (let ((items '("Item 0" "Item 1" "Item 2"))
        (buffer (buffer (rect 0 0 15 3))))
    ;; an area with no width
    (render (make-list-widget items :highlight-symbol ">>") (rect 0 0 0 3) buffer)
    (assert-buffer= (buffer (buffer-area buffer)) buffer)
    ;; an area with no height
    (render (make-list-widget items :highlight-symbol ">>") (rect 0 0 15 0) buffer)
    (assert-buffer= (buffer (buffer-area buffer)) buffer)
    ;; an area with no height left inside the borders of the block
    (render (make-list-widget items :highlight-symbol ">>" :block (bordered-block))
            (rect 0 0 15 2) buffer)
    (assert-buffer= (lines-buffer (u #x250C (rep #x2500 13) #x2510)
                                  (u #x2514 (rep #x2500 13) #x2518)
                                  "               ")
                    buffer)))

(defun stateful-combination-case (items selected expected)
  "Render ITEMS in a buffer 10 by 5 with the item SELECTED."
  (let ((list (make-list-widget items :highlight-symbol ">>"))
        (state (make-list-state :selected selected)))
    (assert-buffer= (buffer-from-lines expected) (stateful-buffer list state 10 5))))

(defun combination-case (items expected)
  "Render ITEMS in a buffer 10 by 5 with no state."
  (assert-buffer= (buffer-from-lines expected)
                  (widget-buffer (make-list-widget items :highlight-symbol ">>") 10 5)))

(test list-combinations
  (let ((empty '())
        (single '("Item 0"))
        (multiple '("Item 0" "Item 1" "Item 2"))
        (multi-line (list (format nil "Item 0~%Line 2") "Item 1" "Item 2"))
        (blank (make-list 5 :initial-element "          ")))
    ;; empty list
    (combination-case empty blank)
    (stateful-combination-case empty nil blank)
    (stateful-combination-case empty 0 blank)
    ;; single item
    (combination-case single '("Item 0    " "          " "          " "          " "          "))
    (stateful-combination-case single nil
                               '("Item 0    " "          " "          " "          " "          "))
    (stateful-combination-case single 0
                               '(">>Item 0  " "          " "          " "          " "          "))
    (stateful-combination-case single 1
                               '(">>Item 0  " "          " "          " "          " "          "))
    ;; multiple items
    (combination-case multiple '("Item 0    " "Item 1    " "Item 2    " "          " "          "))
    (stateful-combination-case multiple nil
                               '("Item 0    " "Item 1    " "Item 2    " "          " "          "))
    (stateful-combination-case multiple 0
                               '(">>Item 0  " "  Item 1  " "  Item 2  " "          " "          "))
    (stateful-combination-case multiple 1
                               '("  Item 0  " ">>Item 1  " "  Item 2  " "          " "          "))
    (stateful-combination-case multiple 3
                               '("  Item 0  " "  Item 1  " ">>Item 2  " "          " "          "))
    ;; multi line items
    (combination-case multi-line '("Item 0    " "Line 2    " "Item 1    " "Item 2    " "          "))
    (stateful-combination-case multi-line nil
                               '("Item 0    " "Line 2    " "Item 1    " "Item 2    " "          "))
    (stateful-combination-case multi-line 0
                               '(">>Item 0  " "  Line 2  " "  Item 1  " "  Item 2  " "          "))
    (stateful-combination-case multi-line 1
                               '("  Item 0  " "  Line 2  " ">>Item 1  " "  Item 2  " "          "))))

(test list-items-can-be-replaced
  (let ((list (list-widget-with (make-list-widget nil) :items '("Item 0" "Item 1" "Item 2"))))
    (assert-buffer= (buffer-from-lines '("Item 0    " "Item 1    " "Item 2    " "          "
                                         "          "))
                    (widget-buffer list 10 5))))

(test list-empty-strings
  (let ((list (make-list-widget '("Item 0" "" "" "Item 1" "Item 2")
                                :block (bordered-block :titles '("List")))))
    (assert-buffer= (lines-buffer (u #x250C "List" (rep #x2500 4) #x2510)
                                  (u #x2502 "Item 0  " #x2502)
                                  (u #x2502 "        " #x2502)
                                  (u #x2502 "        " #x2502)
                                  (u #x2502 "Item 1  " #x2502)
                                  (u #x2502 "Item 2  " #x2502)
                                  (u #x2514 (rep #x2500 8) #x2518))
                    (widget-buffer list 10 7))))

(test list-block
  (let ((list (make-list-widget '("Item 0" "Item 1" "Item 2")
                                :block (bordered-block :titles '("List")))))
    (assert-buffer= (lines-buffer (u #x250C "List" (rep #x2500 4) #x2510)
                                  (u #x2502 "Item 0  " #x2502)
                                  (u #x2502 "Item 1  " #x2502)
                                  (u #x2502 "Item 2  " #x2502)
                                  (u #x2502 "        " #x2502)
                                  (u #x2502 "        " #x2502)
                                  (u #x2514 (rep #x2500 8) #x2518))
                    (widget-buffer list 10 7))))

(test list-style
  (let ((list (make-list-widget '("Item 0" "Item 1" "Item 2") :style (style :fg :red))))
    (assert-buffer= (buffer-from-lines (mapcar #'red '("Item 0    " "Item 1    " "Item 2    "
                                                       "          " "          ")))
                    (widget-buffer list 10 5))))

(test list-highlight-symbol-and-style
  (let ((list (make-list-widget '("Item 0" "Item 1" "Item 2") :highlight-symbol ">>"
                                :highlight-style (style :fg :yellow)))
        (state (make-list-state)))
    (list-state-select state 1)
    (assert-buffer= (buffer-from-lines (list "  Item 0  " (yellow ">>Item 1  ") "  Item 2  "
                                             "          " "          "))
                    (stateful-buffer list state 10 5))))

(test list-highlight-symbol-style-and-style
  (let ((list (make-list-widget '("Item 0" "Item 1" "Item 2")
                                :highlight-symbol (bold (red (line ">>")))
                                :highlight-style (style :fg :yellow)))
        (state (make-list-state))
        (expected (buffer-from-lines (list "  Item 0  " (yellow ">>Item 1  ") "  Item 2  "
                                           "          " "          "))))
    (list-state-select state 1)
    (buffer-set-style expected (rect 0 1 2 1) (style :fg :red :add-modifier :bold))
    (assert-buffer= expected (stateful-buffer list state 10 5))))

(test list-highlight-spacing-default-when-selected
  (let ((list (make-list-widget '("Item 0" "Item 1" "Item 2") :highlight-symbol ">>")))
    ;; when not selected
    (assert-buffer= (lines-buffer "Item 0    " "Item 1    " "Item 2    " "          " "          ")
                    (stateful-buffer list (make-list-state) 10 5))
    ;; when selected
    (assert-buffer= (lines-buffer "  Item 0  " ">>Item 1  " "  Item 2  " "          " "          ")
                    (stateful-buffer list (make-list-state :selected 1) 10 5))))

(test list-highlight-spacing-always
  (let ((list (make-list-widget '("Item 0" "Item 1" "Item 2") :highlight-symbol ">>"
                                                              :highlight-spacing :always)))
    (assert-buffer= (lines-buffer "  Item 0  " "  Item 1  " "  Item 2  " "          " "          ")
                    (stateful-buffer list (make-list-state) 10 5))
    (assert-buffer= (lines-buffer "  Item 0  " ">>Item 1  " "  Item 2  " "          " "          ")
                    (stateful-buffer list (make-list-state :selected 1) 10 5))))

(test list-highlight-spacing-never
  (let ((list (make-list-widget '("Item 0" "Item 1" "Item 2") :highlight-symbol ">>"
                                                              :highlight-spacing :never)))
    (assert-buffer= (lines-buffer "Item 0    " "Item 1    " "Item 2    " "          " "          ")
                    (stateful-buffer list (make-list-state) 10 5))
    (assert-buffer= (lines-buffer "Item 0    " "Item 1    " "Item 2    " "          " "          ")
                    (stateful-buffer list (make-list-state :selected 1) 10 5))))

(test list-repeat-highlight-symbol
  (let ((list (make-list-widget (list (format nil "Item 0~%Line 2") "Item 1" "Item 2")
                                :highlight-symbol (bold (red (line ">>")))
                                :highlight-style (style :fg :yellow)
                                :repeat-highlight-symbol t))
        (state (make-list-state :selected 0))
        (expected (buffer-from-lines (list (yellow ">>Item 0  ") (yellow ">>Line 2  ")
                                           "  Item 1  " "  Item 2  " "          "))))
    (buffer-set-style expected (rect 0 0 2 2) (style :fg :red :add-modifier :bold))
    (assert-buffer= expected (stateful-buffer list state 10 5))))

(test list-direction
  (let ((items '("Item 0" "Item 1" "Item 2")))
    (assert-buffer= (lines-buffer "Item 0    " "Item 1    " "Item 2    " "          ")
                    (widget-buffer (make-list-widget items :direction :top-to-bottom) 10 4))
    (assert-buffer= (lines-buffer "          " "Item 2    " "Item 1    " "Item 0    ")
                    (widget-buffer (make-list-widget items :direction :bottom-to-top) 10 4))))

(test list-direction-with-selection-and-multi-line-items
  (let ((list (make-list-widget (list (format nil "A~%a") "B" "C") :direction :bottom-to-top
                                :highlight-symbol ">")))
    (assert-buffer= (lines-buffer "  " "C " "B " "A " "a ")
                    (stateful-buffer list (make-list-state) 2 5))
    (assert-buffer= (lines-buffer "  " " C" " B" ">A" " a")
                    (stateful-buffer list (make-list-state :selected 0) 2 5))))

(test list-truncate-items
  (let ((list (make-list-widget '("Item 0" "Item 1" "Item 2" "Item 3" "Item 4"))))
    (assert-buffer= (lines-buffer "Item 0    " "Item 1    " "Item 2    ")
                    (widget-buffer list 10 3))))

(test list-offset-renders-shifted
  (let ((list (make-list-widget '("Item 0" "Item 1" "Item 2" "Item 3" "Item 4" "Item 5" "Item 6")))
        (state (make-list-state :offset 3)))
    (assert-buffer= (lines-buffer "Item 3" "Item 4" "Item 5")
                    (stateful-buffer list state 6 3))))

(test list-long-lines
  (let ((items '("Item 0 with a very long line that will be truncated" "Item 1" "Item 2")))
    (do-cases ((selected expected)
               (nil '("Item 0 with a v" "Item 1         " "Item 2         "))
               (0 '(">>Item 0 with a" "  Item 1       " "  Item 2       ")))
      (assert-buffer= (buffer-from-lines expected)
                      (stateful-buffer (make-list-widget items :highlight-symbol ">>")
                                       (make-list-state :selected selected) 15 3)))))

(test list-selected-item-is-visible-when-offset-is-before-visible-range
  (let ((list (make-list-widget '("Item 0" "Item 1" "Item 2" "Item 3" "Item 4" "Item 5" "Item 6")
                                :highlight-symbol ">>"))
        (state (make-list-state :selected 1 :offset 3)))
    (assert-buffer= (lines-buffer ">>Item 1  " "  Item 2  " "  Item 3  ")
                    (stateful-buffer list state 10 3))
    (is (eql 1 (list-state-selected state)))
    (is (= 1 (list-state-offset state)) "did not scroll the selected item into view")))

(test list-selected-item-is-visible-when-offset-is-after-visible-range
  (let ((list (make-list-widget '("Item 0" "Item 1" "Item 2" "Item 3" "Item 4" "Item 5" "Item 6")
                                :highlight-symbol ">>"))
        (state (make-list-state :selected 6 :offset 3)))
    (assert-buffer= (lines-buffer "  Item 4  " "  Item 5  " ">>Item 6  ")
                    (stateful-buffer list state 10 3))
    (is (eql 6 (list-state-selected state)))
    (is (= 4 (list-state-offset state)) "did not scroll the selected item into view")))

(test list-with-alignment
  (let ((list (make-list-widget (list (line "Left" :alignment :left)
                                      (line "Center" :alignment :center)
                                      (line "Right" :alignment :right)))))
    (assert-buffer= (lines-buffer "Left      " "  Center  " "     Right" "")
                    (widget-buffer list 10 4))))

(test list-alignment-odd-and-even
  (flet ((case-of (width expected)
           (let ((list (make-list-widget (list (line "Odd" :alignment :left)
                                               (line "Even" :alignment :center)
                                               (line "Width" :alignment :right)))))
             (assert-buffer= (buffer-from-lines (append expected '("")))
                             (widget-buffer list width 4)))))
    (case-of 7 '("Odd    " " Even  " "  Width"))
    (case-of 6 '("Odd   " " Even " " Width"))
    (case-of 8 '("Odd     " "  Even  " "   Width"))))

(test list-alignment-zero-line-width
  (let ((list (make-list-widget (list (line "This line has zero width" :alignment :center)))))
    (assert-buffer= (lines-buffer "" "") (widget-buffer list 0 2))))

(test list-alignment-zero-area-width
  (let ((list (make-list-widget (list (line "Text" :alignment :left))))
        (buffer (buffer (rect 0 0 4 1))))
    (render list (rect 0 0 4 0) buffer)
    (assert-buffer= (lines-buffer "    ") buffer)))

(test list-alignment-line-and-width
  (assert-buffer= (lines-buffer "  Small   " "")
                  (widget-buffer (make-list-widget (list (line "Small" :alignment :center))) 10 2))
  (assert-buffer= (lines-buffer "Exact" "")
                  (widget-buffer (make-list-widget (list (line "Exact" :alignment :left))) 5 2))
  (assert-buffer= (lines-buffer "Large" "")
                  (widget-buffer (make-list-widget (list (line "Large line" :alignment :left)))
                                 5 2)))

(test list-with-padding
  (do-cases ((render-height offset padding selected expected)
             (4 2 0 2 '(">> Item 2 " "   Item 3 " "   Item 4 " "   Item 5 "))
             (4 2 1 2 '("   Item 1 " ">> Item 2 " "   Item 3 " "   Item 4 "))
             (4 1 1 4 '("   Item 2 " "   Item 3 " ">> Item 4 " "   Item 5 "))
             (4 1 2 4 '("   Item 2 " "   Item 3 " ">> Item 4 " "   Item 5 "))
             (5 2 0 3 '("   Item 2 " ">> Item 3 " "   Item 4 " "   Item 5 " "          "))
             (5 2 2 3 '("   Item 1 " "   Item 2 " ">> Item 3 " "   Item 4 " "   Item 5 "))
             (4 0 4 1 '("   Item 0 " ">> Item 1 " "   Item 2 " "   Item 3 ")))
    (let ((state (make-list-state))
          (list (make-list-widget *items-0-to-5* :scroll-padding padding
                                                 :highlight-symbol ">> ")))
      (setf (list-state-offset state) offset)
      (list-state-select state selected)
      (assert-buffer= (buffer-from-lines expected) (stateful-buffer list state 10 render-height)))))

(test list-padding-flicker
  (let ((state (make-list-state :offset 2 :selected 4))
        (list (make-list-widget '("Item 0" "Item 1" "Item 2" "Item 3" "Item 4" "Item 5" "Item 6"
                                  "Item 7")
                                :scroll-padding 3 :highlight-symbol ">> ")))
    (stateful-buffer list state 10 5)
    (let ((offset-after-render (list-state-offset state)))
      (stateful-buffer list state 10 5)
      (is (= offset-after-render (list-state-offset state))))))

(test list-padding-inconsistent-item-sizes
  (let ((state (make-list-state :offset 0 :selected 3))
        (list (make-list-widget (list "Item 0" "Item 1" "Item 2" "Item 3"
                                      (format nil "Item 4~%Test~%Test") "Item 5")
                                :scroll-padding 1 :highlight-symbol ">> ")))
    (assert-buffer= (lines-buffer "   Item 1 " "   Item 2 " ">> Item 3 ")
                    (stateful-buffer list state 10 3))))

(test list-padding-offset-pushback-break
  (let ((state (make-list-state :selected 2))
        (list (make-list-widget (list (format nil "Item 0~%Test~%Test") "Item 1" "Item 2" "Item 3")
                                :scroll-padding 2 :highlight-symbol ">> ")))
    (setf (list-state-offset state) 1)
    (assert-buffer= (lines-buffer "   Item 1 " ">> Item 2 " "   Item 3 " "          ")
                    (stateful-buffer list state 10 4))))

(test list-highlight-symbol-overflow
  (do-cases ((symbol item expected)
             (">>>>" "Item1" ">>>>Item1 ")
             (">>>>>" "Item1" ">>>>>Item1")
             (">>>>>>" "Item1" ">>>>>>Item"))
    (let ((list (make-list-widget (list item) :highlight-symbol symbol)))
      (assert-buffer= (lines-buffer expected)
                      (stateful-buffer list (make-list-state :selected 0) 10 1)))))

;;; Things Ratatui does not test

(defun reference-items-bounds (heights selected offset max-height padding)
  "A literal port of Ratatui's List::get_items_bounds, with the height of every item in the
vector HEIGHTS. The function under test finds the same bounds without moving them item by item."
  (let* ((count (length heights))
         (last-valid (max 0 (1- count)))
         (offset (min offset last-valid))
         (first-visible offset)
         (last-visible offset)
         (height-from-offset 0))
    (loop for index from offset below count
          do (when (> (+ height-from-offset (aref heights index)) max-height)
               (return))
             (incf height-from-offset (aref heights index))
             (incf last-visible))
    (let ((index-to-display
            (or (when selected
                  (let ((selected (min selected last-valid))
                        (padding padding))
                    (loop while (> padding 0)
                          do (let ((around 0))
                               (loop for index from (max 0 (- selected padding))
                                       to (min last-valid (+ selected padding))
                                     do (incf around (aref heights index)))
                               (when (<= around max-height) (return))
                               (decf padding)))
                    (min last-valid
                         (cond ((>= (min (+ selected padding) last-valid) last-visible)
                                (+ selected padding))
                               ((< (max 0 (- selected padding)) first-visible)
                                (max 0 (- selected padding)))
                               (t selected)))))
                offset)))
      (loop while (>= index-to-display last-visible)
            do (incf height-from-offset (aref heights last-visible))
               (incf last-visible)
               (loop while (> height-from-offset max-height)
                     do (decf height-from-offset (aref heights first-visible))
                        (incf first-visible)))
      (loop while (< index-to-display first-visible)
            do (decf first-visible)
               (incf height-from-offset (aref heights first-visible))
               (loop while (> height-from-offset max-height)
                     do (decf last-visible)
                        (decf height-from-offset (aref heights last-visible)))))
    (list first-visible last-visible)))

(test list-bounds-agree-with-the-item-by-item-algorithm
  (let ((next (make-pseudo-random 4242)))
    (dotimes (i 3000)
      (let* ((count (1+ (funcall next 12)))
             (heights (coerce (loop repeat count collect (funcall next 4)) 'vector))
             (selected (if (zerop (funcall next 4)) nil (funcall next (+ count 3))))
             (offset (funcall next (+ count 3)))
             (max-height (1+ (funcall next 8)))
             (padding (funcall next 5))
             (list (make-list-widget
                    (map 'list (lambda (height)
                                 (make-list-item (text (loop repeat height collect "x"))))
                         heights)
                    :scroll-padding padding)))
        (is (equal (reference-items-bounds heights selected offset max-height padding)
                   (multiple-value-list
                    (tuilisp::list-items-bounds list selected offset max-height)))
            "heights ~S selected ~S offset ~S max-height ~S padding ~S"
            heights selected offset max-height padding)))))

(defun poisoned-items (count visible-ranges)
  "A vector of COUNT items that are strings inside VISIBLE-RANGES, a list of (START END), and a
keyword, which cannot be turned into an item, outside them."
  (let ((items (make-array count :initial-element :poison)))
    (loop for (start end) in visible-ranges
          do (loop for i from start below end
                   do (setf (svref items i) (format nil "Item ~D" i))))
    items))

(test list-only-measures-the-items-near-the-visible-ones
  ;; The items that are not near the offset or the selection are not made into texts, so
  ;; rendering a list of 100000 items costs as much as one of 10.
  (let ((list (make-list-widget (poisoned-items 100000 '((50000 50011) (99980 100000)))
                                :highlight-symbol ">"))
        (state (make-list-state :offset 50000 :selected 99999)))
    (assert-buffer= (lines-buffer " Item 99990" " Item 99991" " Item 99992" " Item 99993"
                                  " Item 99994" " Item 99995" " Item 99996" " Item 99997"
                                  " Item 99998" ">Item 99999")
                    (stateful-buffer list state 11 10))
    (is (= 99990 (list-state-offset state))))
  ;; the offset is far below the selection
  (let ((list (make-list-widget (poisoned-items 100000 '((10 20) (99990 100000)))))
        (state (make-list-state :offset 99990 :selected 10)))
    (assert-buffer= (lines-buffer "Item 10" "Item 11" "Item 12")
                    (stateful-buffer list state 7 3))
    (is (= 10 (list-state-offset state))))
  ;; select-last, with the state not yet corrected
  (let ((list (make-list-widget (poisoned-items 100000 '((0 4) (99996 100000)))))
        (state (make-list-state)))
    (list-state-select-last state)
    (stateful-buffer list state 10 3)
    (is (= 99999 (list-state-selected state)))
    (is (= 99997 (list-state-offset state)))))

(test list-with-a-selection-past-the-end-is-brought-back
  (let ((list (make-list-widget '("a" "b" "c")))
        (state (make-list-state :selected 10 :offset 10)))
    (stateful-buffer list state 3 2)
    (is (= 2 (list-state-selected state)))
    (is (= 2 (list-state-offset state)))))

(test list-with-an-item-taller-than-the-area
  (let ((list (make-list-widget (list "a" (format nil "b~%b~%b") "c")))
        (state (make-list-state :selected 1)))
    (assert-buffer= (lines-buffer "  " "  ") (stateful-buffer list state 2 2))))
