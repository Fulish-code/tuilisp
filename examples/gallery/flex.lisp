;;;; examples/gallery/flex.lisp
;;;;
;;;; Port of Ratatui's examples/apps/flex (the constraint and flex explorer): a tab for each Flex
;;;; mode, and under it a list of examples, each a row of blocks laid out by a set of constraints,
;;;; labelled with the constraint and the width it got. Left/right (or Tab) change the flex mode,
;;;; up/down scroll, + and - change the spacing, q quits.
;;;;
;;;; What differs: the original renders all examples into a tall off-screen buffer and copies the
;;;; visible rows. Here the examples are drawn straight into the frame at their row minus the scroll
;;;; offset, and the ones that do not fit are skipped. The solver is the same (a port of kasuari),
;;;; called through LAYOUT and SPLIT, so the widths are Ratatui's. The scrollbar is left out.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-app")' --load examples/gallery/flex.lisp \
;;;;        --eval '(tuilisp-gallery-flex:main)' --eval '(quit)'

(defpackage #:tuilisp-gallery-flex
  (:use #:cl #:tuilisp)
  (:export #:main #:flex-explorer #:example-widths))

(in-package #:tuilisp-gallery-flex)

(defparameter *flex-modes*
  '(:legacy :start :center :end :space-evenly :space-between :space-around))

(defparameter *examples*
  '(("Min(u16) takes any excess space always"
     ((:length 10) (:min 10) (:max 10) (:percentage 10) (:ratio 1 10)))
    ("Fill(u16) takes any excess space always"
     ((:length 20) (:percentage 20) (:ratio 1 5) (:fill 1)))
    ("Here's all constraints in one line"
     ((:length 10) (:min 10) (:max 10) (:percentage 10) (:ratio 1 10) (:fill 1)))
    ("Min grows always but also allows Fill to grow"
     ((:percentage 50) (:fill 1) (:fill 2) (:min 50)))
    ("In Legacy, the last constraint of lowest priority takes excess space"
     ((:length 20) (:length 20) (:percentage 20)))
    ("A lowest priority constraint will be broken before a high priority constraint"
     ((:ratio 1 4) (:percentage 20)))
    ("Length is higher priority than Percentage"
     ((:percentage 20) (:length 10)))
    ("Min/Max is higher priority than Length"
     ((:length 10) (:max 20)))
    ("Fill is the lowest priority and will fill any excess space"
     ((:fill 1) (:ratio 1 4)))
    ("Fill can be used to scale proportionally with other Fill blocks"
     ((:fill 1) (:percentage 20) (:fill 2)))
    ("Fill(0) collapses if there are other non-zero Fill constraints"
     ((:fill 0) (:fill 0) (:fill 1))))
  "A description and the constraints of each example.")

(defparameter *example-height* 5
  "Rows of an example: its description and the blocks, a spacing row between examples.")

(defun example-widths (constraints flex spacing width)
  "The widths that the CONSTRAINTS get in WIDTH columns with FLEX and SPACING."
  (mapcar #'rect-width
          (split (layout :horizontal constraints :flex flex :spacing spacing)
                 (rect 0 0 width 1))))

(defun color-for (constraint)
  "The color of the block of CONSTRAINT: one per kind, as in the original."
  (tailwind (ecase (first constraint)
              (:length :slate) (:percentage :indigo) (:ratio :emerald) (:min :red)
              (:max :amber) (:fill :sky))
            700))

(define-widget example-row ((constraints '()) (flex :start) (spacing 0) (description ""))
  (:render (area buffer)
    (with-layout (:vertical 1 3 :in area) (title blocks)
      (buffer-set-string buffer (rect-x title) (rect-y title) description (style :fg :dark-gray))
      (loop for constraint in constraints
            for rect in (split (layout :horizontal constraints :flex flex :spacing spacing) blocks)
            do (render (paragraph (list (constraint-string constraint)
                                        (format nil "~D" (rect-width rect)))
                                  :alignment :center
                                  :style (style :fg :white :bg (color-for constraint))
                                  :block (bordered-block))
                       rect buffer)))))

(define-app flex-explorer
    ((tab 0)
     (scroll 0)
     (spacing 0))
  (:minimum-size 40 12)
  (:update (state message)
    (let ((tabs (length *flex-modes*)))
      (key-case message
        (#\q :quit)
        ((:right #\l :tab) (setf tab (mod (1+ tab) tabs)))
        ((:left #\h) (setf tab (mod (1- tab) tabs)))
        ((:down #\j) (setf scroll (min (1- (length *examples*)) (1+ scroll))))
        ((:up #\k) (setf scroll (max 0 (1- scroll))))
        ((#\+ #\=) (setf spacing (min 8 (1+ spacing))))
        (#\- (setf spacing (max 0 (1- spacing)))))))
  (:view (state frame)
    (let ((flex (nth tab *flex-modes*)))
      (with-layout (:vertical 3 (:fill 1) 1 :in frame) (tabs-area body footer)
        (render-widget frame
                       (make-tabs (mapcar (lambda (mode) (string-capitalize (substitute #\Space #\- (symbol-name mode))))
                                          *flex-modes*)
                                  :selected tab
                                  :block (bordered-block :titles (list (format nil "Flex Layouts, spacing ~D" spacing))))
                       tabs-area)
        (render-widget frame
                       (make-block :titles (list (line "left/right flex   up/down scroll   +/- spacing   q quit"
                                                       :style (style :fg :dark-gray))))
                       footer)
        (loop for (description constraints) in (nthcdr scroll *examples*)
              for row from (rect-y body) by *example-height*
              while (<= (+ row 4) (rect-bottom body))
              do (render-widget frame
                                (make-example-row :constraints constraints :flex flex :spacing spacing
                                                  :description description)
                                (rect (rect-x body) row (rect-width body) 4)))))))

(defun main ()
  "Run the flex explorer on the terminal."
  (tuilisp-app:run-app 'flex-explorer))
