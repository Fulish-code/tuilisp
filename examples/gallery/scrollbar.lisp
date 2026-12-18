;;;; examples/gallery/scrollbar.lisp
;;;;
;;;; Port of Ratatui's examples/apps/scrollbar: the same long text four times, each with a
;;;; scrollbar of another kind (vertical with arrows, vertical on the left without arrows or
;;;; track, horizontal with a begin arrow and a custom thumb, horizontal with a custom thumb and
;;;; track). h j k l or the arrow keys scroll, q quits.
;;;;
;;;; What differs: the masked password line is built with MASKED, and the scroll positions are
;;;; kept in the scrollbar states themselves instead of next to them. The custom thumb of the
;;;; first horizontal bar is a plain heavy line, so it renders in a terminal without the
;;;; "Symbols for Legacy Computing" block.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-app")' --load examples/gallery/scrollbar.lisp \
;;;;        --eval '(tuilisp-gallery-scrollbar:main)' --eval '(quit)'

(defpackage #:tuilisp-gallery-scrollbar
  (:use #:cl #:tuilisp)
  (:export #:main #:scrollbars))

(in-package #:tuilisp-gallery-scrollbar)

(defparameter *long-chunk*
  "Veeeeeeeeeeeeeeeery    loooooooooooooooooong   striiiiiiiiiiiiiiiiiiiiiiiiiing.   ")

(defun long-line (width)
  "The long line of the text, enough to be wider than WIDTH."
  (apply #'concatenate 'string
         (loop repeat (+ 4 (floor width (length *long-chunk*))) collect *long-chunk*)))

(defun sample-lines (long)
  "The lines of the text that every panel shows."
  (loop repeat 2
        append (list (line "This is a line ")
                     (line (red "This is a line   "))
                     (line (on-dark-gray "This is a line"))
                     (line (crossed-out "This is a longer line"))
                     (line long)
                     (line (reset-style "This is a line"))
                     (line (list (span "Masked text: ")
                                 (span (masked "password" #\*) (style :fg :red)))))))

(defun panel (title text scroll)
  "A paragraph of TEXT scrolled to SCROLL, a (rows columns) list, in a gray block with TITLE."
  (paragraph text :style (style :fg :gray) :scroll scroll
                  :block (bordered-block :style (style :fg :gray) :titles (list (bold title)))))

(define-app scrollbars
    ((vertical (make-scrollbar-state 14))
     (horizontal (make-scrollbar-state 0)))
  (:minimum-size 40 15)
  (:update (state message)
    (flet ((scroll (bar delta)
             (setf (scrollbar-state-position bar)
                   (max 0 (+ (scrollbar-state-position bar) delta)))))
      (key-case message
        (#\q :quit)
        ((#\j :down) (scroll vertical 1))
        ((#\k :up) (scroll vertical -1))
        ((#\h :left) (scroll horizontal -1))
        ((#\l :right) (scroll horizontal 1)))))
  (:view (state frame)
    (let* ((area (frame-area frame))
           (long (long-line (rect-width area)))
           (text (sample-lines long))
           (row (scrollbar-state-position vertical))
           (column (scrollbar-state-position horizontal)))
      (setf (scrollbar-state-content-length horizontal) (length long))
      (with-layout (:vertical (:min 1) (:percentage 25) (:percentage 25) (:percentage 25)
                              (:percentage 25) :in area)
          (title panel-1 panel-2 panel-3 panel-4)
        (render-widget frame (make-block :titles (list (bold "Use h j k l or the arrow keys to scroll "))
                                         :titles-alignment :center)
                       title)
        (render-widget frame (panel "Vertical scrollbar with arrows" text (list row 0)) panel-1)
        (render-stateful-widget frame (make-scrollbar :vertical-right :begin-symbol "↑" :end-symbol "↓")
                                panel-1 vertical)
        (render-widget frame (panel "Vertical scrollbar without arrows, without track symbol and mirrored"
                                    text (list row 0))
                       panel-2)
        (render-stateful-widget frame (make-scrollbar :vertical-left :symbols +scrollbar-vertical+
                                                      :begin-symbol nil :track-symbol nil :end-symbol nil)
                                (rect-inner panel-2 (margin 0 1)) vertical)
        (render-widget frame (panel "Horizontal scrollbar with only begin arrow & custom thumb symbol"
                                    text (list 0 column))
                       panel-3)
        (render-stateful-widget frame (make-scrollbar :horizontal-bottom :thumb-symbol "━" :end-symbol nil)
                                (rect-inner panel-3 (margin 1 0)) horizontal)
        (render-widget frame (panel "Horizontal scrollbar without arrows & custom thumb and track symbol"
                                    text (list 0 column))
                       panel-4)
        (render-stateful-widget frame (make-scrollbar :horizontal-bottom :thumb-symbol "░"
                                                      :track-symbol "─")
                                (rect-inner panel-4 (margin 1 0)) horizontal)))))

(defun main ()
  "Run the scrollbar example on the terminal."
  (tuilisp-app:run-app 'scrollbars))
