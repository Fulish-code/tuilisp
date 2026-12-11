;;;; examples/showcase-mezzano.lisp
;;;;
;;;; A page that shows what the Mezzano backend draws: the 16 named colors, the 256-color
;;;; palette, RGB, every modifier, wide and combining characters. Any key closes it.
;;;;
;;;;   (load "examples/showcase-mezzano.lisp")
;;;;   (tuilisp-showcase:main)

(defpackage #:tuilisp-showcase
  (:use #:cl #:tuilisp)
  (:export #:main #:render-page))

(in-package #:tuilisp-showcase)

(defparameter *colors*
  '(:black :red :green :yellow :blue :magenta :cyan :gray :dark-gray :light-red :light-green
    :light-yellow :light-blue :light-magenta :light-cyan :white))

(defparameter *modifiers*
  '(:bold :dim :italic :underlined :reversed :crossed-out :hidden))

(defun chars (&rest codes)
  "A string of the characters with CODES; the page stays ASCII so that any loader reads it."
  (map 'string #'code-char codes))

(defun put (buffer x y text &rest style)
  (buffer-set-string buffer x y text (apply #'style style)))

(defun render-page (frame)
  (let ((buffer (frame-buffer frame)))
    (put buffer 1 0 "TUILISP on Mezzano" :fg :white :add-modifier :bold)
    ;; named colors: as foreground, then as background
    (loop for color in *colors* for i from 0
          do (put buffer (+ 1 (* i 4)) 2 "Abc" :fg color)
             (put buffer (+ 1 (* i 4)) 3 "   " :bg color))
    ;; the 256-color palette: the 6x6x6 cube, then the grays
    (dotimes (row 6)
      (dotimes (column 36)
        (put buffer (+ 1 column) (+ 5 row) " " :bg (indexed (+ 16 (* row 36) column)))))
    (dotimes (i 24)
      (put buffer (+ 1 i) 11 " " :bg (indexed (+ 232 i))))
    ;; a truecolor ramp
    (dotimes (i 64)
      (put buffer (+ 1 i) 13 " " :bg (rgb (* i 4) (- 255 (* i 4)) 128)))
    ;; modifiers
    (loop for modifier in *modifiers* for i from 0
          do (put buffer (+ 1 (* i 11)) 15 (string-downcase (symbol-name modifier))
                  :fg :light-green :add-modifier modifier))
    (put buffer 1 16 "bold italic" :fg :light-cyan :add-modifier '(:bold :italic))
    (put buffer 14 16 "underline in red" :fg :light-yellow :add-modifier :underlined
         :underline-color :red)
    (put buffer 32 16 "on blue, reversed" :fg :white :bg :blue :add-modifier :reversed)
    ;; wide, combining and box characters
    (put buffer 1 18 (chars #x65E5 #x672C #x8A9E)
         :fg :light-red)
    (put buffer 9 18 (chars #x4E2D #x6587)
         :fg :light-magenta)
    (put buffer 15 18 (chars #xD55C #xAD6D #xC5B4)
         :fg :light-cyan)
    (put buffer 23 18 (chars #xFF71 #xFF72 #xFF73)
         :fg :light-yellow)
    (put buffer 29 18 (chars #x65 #x301 #x6F #x308) :fg :white)
    (put buffer 35 18 (chars #x250C #x2500 #x2510 #x2502 #x2514 #x2518 #x2588 #x2593 #x2592 #x2591)
         :fg :gray)
    (put buffer 1 19 "|日本語|中文|한국어|" :fg :white)
    (put buffer 1 20 "|abcdefg|hijklmn|" :fg :dark-gray)
    ;; a box: the lines of its sides should meet
    (put buffer 55 18 (chars #x250C #x2500 #x2500 #x2500 #x2500 #x2510) :fg :gray)
    (dotimes (i 2)
      (put buffer 55 (+ 19 i) (chars #x2502 #x20 #x20 #x20 #x20 #x2502) :fg :gray))
    (put buffer 55 21 (chars #x2514 #x2500 #x2500 #x2500 #x2500 #x2518) :fg :gray)
    (put buffer 1 22 "any key closes this window" :fg :dark-gray)
    (set-cursor-position frame 27 22)))

(defun main ()
  (tuilisp-mezzano:with-mezzano-terminal (terminal :title "TUILISP showcase" :columns 72 :rows 24
                                                   :events events)
    (handler-case
        (loop (draw terminal #'render-page)
              (let ((event (read-event events)))
                (when (and (key-event-p event) (eq (key-event-kind event) :press))
                  (return))))
      (event-source-closed () nil))))
