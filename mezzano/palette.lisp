;;;; mezzano/palette.lisp
;;;;
;;;; Turning cell colors and modifiers into pixel values. Pure Lisp: nothing here touches
;;;; Mezzano, so the host test suite can check it.

(in-package #:tuilisp-mezzano)

(defparameter *default-foreground* '(204 204 204)
  "The RGB of the color a cell has when its foreground is :RESET.")

(defparameter *default-background* '(30 30 30)
  "The RGB of the color a cell has when its background is :RESET.")

(defparameter *ansi-colors*
  #((0 0 0) (205 49 49) (13 188 121) (229 229 16) (36 114 200) (188 63 188) (17 168 205)
    (229 229 229) (102 102 102) (241 76 76) (35 209 139) (245 245 67) (59 142 234)
    (214 112 214) (41 184 219) (255 255 255))
  "The 16 terminal colors in the order of *COLOR-NAMES*, which is also that of the first 16
indexed colors.")

(defparameter *color-names*
  '(:black :red :green :yellow :blue :magenta :cyan :gray :dark-gray :light-red :light-green
    :light-yellow :light-blue :light-magenta :light-cyan :white)
  "The named colors other than :RESET, in the order of *ANSI-COLORS*.")

(defparameter *cube-levels* #(0 95 135 175 215 255)
  "The intensities along each axis of the 6x6x6 color cube of the 256-color palette.")

(defun indexed-rgb (index)
  "The RGB list of entry INDEX of the 256-color palette."
  (cond ((< index 16) (svref *ansi-colors* index))
        ((< index 232)
         (let ((n (- index 16)))
           (list (svref *cube-levels* (floor n 36))
                 (svref *cube-levels* (mod (floor n 6) 6))
                 (svref *cube-levels* (mod n 6)))))
        (t (let ((level (+ 8 (* 10 (- index 232)))))
             (list level level level)))))

(defun color-rgb (color default)
  "The red, green and blue of COLOR as three values from 0 to 255. :RESET gives DEFAULT, a list
of the three."
  (destructuring-bind (r g b)
      (etypecase color
        (keyword (if (eq color :reset)
                     default
                     (svref *ansi-colors* (position color *color-names*))))
        (rgb (list (rgb-r color) (rgb-g color) (rgb-b color)))
        (indexed (indexed-rgb (indexed-index color))))
    (values r g b)))

(defun argb (r g b)
  "An opaque pixel value, as Mezzano stores colors: #xAARRGGBB."
  (logior #xFF000000 (ash r 16) (ash g 8) b))

(defun blend-channel (from to)
  (round (+ from to) 2))

(defun cell-pixels (cell)
  "The pixel values a backend draws CELL with, as three values: foreground, background and
underline. Reversed cells swap their colors, dim ones mix the foreground halfway into the
background and hidden ones draw the foreground as the background. Blinking is ignored."
  (let ((modifier (cell-modifier cell)))
    (flet ((rgb-list (color default)
             (multiple-value-list (color-rgb color default))))
      (let ((fg (rgb-list (cell-fg cell) *default-foreground*))
            (bg (rgb-list (cell-bg cell) *default-background*)))
        (when (logtest modifier (modifier :reversed))
          (rotatef fg bg))
        (when (logtest modifier (modifier :dim))
          (setf fg (mapcar #'blend-channel fg bg)))
        (let ((underline (if (eq (cell-underline-color cell) :reset)
                             fg
                             (rgb-list (cell-underline-color cell) *default-foreground*))))
          (values (apply #'argb (if (logtest modifier (modifier :hidden)) bg fg))
                  (apply #'argb bg)
                  (apply #'argb underline)))))))
