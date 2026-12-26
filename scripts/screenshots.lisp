;;;; scripts/screenshots.lisp
;;;;
;;;; Draw some of the examples on the test backend and write each screen as an SVG picture in
;;;; docs/images/, the pictures of the README. Only the core system is needed (no Quicklisp, no
;;;; terminal), and the output depends only on the code: the same sources give the same bytes.
;;;;
;;;;   sbcl --non-interactive --load scripts/screenshots.lisp
;;;;
;;;; The SVG does not depend on the fonts of the reader for its layout: every run of text has its
;;;; position and its length, and box-drawing characters, block elements, braille and a few other
;;;; symbols are drawn as shapes, so that they have no gaps.

(require "asdf")

(defpackage #:tuilisp-screenshots
  (:use #:cl))

(in-package #:tuilisp-screenshots)

(defparameter *root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))

(push *root* (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF")))
(funcall (find-symbol "LOAD-SYSTEM" "ASDF") "tuilisp")

;;; The examples name TUILISP-APP:RUN-APP in their MAIN functions, which are not called here. An
;;; empty package of that name lets them be read without loading the terminal backend.
(unless (find-package "TUILISP-APP")
  (let ((run-app (intern "RUN-APP" (make-package "TUILISP-APP" :use '()))))
    (export run-app "TUILISP-APP")
    (setf (fdefinition run-app)
          (lambda (&rest arguments)
            (declare (ignore arguments))
            (error "Load tuilisp-app to run an example.")))))

;;; Sizes, in SVG units

(defconstant +cw+ 8 "Width of a cell.")
(defconstant +ch+ 16 "Height of a cell.")
(defconstant +pad+ 12 "Space around the screen inside the window.")
(defconstant +bar+ 30 "Height of the title bar of the window.")

;;; Colors

(defparameter *background* #x15171e)
(defparameter *foreground* #xc9d1e3)

(defparameter *palette*
  '((:black . #x2a2e3a) (:red . #xe5566d) (:green . #x8cc265) (:yellow . #xe2b45f)
    (:blue . #x5b8def) (:magenta . #xc277dd) (:cyan . #x42b9c5) (:gray . #xaab2c5)
    (:dark-gray . #x646c82) (:light-red . #xff7a8a) (:light-green . #xa9dc86)
    (:light-yellow . #xf8d675) (:light-blue . #x82aaff) (:light-magenta . #xdf9cf3)
    (:light-cyan . #x6fe0ea) (:white . #xf1f4fb)))

(defun rgb-value (r g b)
  (+ (* r 65536) (* g 256) b))

(defun indexed-value (index)
  (cond ((< index 16)
         ;; The order of the first sixteen entries of the 256-color palette.
         (cdr (assoc (nth index '(:black :red :green :yellow :blue :magenta :cyan :gray :dark-gray
                                   :light-red :light-green :light-yellow :light-blue
                                   :light-magenta :light-cyan :white))
                     *palette*)))
        ((< index 232)
         (multiple-value-bind (red rest) (floor (- index 16) 36)
           (multiple-value-bind (green blue) (floor rest 6)
             (flet ((level (n) (if (zerop n) 0 (+ 55 (* 40 n)))))
               (rgb-value (level red) (level green) (level blue))))))
        (t (let ((v (+ 8 (* 10 (- index 232)))))
             (rgb-value v v v)))))

(defun color-value (color default)
  "COLOR as a number #xRRGGBB; DEFAULT for :RESET."
  (cond ((eq color :reset) default)
        ((keywordp color) (cdr (assoc color *palette*)))
        ((tuilisp:rgb-p color)
         (rgb-value (tuilisp:rgb-r color) (tuilisp:rgb-g color) (tuilisp:rgb-b color)))
        (t (indexed-value (tuilisp:indexed-index color)))))

(defun mix (a b amount)
  "The color AMOUNT (from 0 to 1) of the way from A to B."
  (flet ((channel (shift)
           (let ((x (ldb (byte 8 shift) a))
                 (y (ldb (byte 8 shift) b)))
             (ash (round (+ x (* amount (- y x)))) shift))))
    (+ (channel 16) (channel 8) (channel 0))))

(defun hex (color)
  (string-downcase (format nil "#~6,'0X" color)))

;;; Writing numbers and text

(defun num (n)
  "The rational N with at most two decimals, the same in every implementation."
  (let ((hundredths (round (* n 100))))
    (multiple-value-bind (whole part) (floor (abs hundredths) 100)
      (format nil "~:[~;-~]~D~:[.~2,'0D~;~*~]" (minusp hundredths) whole (zerop part) part))))

(defun escape (string)
  "STRING as XML text in ASCII."
  (with-output-to-string (out)
    (loop for char across string
          for code = (char-code char)
          do (cond ((char= char #\&) (write-string "&amp;" out))
                   ((char= char #\<) (write-string "&lt;" out))
                   ((char= char #\>) (write-string "&gt;" out))
                   ((< 31 code 127) (write-char char out))
                   ((> code 127) (format out "&#x~X;" code))))))

;;; The picture: shapes collected by color

(defstruct picture
  (backgrounds '())     ; alist of color to a list of rectangles (x y width height)
  (rects '())           ; the same, for the shapes drawn with the foreground color
  (dots '())            ; alist of (color . diameter) to a list of points (x y)
  (curves '())          ; alist of color to a list of path strings
  (texts '()))          ; alist of (color bold italic) to a list of elements

(defmacro collect-in (value key place)
  "Add VALUE to the list of KEY in the alist PLACE, keeping the keys in the order they came."
  (let ((k (gensym)) (v (gensym)) (entry (gensym)))
    `(let* ((,v ,value)
            (,k ,key)
            (,entry (assoc ,k ,place :test #'equal)))
       (if ,entry
           (push ,v (cdr ,entry))
           (setf ,place (append ,place (list (list ,k ,v))))))))

(defun add-rect (picture color x y width height)
  (collect-in (list x y width height) color (picture-rects picture)))

(defun add-dot (picture color diameter x y)
  (collect-in (list x y) (cons color diameter) (picture-dots picture)))

;;; Box-drawing characters

(defun dash-count (style)
  (let ((name (symbol-name style)))
    (cond ((search "DOUBLE-DASH" name) 2)
          ((search "TRIPLE-DASH" name) 3)
          ((search "QUADRUPLE-DASH" name) 4))))

(defun thickness (style)
  (cond ((eq style :nothing) 0)
        ((or (eq style :thick) (search "THICK" (symbol-name style))) 3)
        (t 1)))

(defun draw-arms (picture color x y arms)
  "Draw the box-drawing character with the line styles ARMS (right up left down) in the cell at
X, Y. Light lines are centred 3.5 units from the left and 7.5 from the top of the cell."
  (destructuring-bind (right up left down) arms
    (let ((cx (+ x 7/2))
          (cy (+ y 15/2)))
      (labels ((segment (horizontal from to offset width)
                 ;; A line from FROM to TO along one axis, centred at OFFSET on the other.
                 (let ((start (min from to))
                       (length (abs (- to from))))
                   (if horizontal
                       (add-rect picture color start (- offset (/ width 2)) length width)
                       (add-rect picture color (- offset (/ width 2)) start width length))))
               (arm (style horizontal edge direction low-side high-side)
                 ;; DIRECTION is +1 if the arm goes to greater coordinates, LOW-SIDE and
                 ;; HIGH-SIDE are the styles of the two perpendicular arms.
                 (unless (eq style :nothing)
                   (let ((center (if horizontal cx cy))
                         (cross (if horizontal cy cx)))
                     (cond
                       ((eq style :double)
                        (dolist (side '(-1 1))
                          (let* ((same (if (minusp side) low-side high-side))
                                 (other (if (minusp side) high-side low-side))
                                 (end (cond ((eq same :double) (+ center (* direction 1)))
                                            ((eq other :double) (- center (* direction 2)))
                                            (t center))))
                            (segment horizontal end edge (+ cross (* side 3/2)) 1))))
                       ((dash-count style)
                        (let* ((n (dash-count style))
                               (size (if horizontal +cw+ +ch+))
                               (start (- edge (if (plusp direction) (/ size 2) 0)))
                               (step (/ size n)))
                          (loop for i below n
                                for from = (+ (if horizontal x y) (* i step))
                                when (<= start from (+ start (/ size 2) -1/2))
                                  do (segment horizontal from (+ from (* step 2/3)) cross
                                              (thickness style)))))
                       (t
                        (let ((reach (/ (max (thickness low-side) (thickness high-side) 1) 2)))
                          (segment horizontal (- center (* direction reach)) edge cross
                                   (thickness style)))))))))
        (arm right t (+ x +cw+) 1 up down)
        (arm left t x -1 up down)
        (arm down nil (+ y +ch+) 1 left right)
        (arm up nil y -1 left right)))))

(defun draw-rounded (picture color x y code)
  "Draw one of the four rounded corners, U+256D to U+2570."
  (let* ((cx (+ x 7/2))
         (cy (+ y 15/2))
         (right (member code '(#x256D #x2570)))
         (down (member code '(#x256D #x256E)))
         (ex (if right (+ x +cw+) x))
         (ey (if down (+ y +ch+) y))
         (r 7/2))
    (collect-in (format nil "M~A ~AV~AQ~A ~A ~A ~AH~A"
                        (num cx) (num ey) (num (if down (+ cy r) (- cy r)))
                        (num cx) (num cy) (num (if right (+ cx r) (- cx r))) (num cy) (num ex))
                color (picture-curves picture))))

;;; Block elements, braille and other symbols

(defun draw-block-element (picture color back x y code)
  "Draw the block element CODE (U+2580 to U+259F)."
  (flet ((part (left top width height &optional (fill color))
           ;; In eighths of the cell.
           (add-rect picture fill (+ x (* left (/ +cw+ 8))) (+ y (* top (/ +ch+ 8)))
                     (* width (/ +cw+ 8)) (* height (/ +ch+ 8)))))
    (cond ((= code #x2580) (part 0 0 8 4))
          ((<= #x2581 code #x2588)
           (let ((n (- code #x2580))) (part 0 (- 8 n) 8 n)))
          ((<= #x2589 code #x258F) (part 0 0 (- #x2590 code) 8))
          ((= code #x2590) (part 4 0 4 8))
          ((<= #x2591 code #x2593)
           (part 0 0 8 8 (mix back color (* 1/4 (- code #x2590)))))
          ((= code #x2594) (part 0 0 8 1))
          ((= code #x2595) (part 7 0 1 8))
          (t (let ((mask (nth (- code #x2596) '(4 8 1 13 9 7 11 2 6 14))))
               (when (logtest mask 1) (part 0 0 4 4))
               (when (logtest mask 2) (part 4 0 4 4))
               (when (logtest mask 4) (part 0 4 4 4))
               (when (logtest mask 8) (part 4 4 4 4)))))))

(defun draw-braille (picture color x y code)
  (loop for (dx dy) in '((0 0) (0 1) (0 2) (1 0) (1 1) (1 2) (0 3) (1 3))
        for bit from 0
        when (logbitp bit (- code #x2800))
          do (add-dot picture color 3 (+ x 2 (* 4 dx)) (+ y 2 (* 4 dy)))))

(defun draw-triangle (picture color x y code)
  (let ((points (case code
                  (#x25B2 '((4 4) (7 11) (1 11)))          ; up
                  (#x25BC '((4 12) (1 5) (7 5)))           ; down
                  (#x25C4 '((1 8) (7 4) (7 12)))           ; left
                  (#x25BA '((7 8) (1 12) (1 4))))))        ; right
    (collect-in (format nil "M~{~A ~A~^L~}Z"
                        (loop for (px py) in points
                              collect (num (+ x px))
                              collect (num (+ y py))))
                (list :fill color) (picture-curves picture))))

(defun draw-shape (picture symbol color back x y)
  "Draw SYMBOL as a shape and return true, or return NIL if it has to be written as text."
  (when (= (length symbol) 1)
    (let* ((code (char-code (char symbol 0)))
           (arms (tuilisp::border-symbol-arms symbol)))
      (cond ((<= #x256D code #x2570) (draw-rounded picture color x y code) t)
            (arms (draw-arms picture color x y arms) t)
            ((<= #x2580 code #x259F) (draw-block-element picture color back x y code) t)
            ((<= #x2800 code #x28FF) (draw-braille picture color x y code) t)
            ((= code #x2022) (add-dot picture color 4 (+ x 4) (+ y 8)) t)
            ((= code #x25CF) (add-dot picture color 6 (+ x 4) (+ y 8)) t)
            ((member code '(#x25B2 #x25BC #x25C4 #x25BA))
             (draw-triangle picture color x y code) t)))))

;;; From a buffer to a picture

(defun cell-colors (cell)
  "The foreground and background colors of CELL, after its REVERSED and DIM modifiers."
  (let ((fg (color-value (tuilisp:cell-fg cell) *foreground*))
        (bg (color-value (tuilisp:cell-bg cell) *background*))
        (modifier (tuilisp:cell-modifier cell)))
    (when (logtest modifier (tuilisp:modifier :reversed))
      (rotatef fg bg))
    (when (logtest modifier (tuilisp:modifier :dim))
      (setf fg (mix fg bg 2/5)))
    (when (logtest modifier (tuilisp:modifier :hidden))
      (setf fg bg))
    (values fg bg)))

(defun add-text (picture key x y string columns)
  "Write STRING, which takes COLUMNS columns from X."
  (collect-in (if (= (length string) 1)
                  (format nil "<text x=\"~A\" y=\"~A\" text-anchor=\"middle\">~A</text>"
                          (num (+ x (* columns +cw+ 1/2))) (num (+ y 12)) (escape string))
                  (format nil "<text x=\"~A\" y=\"~A\" textLength=\"~A\" lengthAdjust=\"spacingAndGlyphs\">~A</text>"
                          (num x) (num (+ y 12)) (num (* columns +cw+)) (escape string)))
              key (picture-texts picture)))

(defun draw-row (picture buffer row)
  (let ((width (tuilisp:rect-width (tuilisp:buffer-area buffer)))
        (y (+ +bar+ +pad+ (* row +ch+)))
        (run '())            ; the characters of the word being collected, last first
        (run-key nil)
        (run-x 0)
        (skip 0))
    (flet ((end-run ()
             (when run
               (add-text picture run-key run-x y (coerce (reverse run) 'string) (length run))
               (setf run '()))))
      (dotimes (column width)
        (if (plusp skip)
            (decf skip)
            (let* ((cell (tuilisp:buffer-ref buffer column row))
                   (symbol (tuilisp:cell-symbol cell))
                   (columns (max 1 (tuilisp:cell-width cell)))
                   (modifier (tuilisp:cell-modifier cell))
                   (x (+ +pad+ (* column +cw+))))
              (setf skip (1- columns))
              (multiple-value-bind (fg bg) (cell-colors cell)
                (unless (= bg *background*)
                  (collect-in (list x y (* columns +cw+) +ch+) bg (picture-backgrounds picture)))
                (when (logtest modifier (tuilisp:modifier :underlined))
                  (add-rect picture fg x (+ y 14) (* columns +cw+) 1))
                (when (logtest modifier (tuilisp:modifier :crossed-out))
                  (add-rect picture fg x (+ y 8) (* columns +cw+) 1))
                (let ((key (list fg
                                 (logtest modifier (tuilisp:modifier :bold))
                                 (logtest modifier (tuilisp:modifier :italic)))))
                  (cond ((string= symbol " ") (end-run))
                        ((draw-shape picture symbol fg bg x y) (end-run))
                        ((and (= columns 1) (= (length symbol) 1) (< (char-code (char symbol 0)) 127))
                         (unless (equal key run-key) (end-run))
                         (unless run (setf run-key key run-x x))
                         (push (char symbol 0) run))
                        (t (end-run)
                           (add-text picture key x y symbol columns))))))))
      (end-run))))

;;; Writing the SVG

(defun merge-along (rects position size other other-size)
  "Join the rectangles of RECTS that have the same extent on one axis and touch on the other. The
four functions give the position and size along the axis and along the other one."
  (let ((sorted (sort (copy-list rects)
                      (lambda (a b)
                        (cond ((/= (funcall other a) (funcall other b))
                               (< (funcall other a) (funcall other b)))
                              ((/= (funcall other-size a) (funcall other-size b))
                               (< (funcall other-size a) (funcall other-size b)))
                              (t (< (funcall position a) (funcall position b)))))))
        (result '()))
    (dolist (rect sorted (nreverse result))
      (let ((last (first result)))
        (if (and last
                 (= (funcall other last) (funcall other rect))
                 (= (funcall other-size last) (funcall other-size rect))
                 (<= (funcall position rect) (+ (funcall position last) (funcall size last))))
            (let ((joined (copy-list last))
                  (length (- (max (+ (funcall position last) (funcall size last))
                                  (+ (funcall position rect) (funcall size rect)))
                             (funcall position last))))
              (if (eq size #'third)
                  (setf (third joined) length)
                  (setf (fourth joined) length))
              (setf (first result) joined))
            (push rect result))))))

(defun rects-path (rects)
  (let ((merged (merge-along (merge-along rects #'first #'third #'second #'fourth)
                             #'second #'fourth #'first #'third)))
    (format nil "~{~A~}"
            (loop for (x y width height) in merged
                  collect (format nil "M~A ~Ah~Av~Ah-~Az"
                                  (num x) (num y) (num width) (num height) (num width))))))

(defun write-picture (picture out columns rows title)
  (let* ((width (+ (* columns +cw+) (* 2 +pad+)))
         (height (+ +bar+ (* rows +ch+) (* 2 +pad+))))
    (format out "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"~D\" height=\"~D\" viewBox=\"0 0 ~D ~D\" role=\"img\" aria-label=\"~A\">~%"
            width height width height (escape title))
    (format out "<rect x=\"0.5\" y=\"0.5\" width=\"~D\" height=\"~D\" rx=\"10\" fill=\"~A\" stroke=\"#3b4050\"/>~%"
            (1- width) (1- height) (hex *background*))
    (loop for color in '("#ff5f57" "#febc2e" "#28c840")
          for x from 20 by 18
          do (format out "<circle cx=\"~D\" cy=\"16\" r=\"5.5\" fill=\"~A\"/>~%" x color))
    (format out "<text x=\"~D\" y=\"20\" text-anchor=\"middle\" font-family=\"system-ui,sans-serif\" font-size=\"12\" fill=\"#8b93a7\">~A</text>~%"
            (floor width 2) (escape title))
    (loop for (color . rects) in (picture-backgrounds picture)
          do (format out "<path fill=\"~A\" shape-rendering=\"crispEdges\" d=\"~A\"/>~%"
                     (hex color) (rects-path (reverse rects))))
    (loop for (color . rects) in (picture-rects picture)
          do (format out "<path fill=\"~A\" d=\"~A\"/>~%" (hex color) (rects-path (reverse rects))))
    (loop for (key . paths) in (picture-curves picture)
          do (if (consp key)
                 (format out "<path fill=\"~A\" d=\"~{~A~}\"/>~%" (hex (second key)) (reverse paths))
                 (format out "<path fill=\"none\" stroke=\"~A\" d=\"~{~A~}\"/>~%"
                         (hex key) (reverse paths))))
    (loop for ((color . diameter) . points) in (picture-dots picture)
          do (format out "<path stroke=\"~A\" stroke-width=\"~A\" stroke-linecap=\"round\" d=\""
                     (hex color) (num diameter))
             (loop for (x y) in (reverse points)
                   do (format out "M~A ~Ah0" (num x) (num y)))
             (format out "\"/>~%"))
    (format out "<g font-family=\"ui-monospace,SFMono-Regular,Menlo,Consolas,'DejaVu Sans Mono','Liberation Mono',monospace\" font-size=\"13.3\">~%")
    (loop for ((color bold italic) . elements) in (picture-texts picture)
          do (format out "<g fill=\"~A\"~:[~; font-weight=\"bold\"~]~:[~; font-style=\"italic\"~]>~{~A~}</g>~%"
                     (hex color) bold italic (reverse elements)))
    (format out "</g>~%</svg>~%")))

(defun write-svg (buffer name title)
  "Write BUFFER to docs/images/NAME.svg."
  (let* ((picture (make-picture))
         (area (tuilisp:buffer-area buffer))
         (path (merge-pathnames (format nil "docs/images/~A.svg" name) *root*)))
    (dotimes (row (tuilisp:rect-height area))
      (draw-row picture buffer row))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede)
      (write-picture picture out (tuilisp:rect-width area) (tuilisp:rect-height area) title))
    (format t "~&Wrote docs/images/~A.svg~%" name)))

;;; The scenes

(defun load-example (name)
  (load (merge-pathnames (format nil "examples/~A.lisp" name) *root*) :external-format :utf-8))

(defun screenshot (name title width height state &rest messages)
  "Send MESSAGES to STATE, an application, draw it on a test backend WIDTH by HEIGHT and write the
screen to docs/images/NAME.svg."
  (dolist (message messages)
    (tuilisp:app-update state message))
  (let* ((backend (tuilisp:make-test-backend width height))
         (terminal (tuilisp:make-terminal backend)))
    (tuilisp:draw terminal (lambda (frame) (tuilisp:app-view state frame)))
    (write-svg (tuilisp::test-backend-buffer backend) name title)))

(defun state (package class &rest initargs)
  (apply #'make-instance (find-symbol class package) initargs))

(defun key (code)
  (tuilisp:key-event code))

(defun repeat (count message)
  (make-list count :initial-element message))

;;; The SQLite explorer, over canned answers in place of a database, so that neither sqlite3 nor a
;;; database file is needed. The rows are those of apps/sqlite-explorer/sample/sample.sql.

(defun load-explorer ()
  (dolist (file '("src/package" "src/database" "src/input" "src/app" "src/detail" "src/sort" "src/export"
                  "screenshot-data"))
    (load (merge-pathnames (format nil "apps/sqlite-explorer/~A.lisp" file) *root*)
          :external-format :utf-8)))

(defun explorer-screenshot ()
  (load-explorer)
  (let ((explorer (funcall (find-symbol "MAKE-EXPLORER" "TUILISP-SQLITE")
                           (make-instance (find-symbol "CANNED-DATABASE" "TUILISP-SQLITE")
                                          :name "bookshop.db"))))
    (apply #'screenshot "sqlite-explorer" "SQLite explorer" 90 22 explorer
           (append (list (tuilisp:key-event :backtab))
                   (map 'list #'key
                        "SELECT title, author, sold, year, price FROM best_sellers JOIN books USING (title)")
                   (list (key :enter) (key :escape) (key :down) (key :down) (key :right))))))

(defun main ()
  (load-example "dashboard")
  (screenshot "dashboard" "examples/dashboard.lisp" 100 32
              (state "TUILISP-DASHBOARD" "DASHBOARD"))
  (load-example "gallery/chart")
  (apply #'screenshot "chart" "examples/gallery/chart.lisp" 80 24
         (state "TUILISP-GALLERY-CHART" "CHARTS")
         (repeat 12 :tick))
  (load-example "gallery/demo")
  (screenshot "map" "examples/gallery/demo.lisp" 100 26
              (state "TUILISP-GALLERY-DEMO" "DEMO")
              (key :right))
  (load-example "gallery/table")
  (screenshot "table" "examples/gallery/table.lisp" 90 24
              (state "TUILISP-GALLERY-TABLE" "PEOPLE-TABLE")
              (key :down) (key :down) (key :right) (key :right))
  (load-example "gallery/calendar")
  ;; A date in the past, so that "today" is never in the year shown.
  (screenshot "calendar" "examples/gallery/calendar.lisp" 100 30
              (state "TUILISP-GALLERY-CALENDAR" "CALENDAR-EXPLORER"
                     :selected (tuilisp:date 2024 3 14))
              (key #\s))
  (explorer-screenshot))

(main)
