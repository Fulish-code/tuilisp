;;;; tests/mezzano-pure.lisp
;;;;
;;;; What tuilisp-mezzano can check without Mezzano: key and mouse translation and the palette.

(defpackage #:tuilisp-mezzano/tests
  (:use #:cl #:fiveam #:tuilisp)
  (:export #:run-tests))

(in-package #:tuilisp-mezzano/tests)

(def-suite mezzano-pure)
(in-suite mezzano-pure)

(defun run-tests ()
  (run! 'mezzano-pure))

(defun key (char &rest modifiers)
  "The key code and modifier mask for CHAR, as a list."
  (multiple-value-list (tuilisp-mezzano:translate-key char modifiers)))

(test text-keys-stand-for-themselves
  (is (equal (list #\a 0) (key #\a)))
  (is (equal (list #\Space 0) (key #\Space)))
  ;; the shifted character is already in the key
  (is (equal (list #\A 0) (key #\A :shift)))
  (is (equal (list #\c (key-modifiers :control)) (key #\c :control)))
  (is (equal (list #\x (key-modifiers :alt)) (key #\x :meta))))

(test unreported-modifiers
  (is (equal (list #\a 0) (key #\a :caps-lock :shift2)))
  (is (= (key-modifiers :alt :super :hyper)
         (tuilisp-mezzano:translate-key-modifiers '(:meta :super :hyper :caps-lock)))))

(test special-keys-by-name
  (is (equal (list :tab 0) (key #\Tab)))
  (is (equal (list :backtab (key-modifiers :shift)) (key #\Tab :shift)))
  (is (equal (list :enter 0) (key #\Newline)))
  (is (equal (list :backspace (key-modifiers :control)) (key #\Backspace :control)))
  (is (equal (list nil) (key (code-char 0)))))

(test named-keys-table
  ;; Mezzano's keys are private-use characters, known by name; the table holds names
  (is (every (lambda (entry) (stringp (car entry))) tuilisp-mezzano::*named-keys*))
  (is (equal '(1 12 nil nil)
             (mapcar #'tuilisp-mezzano::function-key-number '("F1" "F12" "Foo" "F")))))

(defun mouse (state change)
  (tuilisp-mezzano:translate-mouse-buttons state change))

(test mouse-buttons
  (is (equal '((:down :left)) (mouse #b001 #b001)))
  (is (equal '((:up :left)) (mouse #b000 #b001)))
  (is (equal '((:down :right)) (mouse #b011 #b010)))
  (is (equal '((:down :middle)) (mouse #b100 #b100)))
  (is (equal '((:down :left) (:down :right)) (mouse #b011 #b011))))

(test mouse-motion
  (is (equal '((:moved nil)) (mouse 0 0)))
  (is (equal '((:drag :left)) (mouse #b001 0)))
  (is (equal '((:drag :right)) (mouse #b010 0))))

(test mouse-wheel
  (is (equal '((:scroll-up nil)) (mouse #b01000 #b01000)))
  (is (equal '((:scroll-down nil)) (mouse #b10000 #b10000)))
  ;; the driver follows every notch with a release
  (is (equal '() (mouse 0 #b01000))))

(defun cell-of (pixel)
  (multiple-value-list (tuilisp-mezzano:pixel-to-cell pixel 1 7 10)))

(test pixel-to-cell
  (is (equal '(0 t) (cell-of 1)))
  (is (equal '(1 t) (cell-of 8)))
  (is (equal '(0 nil) (cell-of 0)))
  (is (equal '(9 t) (cell-of 70)))
  (is (equal '(9 nil) (cell-of 71))))

(defun rgb-of (color)
  (multiple-value-list (tuilisp-mezzano:color-rgb color '(1 2 3))))

(test color-palette
  (is (equal '(1 2 3) (rgb-of :reset)))
  (is (equal '(0 0 0) (rgb-of :black)))
  (is (equal '(255 255 255) (rgb-of :white)))
  (is (equal (rgb-of :light-red) (rgb-of (indexed 9))))
  (is (equal '(10 20 30) (rgb-of (rgb 10 20 30))))
  ;; the 6x6x6 cube and the gray ramp
  (is (equal '(0 0 0) (rgb-of (indexed 16))))
  (is (equal '(255 255 255) (rgb-of (indexed 231))))
  (is (equal '(95 135 175) (rgb-of (indexed (+ 16 36 12 3)))))
  (is (equal '(8 8 8) (rgb-of (indexed 232))))
  (is (equal '(238 238 238) (rgb-of (indexed 255)))))

(defun pixels (&rest options)
  (let ((cell (cell "x")))
    (cell-set-style cell (apply #'style options))
    (multiple-value-list (tuilisp-mezzano:cell-pixels cell))))

(test cell-pixels
  (destructuring-bind (fg bg underline) (pixels :fg (rgb 200 100 50) :bg (rgb 1 2 3))
    (is (= #xFFC86432 fg))
    (is (= #xFF010203 bg))
    (is (= fg underline)))
  (is (= #xFF090909 (third (pixels :fg (rgb 200 100 50) :underline-color (rgb 9 9 9)))))
  (destructuring-bind (fg bg underline)
      (pixels :fg (rgb 200 100 50) :bg (rgb 0 0 0) :add-modifier :reversed)
    (declare (ignore underline))
    (is (= #xFF000000 fg))
    (is (= #xFFC86432 bg)))
  (destructuring-bind (fg bg underline)
      (pixels :fg (rgb 200 100 50) :bg (rgb 0 0 0) :add-modifier :dim)
    (declare (ignore underline))
    (is (= #xFF643219 fg))
    (is (= #xFF000000 bg)))
  (destructuring-bind (fg bg underline)
      (pixels :fg (rgb 200 100 50) :bg (rgb 7 7 7) :add-modifier :hidden)
    (declare (ignore underline))
    (is (= fg bg))))
