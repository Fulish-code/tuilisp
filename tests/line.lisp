;;;; tests/line.lisp
;;;;
;;;; Ported from ratatui-core/src/text/line.rs. The tests of the `widget` module (rendering into a
;;;; Buffer, truncation and alignment of the rendered cells) wait for phase 7; they exercise
;;;; render_with_alignment, which is part of the Widget protocol. Rust's iterator and slice tests
;;;; collapse into the list tests below, since a line's spans are a plain list.

(in-package #:tuilisp/tests)

(def-suite line :in tuilisp)
(in-suite line)

(defun spans-equal (expected actual)
  (and (= (length expected) (length actual)) (every #'span= expected actual)))

(test line-raw
  (let ((line (line "test content")))
    (is (spans-equal (list (span "test content")) (line-spans line)))
    (is (null (line-alignment line))))
  (let ((line (line (u "a" 10 "b"))))
    (is (spans-equal (list (span "a") (span "b")) (line-spans line)))
    (is (null (line-alignment line)))))

(test line-styled
  (let* ((style (yellow (style)))
         (line (line "Hello, world!" :style style)))
    (is (spans-equal (list (span "Hello, world!")) (line-spans line)))
    (is (equalp style (line-style line)))))

(test line-spans-vec
  (let ((line (line-with-spans (line nil) (list (blue "Hello") (green " world!")))))
    (is (spans-equal (list (span "Hello" (blue (style))) (span " world!" (green (style))))
                     (line-spans line)))))

(test line-spans-from-strings
  (let ((line (line-with-spans (line nil) (loop for i in '(1 2 3) collect (format nil "Item ~D" i)))))
    (is (spans-equal (list (span "Item 1") (span "Item 2") (span "Item 3")) (line-spans line)))))

(test line-style
  (is (equalp (red (style)) (line-style (restyle (line nil) (red (style)))))))

(test line-alignment
  (is (eq :left (line-alignment (with-alignment (line "This is left") :left))))
  (is (null (line-alignment (line "This is default"))))
  (signals error (with-alignment (line "x") :middle)))

(test line-width
  (let ((line (line (list (span "My" (style :fg :yellow)) (span " text")))))
    (is (= 7 (line-width line))))
  (is (= 0 (line-width (line nil)))))

(test line-patch-style
  (let ((raw-line (line "foobar" :style :yellow))
        (styled-line (line "foobar" :style '(:fg :yellow :add-modifier :italic))))
    (is (not (line= raw-line styled-line)))
    (is (line= styled-line (patch-style raw-line :italic)))))

(test line-reset-style
  (let ((line (reset-style (line "foobar" :style (italic (on-red (yellow (style))))))))
    (is (equalp (style-reset) (line-style line)))))

(test line-stylize
  (is (equalp (style :fg :green) (line-style (green (line nil)))))
  (is (equalp (style :bg :green) (line-style (on-green (line nil)))))
  (is (equalp (style :add-modifier :italic) (line-style (italic (line nil))))))

(test line-from-string
  (let ((line (ensure-line "Hello, world!")))
    (is (spans-equal (list (span "Hello, world!")) (line-spans line))))
  (let ((line (ensure-line (u "Hello" 10 "world!"))))
    (is (spans-equal (list (span "Hello") (span "world!")) (line-spans line))))
  ;; an empty string gives a line without spans
  (is (null (line-spans (ensure-line "")))))

(test line-to-line
  (is (spans-equal (list (span "42")) (line-spans (to-line 42)))))

(test line-from-vec
  (let* ((spans (list (span "Hello," (style :fg :red)) (span " world!" (style :fg :green))))
         (line (line spans)))
    (is (spans-equal spans (line-spans line)))))

(test line-from-sublists
  ;; Line::from(&slice[0..2]) for spans and for strings
  (let ((spans (list (span "Hello") (span "world!") (span "Extra")))
        (strings (list "Hello" "world!" "Extra")))
    (dolist (source (list spans strings))
      (is (spans-equal (list (span "Hello") (span "world!")) (line-spans (line (subseq source 0 2)))))
      (is (spans-equal (list (span "world!") (span "Extra")) (line-spans (line (subseq source 1))))))))

(test line-from-iter
  (let ((line (line (mapcar #'ensure-span (list (blue "Hello") (green " world!"))))))
    (is (spans-equal (list (span "Hello" (blue (style))) (span " world!" (green (style))))
                     (line-spans line)))))

(test line-from-span
  (let* ((span (span "Hello, world!" (style :fg :yellow)))
         (line (line span)))
    (is (spans-equal (list span) (line-spans line)))))

(test line-add-span
  (is (line= (line (list (span "Red") (blue (span "blue"))) :style (red (style)))
             (line-push-span (red (line "Red")) (blue (span "blue"))))))

(test line-add-line
  (is (text= (text (list (red (line "Red")) (blue (line "Blue"))))
             (line-add-line (red (line "Red")) (blue (line "Blue"))))))

(test line-add-assign-span
  (let ((line (red (line "Red"))))
    (setf line (line-push-span line (blue (span "Blue"))))
    (is (line= (line (list (span "Red") (blue (span "Blue"))) :style (red (style))) line))))

(test line-extend
  (let ((line (line-extend (line "Hello, ") (list (span "world!")))))
    (is (spans-equal (list (span "Hello, ") (span "world!")) (line-spans line))))
  (let ((line (line-extend (line "Hello, ") (list (span "world! ") (span "How are you?")))))
    (is (spans-equal (list (span "Hello, ") (span "world! ") (span "How are you?"))
                     (line-spans line)))))

(test line-into-string
  (let ((line (line (list (span "Hello," (style :fg :red)) (span " world!" (style :fg :green))))))
    (is (string= "Hello, world!" (line-string line)))))

(test line-styled-graphemes
  (let* ((red (red (style)))
         (green (green (style)))
         (blue (blue (style)))
         (line (line (list (span "He" red) (span "ll" green) (span "o!" blue))))
         (graphemes (line-styled-graphemes line (on-white (style)))))
    (is (= 6 (length graphemes)))
    (is (every #'styled-grapheme=
               graphemes
               (list (styled-grapheme "H" (on-white red))
                     (styled-grapheme "e" (on-white red))
                     (styled-grapheme "l" (on-white green))
                     (styled-grapheme "l" (on-white green))
                     (styled-grapheme "o" (on-white blue))
                     (styled-grapheme "!" (on-white blue)))))))

(test line-styled-graphemes-include-the-style-of-the-line
  (let ((graphemes (line-styled-graphemes (line (list (span "a" (red (style)))) :style :blue))))
    (is (equalp (style :fg :red) (styled-grapheme-style (first graphemes))))
    (is (equalp (style :fg :blue)
                (styled-grapheme-style (first (line-styled-graphemes (line "a" :style :blue))))))))

(test line-display
  (is (string= "Hello, world!" (princ-to-string (line (list (span "Hello,") (span " world!"))))))
  (is (string= "Hello, world!" (princ-to-string (line "Hello, world!" :style '(:fg :green :add-modifier :italic)))))
  (is (string= "Hello, world!"
               (princ-to-string (line (span "Hello, world!" '(:fg :green :add-modifier :italic)))))))

(test line-left-aligned
  (is (eq :left (line-alignment (left-aligned (line "Hello, world!"))))))

(test line-centered
  (is (eq :center (line-alignment (centered (line "Hello, world!"))))))

(test line-right-aligned
  (is (eq :right (line-alignment (right-aligned (line "Hello, world!"))))))

(test line-push-span
  (let ((line (line "A")))
    (setf line (line-push-span line (span "B")))
    (setf line (line-push-span line "C"))
    (is (spans-equal (list (span "A") (span "B") (span "C")) (line-spans line)))))

(test line-spans-are-a-list
  ;; the iterator tests of line.rs: iter, into_iter, for loops
  (let* ((line (line (list (span "Hello " (style :fg :blue)) (span "world!" (style :fg :green)))))
         (result (with-output-to-string (out)
                   (dolist (span (line-spans line))
                     (write-string (span-content span) out)))))
    (is (string= "Hello world!" result))
    (is (span= (span "Hello " (style :fg :blue)) (first (line-spans line))))))

(test line-debug
  (do-cases ((line expected)
             ((line nil) '(line nil))
             ((line "Hello, world!") '(line (list (span "Hello, world!"))))
             ((line "Hello, world!" :style :yellow)
              '(line (list (span "Hello, world!")) :style (style :fg :yellow)))
             ((not-dim (italic (bold (on-blue (green (line "Hello, world!"))))))
              '(line (list (span "Hello, world!"))
                :style (style :fg :green :bg :blue :add-modifier '(:bold :italic)
                              :sub-modifier :dim)))
             ((line (span "Hello, world!" :yellow))
              '(line (list (span "Hello, world!" (style :fg :yellow)))))
             ((italic (line (list (span "Hello" :yellow) (span " world!" :green))))
              '(line (list (span "Hello" (style :fg :yellow)) (span " world!" (style :fg :green)))
                :style (style :add-modifier :italic)))
             ((left-aligned (line "Hello, world!"))
              '(line (list (span "Hello, world!")) :alignment :left))
             ((centered (line "Hello, world!"))
              '(line (list (span "Hello, world!")) :alignment :center))
             ((right-aligned (line "Hello, world!"))
              '(line (list (span "Hello, world!")) :alignment :right)))
    (is (equal expected (line-form line)))
    (is (line= line (eval (line-form line))))))

(test line-constructor-overrides
  ;; a style or alignment that is given replaces the one of a line
  (let ((line (line (centered (red (line "x"))) :style :blue)))
    (is (equalp (style :fg :blue) (line-style line)))
    (is (eq :center (line-alignment line))))
  (let ((line (line (centered (red (line "x"))) :alignment nil)))
    (is (equalp (style :fg :red) (line-style line)))
    (is (null (line-alignment line)))))

(test line-equality-is-case-sensitive
  (is (not (line= (line "A") (line "a")))))
