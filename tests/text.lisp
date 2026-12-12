;;;; tests/text.lisp
;;;;
;;;; Ported from ratatui-core/src/text/text.rs. The `widget` module (rendering into a Buffer)
;;;; is tested in tests/widget.lisp. Rust's iterator and slice tests collapse into the list tests below,
;;;; since the lines of a text are a plain list; `debug_alternate` (pretty-printed Debug) has no
;;;; Lisp equivalent, as the forms of TEXT-FORM are printed by the Lisp printer.

(in-package #:tuilisp/tests)

(def-suite text :in tuilisp)
(in-suite text)

(defun lines-equal (expected actual)
  (and (= (length expected) (length actual)) (every #'line= expected actual)))

(defparameter *two-lines* (u "The first line" 10 "The second line"))

(test text-raw
  (is (lines-equal (list (line "The first line") (line "The second line"))
                   (text-lines (text *two-lines*)))))

(test text-raw-empty
  ;; an empty string is a text with one empty line
  (is (lines-equal (list (line "")) (text-lines (text ""))))
  (is (null (text-lines (text nil)))))

(test text-raw-keeps-empty-lines
  (is (lines-equal (list (line "a") (line "") (line "b")) (text-lines (text (u "a" 10 10 "b")))))
  ;; the last line break does not start a new line
  (is (lines-equal (list (line "a")) (text-lines (text (u "a" 10)))))
  ;; CR LF is a line break
  (is (lines-equal (list (line "a") (line "b")) (text-lines (text (u "a" 13 10 "b"))))))

(test text-styled
  (let ((style (italic (yellow (style)))))
    (is (text= (text *two-lines* :style style)
               (let ((text (text *two-lines*)))
                 (restyle text style))))))

(test text-width
  (is (= 15 (text-width (text *two-lines*))))
  (is (= 0 (text-width (text nil)))))

(test text-height
  (is (= 2 (text-height (text *two-lines*))))
  (is (= 0 (text-height (text nil)))))

(test text-patch-style
  (let* ((style (italic (yellow (style))))
         (style2 (underlined (red (style))))
         (text (patch-style (text *two-lines* :style style) style2))
         (expected (text *two-lines* :style (underlined (italic (red (style)))))))
    (is (text= expected text))))

(test text-reset-style
  (is (equalp (style-reset)
              (text-style (reset-style (text *two-lines* :style (italic (yellow (style)))))))))

(test text-from-string
  (is (lines-equal (list (line "The first line") (line "The second line"))
                   (text-lines (ensure-text *two-lines*)))))

(test text-from-span
  (let* ((style (italic (yellow (style))))
         (text (ensure-text (span (u "The first line" 10 "The second line") style))))
    (is (lines-equal (list (line (span (u "The first line" 10 "The second line") style)))
                     (text-lines text)))))

(test text-from-line
  (is (lines-equal (list (line "The first line"))
                   (text-lines (ensure-text (line "The first line"))))))

(test text-from-sublists
  ;; Text::from(&slice[0..1]) for spans, lines and strings
  (dolist (source (list (list (span "Hello") (span "world!") (span "Extra"))
                        (list (line "Hello") (line "world!") (line "Extra"))
                        (list "Hello" "world!" "Extra")))
    (is (lines-equal (list (line "Hello")) (text-lines (text (subseq source 0 1)))))
    (is (lines-equal (list (line "world!") (line "Extra")) (text-lines (text (subseq source 1)))))))

(test text-to-text
  (do-cases ((value expected)
             (42 "42")
             ((u "just" 10 "testing") (u "just" 10 "testing"))
             (6.66 "6.66")
             (#\a "a")
             ("hello" "hello")
             (-1 "-1")
             (1d10 "10000000000")
             (0.1d0 "0.1")
             (1/2 "1/2")
             ((u "first line" 10 "second line" 10 "third line")
              (u "first line" 10 "second line" 10 "third line"))
             ((u "trailing newline" 10) (u "trailing newline" 10)))
    (is (text= (text expected) (to-text value)))))

(test text-from-vec-line
  (is (lines-equal (list (line "The first line") (line "The second line"))
                   (text-lines (text (list (line "The first line") (line "The second line")))))))

(test text-from-iterator
  (is (lines-equal (list (line "The first line") (line "The second line"))
                   (text-lines (text (list "The first line" "The second line"))))))

(test text-into-iter
  (let ((lines (text-lines (text *two-lines*))))
    (is (line= (line "The first line") (first lines)))
    (is (line= (line "The second line") (second lines)))
    (is (null (cddr lines)))))

(test text-add-line
  (is (text= (let ((text (red (text "Red"))))
               (text-push-line text (blue (line "Blue"))))
             (text (list (line "Red") (blue (line "Blue"))) :style (red (style))))))

(test text-add-text
  (is (text= (text-add-text (red (text "Red")) (blue (text "Blue")))
             (text (list (line "Red") (line "Blue")) :style (red (style))))))

(test text-add-assign
  (let ((text (red (text "Red"))))
    (setf text (text-add-text text (blue (text "Blue"))))
    (is (text= (text (list (line "Red") (line "Blue")) :style (red (style))) text))
    (setf text (text-push-line (red (text "Red")) (blue (line "Blue"))))
    (is (text= (text (list (line "Red") (blue (line "Blue"))) :style (red (style))) text))))

(test text-extend
  (let ((expected (list (line "The first line") (line "The second line")
                        (line "The third line") (line "The fourth line"))))
    (is (lines-equal expected
                     (text-lines (text-extend (text *two-lines*)
                                              (list (line "The third line")
                                                    (line "The fourth line"))))))
    (is (lines-equal expected
                     (text-lines (text-extend (text *two-lines*)
                                              (list "The third line" "The fourth line")))))))

(test text-display
  (do-cases ((value)
             ("The first line")
             (*two-lines*))
    (is (string= value (princ-to-string (text value)))))
  (is (string= *two-lines* (princ-to-string (text *two-lines* :style (italic (yellow (style)))))))
  (is (string= *two-lines*
               (princ-to-string (text (list (line "The first line") (line "The second line"))))))
  (let ((text (text *two-lines*)))
    (is (string= *two-lines* (princ-to-string text)))
    (setf text (text-extend text (list (line "The third line") (line "The fourth line"))))
    (is (string= (u *two-lines* 10 "The third line" 10 "The fourth line")
                 (princ-to-string text))))
  (is (string= "" (princ-to-string (text nil)))))

(test text-stylize
  (is (equalp (style :fg :green) (text-style (green (text nil)))))
  (is (equalp (style :bg :green) (text-style (on-green (text nil)))))
  (is (equalp (style :add-modifier :italic) (text-style (italic (text nil))))))

(test text-left-aligned
  (is (eq :left (text-alignment (left-aligned (text "Hello, world!"))))))

(test text-centered
  (is (eq :center (text-alignment (centered (text "Hello, world!"))))))

(test text-right-aligned
  (is (eq :right (text-alignment (right-aligned (text "Hello, world!"))))))

(test text-push-line
  (let ((text (text "A")))
    (setf text (text-push-line text (line "B")))
    (setf text (text-push-line text (span "C")))
    (setf text (text-push-line text "D"))
    (is (lines-equal (list (line "A") (line "B") (line "C") (line "D")) (text-lines text)))))

(test text-push-line-empty
  (is (lines-equal (list (line "Hello, world!"))
                   (text-lines (text-push-line (text nil) (line "Hello, world!"))))))

(test text-push-span
  (let ((text (text "A")))
    (setf text (text-push-span text (span "B")))
    (setf text (text-push-span text "C"))
    (is (lines-equal (list (line (list (span "A") (span "B") (span "C")))) (text-lines text)))))

(test text-push-span-empty
  (is (lines-equal (list (line (span "Hello, world!")))
                   (text-lines (text-push-span (text nil) (span "Hello, world!"))))))

(test text-lines-are-a-list
  ;; the iterator tests of text.rs: iter, into_iter, for loops
  (let* ((text (text (list (line "Hello " :style :blue) (line "world!" :style :green))))
         (result (with-output-to-string (out)
                   (dolist (line (text-lines text))
                     (princ line out)))))
    (is (string= "Hello world!" result))
    (is (line= (line "Hello " :style :blue) (first (text-lines text))))))

(test text-debug
  (do-cases ((text expected)
             ((text nil) '(text nil))
             ((text "Hello, world!") '(text (list (line (list (span "Hello, world!"))))))
             ((text "Hello, world!" :style :yellow)
              '(text (list (line (list (span "Hello, world!")))) :style (style :fg :yellow)))
             ((not-hidden (not-dim (italic (bold (on-blue (yellow (text "Hello, world!")))))))
              '(text (list (line (list (span "Hello, world!"))))
                :style (style :fg :yellow :bg :blue :add-modifier '(:bold :italic)
                              :sub-modifier '(:dim :hidden))))
             ((centered (text "Hello, world!"))
              '(text (list (line (list (span "Hello, world!")))) :alignment :center))
             ((centered (text "Hello, world!" :style :yellow))
              '(text (list (line (list (span "Hello, world!")))) :style (style :fg :yellow)
                :alignment :center))
             ((text (list (line "Hello, world!") (line "How are you?")))
              '(text (list (line (list (span "Hello, world!"))) (line (list (span "How are you?")))))))
    (is (equal expected (text-form text)))
    (is (text= text (eval (text-form text))))))

(test text-constructor-overrides
  (let ((text (text (centered (red (text "x"))) :style :blue)))
    (is (equalp (style :fg :blue) (text-style text)))
    (is (eq :center (text-alignment text)))))

(test text-equality-is-case-sensitive
  (is (not (text= (text "A") (text "a")))))
