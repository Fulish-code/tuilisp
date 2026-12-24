;;;; tests/paragraph.lisp
;;;;
;;;; Ported from ratatui-widgets/src/paragraph.rs. Each test that Ratatui runs with three
;;;; paragraphs (plain, wrapped and trimmed) does the same here. The tests of the line counting
;;;; use PARAGRAPH-LINE-COUNT and PARAGRAPH-LINE-WIDTH, which Ratatui marks as unstable.

(in-package #:tuilisp/tests)

(def-suite paragraph :in tuilisp)
(in-suite paragraph)

(defun paragraph-case (paragraph expected)
  "Render PARAGRAPH into a buffer of the size of the buffer EXPECTED and compare them."
  (let* ((area (rect 0 0 (rect-width (buffer-area expected)) (rect-height (buffer-area expected))))
         (buffer (buffer area)))
    (render paragraph area buffer)
    (assert-buffer= expected buffer)))

(defun paragraph-lines-case (paragraph lines)
  (paragraph-case paragraph (buffer-from-lines lines)))

(defun three-paragraphs (text &rest keys)
  "Paragraphs of TEXT with the keywords KEYS: the plain one, the wrapped one and the trimmed one."
  (list (apply #'paragraph text keys)
        (apply #'paragraph text :wrap :no-trim keys)
        (apply #'paragraph text :wrap :trim keys)))

(defun spaces (count)
  (make-string count :initial-element #\Space))

(test zero-width-char-at-end-of-line
  (dolist (paragraph (three-paragraphs (u "foo" #x200B)))
    (paragraph-lines-case paragraph '("foo"))
    (paragraph-lines-case paragraph '("foo   "))
    (paragraph-lines-case paragraph '("foo   " "      "))
    (paragraph-lines-case paragraph '("foo" "   "))))

(test render-empty-paragraph
  (dolist (paragraph (three-paragraphs ""))
    (paragraph-lines-case paragraph '(" "))
    (paragraph-lines-case paragraph '("          "))
    (paragraph-lines-case paragraph (make-list 10 :initial-element "     "))
    (paragraph-lines-case paragraph '(" " " "))))

(test render-single-line-paragraph
  (dolist (paragraph (three-paragraphs "Hello, world!"))
    (paragraph-lines-case paragraph '("Hello, world!  "))
    (paragraph-lines-case paragraph '("Hello, world!"))
    (paragraph-lines-case paragraph '("Hello, world!  " "               "))
    (paragraph-lines-case paragraph '("Hello, world!" "             "))))

(test render-multi-line-paragraph
  (dolist (paragraph (three-paragraphs (format nil "This is a~%multiline~%paragraph.")))
    (paragraph-lines-case paragraph '("This is a " "multiline " "paragraph."))
    (paragraph-lines-case paragraph '("This is a      " "multiline      " "paragraph.     "))
    (paragraph-lines-case paragraph '("This is a      " "multiline      " "paragraph.     "
                                      "               " "               "))))

(test render-paragraph-with-block
  ;; "worlds" instead of "world", to be able to cut it
  (let* ((text "Hello, worlds!")
         (block (bordered-block :titles '("Title")))
         (truncated (paragraph text :block block))
         (wrapped (paragraph-with truncated :wrap :no-trim))
         (trimmed (paragraph-with truncated :wrap :trim)))
    (dolist (paragraph (list truncated wrapped trimmed))
      (paragraph-lines-case paragraph (list (u #x250C "Title" (rep #x2500 9) #x2510) (u #x2502 "Hello, worlds!" #x2502)
                                        (u #x2514 (rep #x2500 14) #x2518)))
      (paragraph-lines-case paragraph (list (u #x250C "Title" (rep #x2500 11) #x2510) (u #x2502 "Hello, worlds!  " #x2502)
                                        (u #x2514 (rep #x2500 16) #x2518)))
      (paragraph-lines-case paragraph (list (u #x250C "Title" (rep #x2500 12) #x2510) (u #x2502 "Hello, worlds!   " #x2502)
                                        (u #x2502 "                 " #x2502) (u #x2514 (rep #x2500 17) #x2518))))
    (paragraph-lines-case truncated (list (u #x250C "Title" (rep #x2500 7) #x2510) (u #x2502 "Hello, world" #x2502) (u #x2502 "            " #x2502)
                                      (u #x2514 (rep #x2500 12) #x2518)))
    (paragraph-lines-case wrapped (list (u #x250C "Title" (rep #x2500 6) #x2510) (u #x2502 "Hello,     " #x2502) (u #x2502 "worlds!    " #x2502)
                                    (u #x2514 (rep #x2500 11) #x2518)))
    (paragraph-lines-case trimmed (list (u #x250C "Title" (rep #x2500 6) #x2510) (u #x2502 "Hello,     " #x2502) (u #x2502 "worlds!    " #x2502)
                                    (u #x2514 (rep #x2500 11) #x2518)))))

(test render-line-styled
  (let ((paragraph (paragraph (list (line "unformatted")
                                    (line "bold text" :style (style :add-modifier :bold))
                                    (line "cyan text" :style (style :fg :cyan))
                                    (line "dim text" :style (style :add-modifier :dim)))))
        (expected (buffer-from-lines '("unformatted" "bold text" "cyan text" "dim text"))))
    (buffer-set-style expected (rect 0 1 9 1) (style :add-modifier :bold))
    (buffer-set-style expected (rect 0 2 9 1) (style :fg :cyan))
    (buffer-set-style expected (rect 0 3 8 1) (style :add-modifier :dim))
    (paragraph-case paragraph expected)))

(test render-line-spans-styled
  (let ((paragraph (paragraph (list (line (list (span "bold" (style :add-modifier :bold))
                                                (span " and ")
                                                (span "cyan" (style :fg :cyan))))
                                    (line (list (span "unformatted"))))))
        (expected (buffer-from-lines '("bold and cyan" "unformatted"))))
    (buffer-set-style expected (rect 0 0 4 1) (style :add-modifier :bold))
    (buffer-set-style expected (rect 9 0 4 1) (style :fg :cyan))
    (paragraph-case paragraph expected)))

(test render-paragraph-with-block-with-bottom-title-and-border
  (let ((block (make-block :borders :bottom :titles-position :bottom :titles '("Title"))))
    (paragraph-lines-case (paragraph "Hello, world!" :block block)
                          (list "Hello, world!  " (u "Title" (rep #x2500 10))))))

(test render-paragraph-with-word-wrap
  (let* ((text "This is a long line of text that should wrap      and contains a superultramegagigalong word.")
         (wrapped (paragraph text :wrap :no-trim))
         (trimmed (paragraph text :wrap :trim)))
    (paragraph-lines-case wrapped '("This is a long line" "of text that should"
                                    "wrap      and      " "contains a         "
                                    "superultramegagigal" "ong word.          "))
    (paragraph-lines-case wrapped '("This is a   " "long line of" "text that   " "should wrap "
                                    "    and     " "contains a  " "superultrame" "gagigalong  "
                                    "word.       "))
    (paragraph-lines-case trimmed '("This is a long line" "of text that should"
                                    "wrap      and      " "contains a         "
                                    "superultramegagigal" "ong word.          "))
    (paragraph-lines-case trimmed '("This is a   " "long line of" "text that   " "should wrap "
                                    "and contains" "a           " "superultrame" "gagigalong  "
                                    "word.       "))))

(test render-wrapped-paragraph-with-whitespace-only-line
  (let ((text (text (list "A" "  " "B" "  a" "C"))))
    (paragraph-lines-case (paragraph text :wrap :no-trim) '("A" "  " "B" "  a" "C"))
    (paragraph-lines-case (paragraph text :wrap :trim) '("A" "" "B" "a" "C"))))

(test render-paragraph-with-line-truncation
  (let ((truncated (paragraph "This is a long line of text that should be truncated.")))
    (paragraph-lines-case truncated '("This is a long line of"))
    (paragraph-lines-case truncated '("This is a long line of te"))
    (paragraph-lines-case truncated '("This is a long line of "))
    (paragraph-lines-case (paragraph-with truncated :scroll '(0 2)) '("is is a long line of te"))))

(test render-paragraph-with-left-alignment
  (let* ((truncated (paragraph "Hello, world!" :alignment :left))
         (wrapped (paragraph-with truncated :wrap :no-trim))
         (trimmed (paragraph-with truncated :wrap :trim)))
    (dolist (paragraph (list truncated wrapped trimmed))
      (paragraph-lines-case paragraph '("Hello, world!  "))
      (paragraph-lines-case paragraph '("Hello, world!")))
    (paragraph-lines-case truncated '("Hello, wor"))
    (paragraph-lines-case wrapped '("Hello,    " "world!    "))
    (paragraph-lines-case trimmed '("Hello,    " "world!    "))))

(test render-paragraph-with-center-alignment
  (let* ((truncated (paragraph "Hello, world!" :alignment :center))
         (wrapped (paragraph-with truncated :wrap :no-trim))
         (trimmed (paragraph-with truncated :wrap :trim)))
    (dolist (paragraph (list truncated wrapped trimmed))
      (paragraph-lines-case paragraph '(" Hello, world! "))
      (paragraph-lines-case paragraph '("  Hello, world! "))
      (paragraph-lines-case paragraph '("  Hello, world!  "))
      (paragraph-lines-case paragraph '("Hello, world!")))
    (paragraph-lines-case truncated '("Hello, wor"))
    (paragraph-lines-case wrapped '("  Hello,  " "  world!  "))
    (paragraph-lines-case trimmed '("  Hello,  " "  world!  "))))

(test render-paragraph-with-right-alignment
  (let* ((truncated (paragraph "Hello, world!" :alignment :right))
         (wrapped (paragraph-with truncated :wrap :no-trim))
         (trimmed (paragraph-with truncated :wrap :trim)))
    (dolist (paragraph (list truncated wrapped trimmed))
      (paragraph-lines-case paragraph '("  Hello, world!"))
      (paragraph-lines-case paragraph '("Hello, world!")))
    (paragraph-lines-case truncated '("Hello, wor"))
    (paragraph-lines-case wrapped '("    Hello," "    world!"))
    (paragraph-lines-case trimmed '("    Hello," "    world!"))))

(test render-paragraph-with-scroll-offset
  (let* ((text (format nil "This is a~%cool~%multiline~%paragraph."))
         (truncated (paragraph text :scroll '(2 0)))
         (wrapped (paragraph-with truncated :wrap :no-trim))
         (trimmed (paragraph-with truncated :wrap :trim)))
    (dolist (paragraph (list truncated wrapped trimmed))
      (paragraph-lines-case paragraph '("multiline   " "paragraph.  " "            "))
      (paragraph-lines-case paragraph '("multiline   ")))
    (paragraph-lines-case (paragraph-with truncated :scroll '(2 4)) '("iline   " "graph.  "))
    (paragraph-lines-case wrapped '("cool   " "multili" "ne     "))))

(test render-paragraph-with-zero-width-area
  (let ((area (rect 0 0 0 3)))
    (dolist (paragraph (three-paragraphs "Hello, world!"))
      (paragraph-case paragraph (buffer area))
      (paragraph-case (paragraph-with paragraph :scroll '(2 4)) (buffer area)))))

(test render-paragraph-with-zero-height-area
  (let ((area (rect 0 0 10 0)))
    (dolist (paragraph (three-paragraphs "Hello, world!"))
      (paragraph-case paragraph (buffer area))
      (paragraph-case (paragraph-with paragraph :scroll '(2 4)) (buffer area)))))

(test render-paragraph-with-styled-text
  (let ((text (line (list (span "Hello, " (style :fg :red)) (span "world!" (style :fg :blue)))))
        (expected (buffer-from-lines '("Hello, world!"))))
    (buffer-set-style expected (rect 0 0 7 1) (style :fg :red :bg :green))
    (buffer-set-style expected (rect 7 0 6 1) (style :fg :blue :bg :green))
    (dolist (paragraph (three-paragraphs text :style (style :bg :green)))
      (paragraph-case paragraph expected))))

(test render-paragraph-with-special-characters
  (dolist (paragraph (three-paragraphs "Hello, <world>!"))
    (paragraph-lines-case paragraph '("Hello, <world>!"))
    (paragraph-lines-case paragraph '("Hello, <world>!     "))
    (paragraph-lines-case paragraph '("Hello, <world>!     " "                    "))
    (paragraph-lines-case paragraph '("Hello, <world>!" "               "))))

(test render-paragraph-with-ascii-and-background
  (let ((buffer (buffer (rect 0 0 10 1))))
    (render (paragraph "abc" :style (style :bg :green)) (rect 0 0 10 1) buffer)
    (dotimes (x 10)
      (is (eq :green (cell-bg (buffer-ref buffer x 0))) "Cell ~D should have a green bg" x))))

(test render-paragraph-with-fullwidth-and-background
  ;; each of the three characters is 2 columns wide
  (let ((buffer (buffer (rect 0 0 10 1))))
    (render (paragraph (u #x3042 #x3044 #x3046) :style (style :bg :green)) (rect 0 0 10 1) buffer)
    (loop for x in '(0 2 4)
          for symbol in (list (u #x3042) (u #x3044) (u #x3046))
          do (is (string= symbol (cell-symbol (buffer-ref buffer x 0))))
             (is (= 2 (cell-width (buffer-ref buffer x 0)))))
    ;; the cells that are hidden by a wide character have the background too
    (dotimes (x 10)
      (is (eq :green (cell-bg (buffer-ref buffer x 0))) "Cell ~D should have a green bg" x))))

(test render-paragraph-with-halfwidth-katakana-dakuten-and-background
  ;; each grapheme (a katakana and its dakuten) is 2 columns wide
  (let ((buffer (buffer (rect 0 0 10 1))))
    (render (paragraph (u #xFF76 #xFF9E #xFF77 #xFF9E #xFF78 #xFF9E) :style (style :bg :green)) (rect 0 0 10 1) buffer)
    (loop for x in '(0 2 4)
          for symbol in (list (u #xFF76 #xFF9E) (u #xFF77 #xFF9E) (u #xFF78 #xFF9E))
          do (is (string= symbol (cell-symbol (buffer-ref buffer x 0))))
             (is (= 2 (cell-width (buffer-ref buffer x 0)))))
    (dotimes (x 10)
      (is (eq :green (cell-bg (buffer-ref buffer x 0))) "Cell ~D should have a green bg" x))))

(test render-paragraph-with-unicode-characters
  (let* ((text (u #x3053 #x3093 #x306B #x3061 #x306F ", " #x4E16 #x754C "! " #x1F603))
         (truncated (paragraph text))
         (wrapped (paragraph text :wrap :no-trim))
         (trimmed (paragraph text :wrap :trim)))
    (dolist (paragraph (list truncated wrapped trimmed))
      (paragraph-lines-case paragraph (list (u #x3053 #x3093 #x306B #x3061 #x306F ", " #x4E16 #x754C "! " #x1F603)))
      (paragraph-lines-case paragraph (list (u #x3053 #x3093 #x306B #x3061 #x306F ", " #x4E16 #x754C "! " #x1F603 "     "))))
    (paragraph-lines-case truncated (list (u #x3053 #x3093 #x306B #x3061 #x306F ", " #x4E16 " ")))
    (paragraph-lines-case wrapped (list (u #x3053 #x3093 #x306B #x3061 #x306F ",    ") (u #x4E16 #x754C "! " #x1F603 "      ")))
    (paragraph-lines-case trimmed (list (u #x3053 #x3093 #x306B #x3061 #x306F ",    ") (u #x4E16 #x754C "! " #x1F603 "      ")))))

(test paragraph-can-be-stylized
  (is (equalp (style :fg :black :bg :white :add-modifier :bold :sub-modifier :dim)
              (paragraph-style (not-dim (bold (on-white (black (paragraph ""))))))))
  (is (equalp (style :fg :red) (style-of (restyle (paragraph "") (style :fg :red))))))

(test paragraph-count-rendered-lines
  (let ((paragraph (paragraph "Hello World")))
    (is (= 1 (paragraph-line-count paragraph 20)))
    (is (= 1 (paragraph-line-count paragraph 10))))
  (dolist (wrap '(:no-trim :trim))
    (let ((paragraph (paragraph "Hello World" :wrap wrap)))
      (is (= 1 (paragraph-line-count paragraph 20)))
      (is (= 2 (paragraph-line-count paragraph 10)))))
  (let* ((text (string-trim " " (repeat-string "Hello World " 100)))
         (paragraph (paragraph text)))
    (is (= 1 (paragraph-line-count paragraph 11)))
    (is (= 1 (paragraph-line-count paragraph 6)))
    (dolist (wrap '(:no-trim :trim))
      (let ((paragraph (paragraph-with paragraph :wrap wrap)))
        (is (= 100 (paragraph-line-count paragraph 11)))
        (is (= 200 (paragraph-line-count paragraph 6)))))))

(test paragraph-rendered-line-count-accounts-block
  (flet ((lines-for (block width &optional wrap)
           (paragraph-line-count (paragraph "Hello World" :block block :wrap wrap) width)))
    (is (= 1 (lines-for (make-block) 20)))
    (is (= 1 (lines-for (make-block) 10)))
    (is (= 2 (lines-for (make-block :borders :top) 20)))
    (is (= 2 (lines-for (make-block :borders :top) 10)))
    (is (= 2 (lines-for (make-block :borders :bottom) 20)))
    (is (= 2 (lines-for (make-block :borders :bottom) 10)))
    (is (= 3 (lines-for (make-block :borders '(:top :bottom)) 20)))
    (is (= 3 (lines-for (make-block :borders '(:top :bottom)) 10)))
    (is (= 3 (lines-for (bordered-block) 20)))
    (is (= 3 (lines-for (bordered-block) 10)))
    (dolist (wrap '(:trim :no-trim))
      (is (= 3 (lines-for (bordered-block) 20 wrap)))
      (is (= 4 (lines-for (bordered-block) 10 wrap)))))
  (let ((text (string-trim " " (repeat-string "Hello World " 100))))
    (flet ((lines-for (block width)
             (paragraph-line-count (paragraph text :block block) width)))
      (is (= 1 (lines-for (make-block) 11)))
      (is (= 3 (lines-for (bordered-block) 11)))
      (is (= 3 (lines-for (bordered-block) 6)))
      (is (= 2 (lines-for (make-block :borders :top) 11)))
      (is (= 2 (lines-for (make-block :borders :top) 6)))
      (is (= 2 (lines-for (make-block :borders :bottom) 11)))
      (is (= 2 (lines-for (make-block :borders :bottom) 6)))
      (is (= 1 (lines-for (make-block :borders '(:left :right)) 11)))
      (is (= 1 (lines-for (make-block :borders '(:left :right)) 6))))))

(test paragraph-line-count-of-zero-width
  (is (zerop (paragraph-line-count (paragraph "Hello World" :wrap :trim) 0)))
  (is (zerop (paragraph-line-count (paragraph "Hello World") 0))))

(test paragraph-line-width
  (is (= 11 (paragraph-line-width (paragraph "Hello World"))))
  (dolist (wrap '(:no-trim :trim))
    (is (= 11 (paragraph-line-width (paragraph "Hello World" :wrap wrap)))))
  (let ((text (repeat-string "Hello World " 100)))
    (is (= 1200 (paragraph-line-width (paragraph text))))
    (dolist (wrap '(:no-trim :trim))
      (is (= 1200 (paragraph-line-width (paragraph text :wrap wrap)))))))

(test paragraph-line-width-accounts-for-block
  (is (= 13 (paragraph-line-width (paragraph "Hello World" :block (bordered-block)))))
  (is (= 12 (paragraph-line-width (paragraph "Hello World" :block (make-block :borders :left)))))
  (dolist (wrap '(:trim :no-trim))
    (is (= 12 (paragraph-line-width (paragraph "Hello World" :block (make-block :borders :left)
                                                             :wrap wrap))))))

(test paragraph-alignment-helpers
  (is (eq :left (paragraph-alignment (left-aligned (paragraph "Hello, world!")))))
  (is (eq :center (paragraph-alignment (centered (paragraph "Hello, world!")))))
  (is (eq :right (paragraph-alignment (right-aligned (paragraph "Hello, world!"))))))

(test inherit-text-alignment
  (is (eq :left (paragraph-alignment (paragraph (left-aligned (text "Hello, world!"))))))
  (is (eq :center (paragraph-alignment (paragraph (centered (text "Hello, world!"))))))
  (is (eq :right (paragraph-alignment (paragraph (right-aligned (text "Hello, world!")))))))

(test paragraph-alignment-keyword-overrides-the-text
  (is (eq :right (paragraph-alignment (paragraph (centered (text "x")) :alignment :right)))))

(test paragraph-block-text-style
  ;; regression test for ratatui issue 990: a paragraph with a block and styled text
  (let ((paragraph (paragraph (text "Styled text" :style (style :fg :green))
                              :block (bordered-block)))
        (buffer (buffer (rect 0 0 20 3)))
        (expected (buffer-from-lines (list (u #x250C (rep #x2500 18) #x2510) (u #x2502 "Styled text       " #x2502)
                                       (u #x2514 (rep #x2500 18) #x2518)))))
    (render paragraph (rect 0 0 20 3) buffer)
    (buffer-set-style expected (rect 1 1 11 1) (style :fg :green))
    (assert-buffer= expected buffer)))

(test render-paragraph-out-of-bounds
  (dolist (area (list (rect 0 5 15 1) (rect 20 0 15 1) (rect 20 5 15 1)))
    (let ((buffer (buffer (rect 0 0 10 3))))
      (render (paragraph "Beyond the pale") area buffer)
      (assert-buffer= (buffer-from-lines (make-list 3 :initial-element (spaces 10))) buffer))))

(test paragraph-partial-out-of-bounds
  (let ((buffer (buffer (rect 0 0 15 3))))
    (render (paragraph "Hello World") (rect 10 0 10 3) buffer)
    (assert-buffer= (buffer-from-lines '("          Hello" "               " "               "))
                    buffer)))

(test render-in-minimal-buffer
  ;; This must not signal an error, even if the buffer is too small for the paragraph
  (let ((buffer (buffer (rect 0 0 1 1))))
    (render (paragraph "Lorem ipsum") (buffer-area buffer) buffer)
    (assert-buffer= (buffer-from-lines '("L")) buffer)))

(test render-in-zero-size-buffer
  (let ((buffer (buffer (rect-zero))))
    (render (paragraph "Lorem ipsum") (buffer-area buffer) buffer)
    (is (zerop (length (buffer-content buffer))))))

(test paragraph-scrolls-wrapped-text-past-its-end
  ;; scrolling beyond the last line draws nothing
  (let ((buffer (buffer (rect 0 0 5 2))))
    (render (paragraph "abc" :wrap :trim :scroll '(5 0)) (buffer-area buffer) buffer)
    (assert-buffer= (buffer-from-lines '("     " "     ")) buffer)))

(test paragraph-with-keeps-and-removes-parts
  (let* ((paragraph (paragraph "x" :block (bordered-block) :wrap :trim :scroll '(1 2)))
         (same (paragraph-with paragraph)))
    (is (eq (paragraph-block paragraph) (paragraph-block same)))
    (is (eq :trim (paragraph-wrap same)))
    (is (equal '(1 2) (paragraph-scroll same)))
    (is (null (paragraph-block (paragraph-with paragraph :block nil))))
    (is (null (paragraph-wrap (paragraph-with paragraph :wrap nil))))))

(test make-paragraph-is-paragraph
  (is (equalp (paragraph "a b" :wrap :trim :scroll '(1 0) :alignment :center)
              (make-paragraph "a b" :wrap :trim :scroll '(1 0) :alignment :center))))
