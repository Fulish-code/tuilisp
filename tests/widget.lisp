;;;; tests/widget.lisp
;;;;
;;;; The widget protocol and the rendering of strings, spans, lines and texts. Ported from
;;;; ratatui-core/src/widgets/{widget,stateful_widget}.rs and from the `widget` modules of
;;;; ratatui-core/src/text/{span,line,text}.rs. The tests of the WidgetRef and StatefulWidgetRef
;;;; traits (ratatui/src/widgets/) are not ported: in Lisp every widget is used through a
;;;; reference, so there is only one trait.

(in-package #:tuilisp/tests)

(def-suite widget :in tuilisp)
(in-suite widget)

(defun small-buf ()
  (buffer (rect 0 0 10 1)))

(defun empty-like (buffer)
  (buffer (buffer-area buffer)))

(defun cells= (expected buffer)
  "True if the cells of BUFFER are the cells EXPECTED, a list of cells."
  (let ((content (buffer-content buffer)))
    (and (= (length expected) (length content))
         (every #'cell= expected content))))

(defun rendered (widget area-or-width &optional height)
  "A buffer that WIDGET was rendered into, covering the whole of it. The size is given as a
rect, or as a width and a height."
  (let* ((area (if (rect-p area-or-width) area-or-width (rect 0 0 area-or-width height)))
         (buffer (buffer area)))
    (render widget area buffer)
    buffer))

;;; Widget protocol (widgets/widget.rs and stateful_widget.rs)

(defstruct greeting)

(defmethod render ((widget greeting) area buffer)
  (render (line "Hello") area buffer))

(defstruct personal-greeting)

(defmethod render-stateful ((widget personal-greeting) area buffer state)
  (render (line (format nil "Hello ~A" state)) area buffer))

(defstruct bytes-widget)

(defmethod render-stateful ((widget bytes-widget) area buffer state)
  (render (line (format nil "Bytes: ~A" (map 'string #'code-char state))) area buffer))

(defun buf-20 ()
  (buffer (rect 0 0 20 1)))

(test widget-render
  (let ((buf (buf-20)))
    (render (make-greeting) (buffer-area buf) buf)
    (assert-buffer= (buffer-from-lines '("Hello               ")) buf)))

(test widget-render-str
  (let ((buf (buf-20)))
    (render "hello world" (buffer-area buf) buf)
    (assert-buffer= (buffer-from-lines '("hello world         ")) buf)))

(test widget-render-str-truncate
  (let* ((buf (buf-20))
         (area (rect 0 0 11 1)))
    (render "hello world, just hello" area buf)
    (assert-buffer= (buffer-from-lines '("hello world         ")) buf)))

(test widget-render-option
  ;; Some("hello world") renders the string, None renders nothing
  (let ((buf (buf-20)))
    (render "hello world" (buffer-area buf) buf)
    (render nil (buffer-area buf) buf)
    (assert-buffer= (buffer-from-lines '("hello world         ")) buf))
  (let ((buf (buf-20)))
    (render nil (buffer-area buf) buf)
    (assert-buffer= (buffer (rect 0 0 20 1)) buf)))

(test widget-render-stateful
  (let ((buf (buf-20)))
    (render-stateful (make-personal-greeting) (buffer-area buf) buf "world")
    (assert-buffer= (buffer-from-lines '("Hello world         ")) buf)))

(test widget-render-stateful-with-another-type-of-state
  ;; the unsized state type of the Rust test: a byte string
  (let ((buf (buf-20)))
    (render-stateful (make-bytes-widget) (buffer-area buf) buf (map 'vector #'char-code "hello"))
    (assert-buffer= (buffer-from-lines '("Bytes: hello        ")) buf)))

(test widget-frame-dispatches-to-render
  (let* ((buf (buf-20))
         (frame (tuilisp::%frame buf (buffer-area buf) 0)))
    (render-widget frame "hello" (rect 0 0 20 1))
    (render-stateful-widget frame (make-personal-greeting) (rect 0 0 20 1) "you")
    (assert-buffer= (buffer-from-lines '("Hello you           ")) buf)))

;;; Span (text/span.rs, module widget)

(test span-render
  (let* ((style (on-yellow (green (style))))
         (span (span "test content" style))
         (buf (rendered span 15 1))
         (expected (buffer-from-lines (list (list (on-yellow (green "test content")) "   ")))))
    (assert-buffer= expected buf)))

(test span-render-out-of-bounds
  (do-cases ((x y) (20 0) (0 20) (20 20))
    (let ((small (small-buf)))
      (render (span "Hello, World!") (rect x y 10 1) small)
      (assert-buffer= (empty-like small) small))))

(test span-render-truncates-too-long-content
  (let* ((span (span "test content" (on-yellow (green (style)))))
         (buf (buffer (rect 0 0 10 1))))
    (render span (rect 0 0 5 1) buf)
    (assert-buffer= (buffer-from-lines (list (list (on-yellow (green "test ")) "     "))) buf)))

(test span-render-patches-existing-style
  (let* ((span (span "test content" (on-yellow (green (style)))))
         (buf (buffer (rect 0 0 15 1))))
    (buffer-set-style buf (buffer-area buf) (italic (style)))
    (render span (buffer-area buf) buf)
    (assert-buffer= (buffer-from-lines (list (list (italic (on-yellow (green "test content")))
                                                   (italic "   "))))
                    buf)))

(test span-render-multi-width-symbol
  (let* ((span (span (u "test " #x1F603 " content") (on-yellow (green (style)))))
         (buf (rendered span 15 1)))
    (assert-buffer= (buffer-from-lines (list (on-yellow (green (u "test " #x1F603 " content"))))) buf)))

(test span-render-multi-width-symbol-truncates-entire-symbol
  ;; the emoji is 2 columns wide so it does not fit
  (let* ((span (span (u "test " #x1F603 " content") (on-yellow (green (style)))))
         (buf (rendered span 6 1)))
    (assert-buffer= (buffer-from-lines (list (list (on-yellow (green "test ")) " "))) buf)))

(test span-render-overflowing-area-truncates
  (let* ((span (span "test content" (on-yellow (green (style)))))
         (buf (buffer (rect 0 0 15 1))))
    (render span (rect 10 0 20 1) buf)
    (assert-buffer= (buffer-from-lines (list (list "          " (on-yellow (green "test ")))))
                    buf)))

(test span-render-first-zero-width
  (let ((buf (rendered (span (u #x200B "abc")) 3 1)))
    (is (cells= (list (cell (u #x200B "a")) (cell "b") (cell "c")) buf))))

(test span-render-second-zero-width
  (let ((buf (rendered (span (u "a" #x200B "bc")) 3 1)))
    (is (cells= (list (cell (u "a" #x200B)) (cell "b") (cell "c")) buf))))

(test span-render-middle-zero-width
  (let ((buf (rendered (span (u "ab" #x200B "c")) 3 1)))
    (is (cells= (list (cell "a") (cell (u "b" #x200B)) (cell "c")) buf))))

(test span-render-last-zero-width
  (let ((buf (rendered (span (u "abc" #x200B)) 3 1)))
    (is (cells= (list (cell "a") (cell "b") (cell (u "c" #x200B))) buf))))

(test span-render-with-newlines
  (let ((buf (rendered (span (format nil "a~%b")) 2 1)))
    (is (cells= (list (cell "a") (cell "b")) buf))))

(test span-issue-1160
  ;; A zero-width character at the end of the buffer must not run past the edge of the buffer
  (let ((buf (rendered (span (u "Hello" #x200E)) 5 1)))
    (is (cells= (list (cell "H") (cell "e") (cell "l") (cell "l") (cell (u "o" #x200E))) buf))))

;;; Line (text/line.rs, module widget)

(defun hello-world-line ()
  (line (list (span "Hello " (blue (style))) (span "world!" (green (style))))
        :style (italic (style))))

(defun hello-world-expected (lines &key (italic-area (rect 0 0 15 1)) (blue-area (rect 0 0 6 1))
                                     (green-area (rect 6 0 6 1)))
  (let ((expected (buffer-from-lines lines)))
    (buffer-set-style expected italic-area (italic (style)))
    (buffer-set-style expected blue-area (blue (style)))
    (buffer-set-style expected green-area (green (style)))
    expected))

(test line-render
  (let ((buf (rendered (hello-world-line) 15 1)))
    (assert-buffer= (hello-world-expected '("Hello world!   ")) buf)))

(test line-render-out-of-bounds
  (let ((small (small-buf)))
    (render (hello-world-line) (rect 20 20 10 1) small)
    (assert-buffer= (empty-like small) small)))

(test line-render-only-styles-line-area
  (let ((buf (buffer (rect 0 0 20 1))))
    (render (hello-world-line) (rect 0 0 15 1) buf)
    (assert-buffer= (hello-world-expected '("Hello world!        ")) buf)))

(test line-render-only-styles-first-line
  (let ((buf (buffer (rect 0 0 20 2))))
    (render (hello-world-line) (buffer-area buf) buf)
    (assert-buffer= (hello-world-expected '("Hello world!        " "                    ")
                                          :italic-area (rect 0 0 20 1))
                    buf)))

(test line-render-truncates
  (let ((buf (buffer (rect 0 0 10 1))))
    (render (line "Hello world!") (rect 0 0 5 1) buf)
    (assert-buffer= (buffer-from-lines '("Hello     ")) buf)))

(test line-render-centered
  (let ((buf (rendered (centered (hello-world-line)) 15 1)))
    (assert-buffer= (hello-world-expected '(" Hello world!  ")
                                          :blue-area (rect 1 0 6 1) :green-area (rect 7 0 6 1))
                    buf)))

(test line-render-right-aligned
  (let ((buf (rendered (right-aligned (hello-world-line)) 15 1)))
    (assert-buffer= (hello-world-expected '("   Hello world!")
                                          :blue-area (rect 3 0 6 1) :green-area (rect 9 0 6 1))
                    buf)))

(test line-render-truncates-left
  (assert-buffer= (buffer-from-lines '("Hello"))
                  (rendered (left-aligned (line "Hello world")) 5 1)))

(test line-render-truncates-right
  (assert-buffer= (buffer-from-lines '("world"))
                  (rendered (right-aligned (line "Hello world")) 5 1)))

(test line-render-truncates-center
  (assert-buffer= (buffer-from-lines '("lo wo"))
                  (rendered (centered (line "Hello world")) 5 1)))

(test line-regression-1032
  ;; Lines with multi-byte characters used to panic when they were truncated
  (let ((line (line (u #x1F980 " RFC8628 OAuth 2.0 Device Authorization Grant" #x3067 "CLI" #x304B #x3089 "Github" #x306E "access token" #x3092 #x53D6 #x5F97 #x3059 #x308B))))
    (assert-buffer= (buffer-from-lines
                     (list (u #x1F980 " RFC8628 OAuth 2.0 Device Authorization Grant" #x3067 "CLI" #x304B #x3089 "Github" #x306E "access token" #x3092 #x53D6 #x5F97 " ")))
                    (rendered line 83 1))))

(test line-crab-emoji-width
  ;; Documents the width of the crab emoji, which is 2 columns for 1 character and 1 grapheme
  (let ((crab (u #x1F980)))
    (is (= 1 (length crab)))
    (is (= 1 (length (string-graphemes crab))))
    (is (= 2 (string-width crab)))))

(test line-render-truncates-emoji
  (do-cases ((alignment buf-width expected)
             (:left 4 "1234")
             (:left 5 "1234 ")
             (:left 6 (u "1234" #x1F980))
             (:left 7 (u "1234" #x1F980 "7"))
             (:right 4 "7890")
             (:right 5 " 7890")
             (:right 6 (u #x1F980 "7890"))
             (:right 7 (u "4" #x1F980 "7890")))
    (let ((line (line (u "1234" #x1F980 "7890") :alignment alignment)))
      (assert-buffer= (buffer-from-lines (list expected)) (rendered line buf-width 1)))))

(test line-render-truncates-emoji-center
  ;; Centering is tricky because it is not clear whether to take one more character from the
  ;; left or from the right when the width is odd, and the crab is 2 columns wide, so the cut
  ;; can hit its left or its right half.
  (do-cases ((line-width buf-width expected)
             (6 0 "") (6 1 " ") (6 2 (u #x1F980)) (6 3 (u "b" #x1F980)) (6 4 (u "b" #x1F980 "c"))
             (7 0 "") (7 1 " ") (7 2 (u #x1F980)) (7 3 (u #x1F980 "c")) (7 4 (u "b" #x1F980 "c"))
             (8 0 "") (8 1 " ") (8 2 " c") (8 3 (u #x1F980 "c")) (8 4 (u #x1F980 "cd")) (8 5 (u "b" #x1F980 "cd"))
             (9 0 "") (9 1 "c") (9 2 " c") (9 3 " cd") (9 4 (u #x1F980 "cd")) (9 5 (u #x1F980 "cde"))
             (9 6 (u "b" #x1F980 "cde")))
    (let ((line (centered (line (ecase line-width
                                  (6 (u "ab" #x1F980 "cd"))
                                  (7 (u "ab" #x1F980 "cde"))
                                  (8 (u "ab" #x1F980 "cdef"))
                                  (9 (u "ab" #x1F980 "cdefg")))))))
      (assert-buffer= (buffer-from-lines (list expected)) (rendered line buf-width 1)))))

(test line-render-truncates-away-from-0x0
  ;; An emoji that is cut does not overwrite what is already in the buffer, so that a line
  ;; rendered over a border does not leave half an emoji on it.
  (do-cases ((alignment expected)
             (:left (u "XXa" #x1F980 "bcXXX"))
             (:center (u "XX" #x1F980 "bc" #x1F980 "XX"))
             (:right (u "XXXbc" #x1F980 "dXX")))
    (let ((line (line (list (span (u "a" #x1F980 "b")) (span (u "c" #x1F980 "d"))) :alignment alignment))
          (buf (buffer-filled (rect 0 0 10 1) (cell "X"))))
      (render line (rect 2 0 6 1) buf)
      (assert-buffer= (buffer-from-lines (list expected)) buf))))

(test line-render-right-aligned-multi-span
  ;; When two spans follow each other, the first has to be padded by the skipped width. Here
  ;; the first crab does not fit at width 6, which leaves a blank in front.
  (do-cases ((buf-width expected)
             (4 (u "c" #x1F980 "d")) (5 (u "bc" #x1F980 "d")) (6 (u "Xbc" #x1F980 "d")) (7 (u #x1F980 "bc" #x1F980 "d")) (8 (u "a" #x1F980 "bc" #x1F980 "d")))
    (let ((line (right-aligned (line (list (span (u "a" #x1F980 "b")) (span (u "c" #x1F980 "d"))))))
          (buf (buffer-filled (rect 0 0 buf-width 1) (cell "X"))))
      (render line (buffer-area buf) buf)
      (assert-buffer= (buffer-from-lines (list expected)) buf))))

(test line-flag-emoji
  ;; A flag is two characters and one grapheme, 2 columns wide
  (let ((string (u #x1F1FA #x1F1F8 "1234")))
    (is (= 6 (length string)))
    (is (= 5 (length (string-graphemes string))))
    (is (= 6 (string-width string)))))

(test line-render-truncates-flag
  (do-cases ((buf-width expected)
             (1 " ") (2 (u #x1F1FA #x1F1F8)) (3 (u #x1F1FA #x1F1F8 "1")) (4 (u #x1F1FA #x1F1F8 "12")) (5 (u #x1F1FA #x1F1F8 "123")) (6 (u #x1F1FA #x1F1F8 "1234")) (7 (u #x1F1FA #x1F1F8 "1234 ")))
    (assert-buffer= (buffer-from-lines (list expected))
                    (rendered (line (u #x1F1FA #x1F1F8 "1234")) buf-width 1))))

(defparameter *long-part*
  "This is some content with a somewhat long width to be repeated over and over again to create horribly long Line over u16::MAX")

(test line-render-truncates-very-long-line-of-many-spans
  ;; The buffer width is a u16, but a line can be longer
  (do-cases ((alignment expected)
             (:left "This is some content with a some")
             (:right "horribly long Line over u16::MAX"))
    (let* ((min-width (1+ +u16-max+))
           (factor (ceiling min-width (length *long-part*)))
           (line (line (loop repeat factor collect (span *long-part*)) :alignment alignment)))
      (is (>= (line-width line) min-width))
      (assert-buffer= (buffer-from-lines (list expected)) (rendered line 32 1)))))

(test line-render-truncates-very-long-single-span-line
  (do-cases ((alignment expected)
             (:left "This is some content with a some")
             (:right "horribly long Line over u16::MAX"))
    (let* ((min-width (1+ +u16-max+))
           (factor (ceiling min-width (length *long-part*)))
           (content (apply #'concatenate 'string
                           (loop repeat factor collect *long-part*)))
           (line (line (list (span content)) :alignment alignment)))
      (is (>= (line-width line) min-width))
      (assert-buffer= (buffer-from-lines (list expected)) (rendered line 32 1)))))

(test line-render-with-newlines
  (assert-buffer= (buffer-from-lines '("Helloworld!"))
                  (rendered (line (format nil "Hello~%world!")) 11 1)))

;;; spans_after_width, the helper of Line's rendering (not tested on its own in Ratatui)

(test spans-after-width-skips-and-cuts-spans
  (let ((spans (list (span "ab") (span (u "c" #x1F980 "d")) (span "ef"))))
    (flet ((summary (skip)
             (mapcar (lambda (entry)
                       (list (span-content (first entry)) (second entry) (third entry)))
                     (tuilisp::spans-after-width spans skip))))
      (is (equal (list (list "ab" 2 0) (list (u "c" #x1F980 "d") 4 0) (list "ef" 2 0))
                 (summary 0)))
      ;; the first span is skipped, the second is cut in the middle of the crab
      (is (equal (list (list (u #x1F980 "d") 3 0) (list "ef" 2 0))
                 (summary 3)))
      (is (equal (list (list "d" 1 1) (list "ef" 2 0))
                 (summary 4)))
      (is (equal (list (list "ef" 2 0)) (summary 6)))
      (is (null (summary 8))))))

;;; Text (text/text.rs, module widget)

(test text-render
  (let ((area (rect 0 0 5 1)))
    (assert-buffer= (buffer-from-lines '("foo  ")) (rendered (text "foo") area))))

(test text-render-out-of-bounds
  (let ((small (small-buf)))
    (render (text "Hello, world!") (rect 20 20 10 1) small)
    (assert-buffer= (empty-like small) small)))

(test text-render-right-aligned
  (assert-buffer= (buffer-from-lines '("  foo"))
                  (rendered (text "foo" :alignment :right) (rect 0 0 5 1))))

(test text-render-centered-odd
  (assert-buffer= (buffer-from-lines '(" foo "))
                  (rendered (text "foo" :alignment :center) (rect 0 0 5 1))))

(test text-render-centered-even
  (assert-buffer= (buffer-from-lines '(" foo  "))
                  (rendered (text "foo" :alignment :center) (rect 0 0 6 1))))

(test text-render-right-aligned-with-truncation
  (assert-buffer= (buffer-from-lines '("56789"))
                  (rendered (text "123456789" :alignment :right) (rect 0 0 5 1))))

(test text-render-centered-odd-with-truncation
  (assert-buffer= (buffer-from-lines '("34567"))
                  (rendered (text "123456789" :alignment :center) (rect 0 0 5 1))))

(test text-render-centered-even-with-truncation
  (assert-buffer= (buffer-from-lines '("234567"))
                  (rendered (text "123456789" :alignment :center) (rect 0 0 6 1))))

(test text-render-one-line-right
  (let ((text (text (list "foo" (line "bar" :alignment :center)) :alignment :right)))
    (assert-buffer= (buffer-from-lines '("  foo" " bar "))
                    (rendered text (rect 0 0 5 2)))))

(test text-render-only-styles-line-area
  (let* ((area (rect 0 0 5 1))
         (expected (buffer-from-lines '("foo  "))))
    (buffer-set-style expected (rect 0 0 3 1) (style :bg :blue))
    (assert-buffer= expected (rendered (text (on-blue "foo")) area))))

(test text-render-truncates
  (let ((buf (buffer (rect 0 0 6 1)))
        (expected (buffer-from-lines '("foo   "))))
    (render (text (on-blue "foobar")) (rect 0 0 3 1) buf)
    (buffer-set-style expected (rect 0 0 3 1) (style :bg :blue))
    (assert-buffer= expected buf)))
