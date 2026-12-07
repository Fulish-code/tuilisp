;;;; tests/buffer.lisp
;;;;
;;;; Ported from ratatui-core/src/buffer/buffer.rs. Rust's panics are BUFFER-INDEX-ERRORs, and
;;;; diff_iter (the iterator behind Buffer::diff) is BUFFER-DIFF, which returns a list.
;;;; The tests of Buffer::get and get_mut (deprecated aliases of the index operator) and the
;;;; second form of each position (tuple or Position) are covered by BUFFER-CELL and BUFFER-REF
;;;; taking either x and y or a POS.
;;;;
;;;; The text-rendering tests of the widget modules of span.rs, line.rs and text.rs need the
;;;; Widget trait of phase 7 and wait for it.

(in-package #:tuilisp/tests)

(def-suite buffer :in tuilisp)
(in-suite buffer)

(defun join-lines (&rest lines)
  (format nil "~{~A~^~%~}" lines))

(defun symbol-at (buffer index)
  "The symbol of the cell at INDEX in the content of BUFFER."
  (cell-symbol (svref (buffer-content buffer) index)))

(defun diff= (expected actual)
  "True if the diff ACTUAL has the same changes as EXPECTED, a list of (x y cell)."
  (and (= (length expected) (length actual))
       (every (lambda (e a)
                (and (= (first e) (first a))
                     (= (second e) (second a))
                     (cell= (third e) (third a))))
              expected actual)))

(defun diff-has-p (diff x y)
  (find-if (lambda (change) (and (= x (first change)) (= y (second change)))) diff))

(defparameter *index-error* "index outside of buffer: the area is 10x10+10+10 but index is")

(defun error-text (thunk)
  "The text of the error THUNK signals, or NIL if it signals none."
  (handler-case (progn (funcall thunk) nil)
    (error (condition) (princ-to-string condition))))

;;; Debug output

(test buffer-debug-empty-buffer
  (is (string= (join-lines "Buffer {" "    area: 0x0+0+0" "}")
               (buffer-debug-string (buffer (rect-zero))))))

(test buffer-debug-grapheme-override
  (is (string= (join-lines "Buffer {"
                           "    area: 4x1+0+0,"
                           "    content: ["
                           (u "        \"a" #x1F980 "b\", // hidden by multi-width symbols: [(2, \" \")]")
                           "    ],"
                           "    styles: ["
                           "        x: 0, y: 0, fg: Reset, bg: Reset, underline: Reset, modifier: NONE,"
                           "    ]"
                           "}")
               (buffer-debug-string (buffer-from-lines (list (u "a" #x1F980 "b")))))))

(test buffer-debug-some-example
  (let ((buffer (buffer (rect 0 0 12 2))))
    (buffer-set-string buffer 0 0 "Hello World!" (style))
    (buffer-set-string buffer 0 1 "G'day World!"
                       (style :fg :green :bg :yellow :add-modifier :bold))
    (is (string= (join-lines "Buffer {"
                             "    area: 12x2+0+0,"
                             "    content: ["
                             "        \"Hello World!\","
                             "        \"G'day World!\","
                             "    ],"
                             "    styles: ["
                             "        x: 0, y: 0, fg: Reset, bg: Reset, underline: Reset, modifier: NONE,"
                             "        x: 0, y: 1, fg: Green, bg: Yellow, underline: Reset, modifier: BOLD,"
                             "    ]"
                             "}")
                 (buffer-debug-string buffer)))))

(test buffer-print
  (is (string= "#<BUFFER 5x2+3+4>" (prin1-to-string (buffer (rect 3 4 5 2))))))

;;; Coordinates

(test buffer-translates-to-and-from-coordinates
  (let* ((buffer (buffer (rect 200 100 50 80)))
         (last (1- (length (buffer-content buffer)))))
    ;; the first cell is at the upper left corner
    (is (equal '(200 100) (multiple-value-list (buffer-pos-of buffer 0))))
    (is (= 0 (buffer-index-of buffer 200 100)))
    ;; the last cell is in the lower right
    (is (equal '(249 179) (multiple-value-list (buffer-pos-of buffer last))))
    (is (= last (buffer-index-of buffer 249 179)))))

(test buffer-pos-of-signals-out-of-bounds
  ;; there are 100 cells; zero-indexed means that 100 would be the 101st cell
  (let ((buffer (buffer (rect 0 0 10 10))))
    (is (search "outside the buffer" (error-text (lambda () (buffer-pos-of buffer 100)))))
    (signals buffer-index-error (buffer-pos-of buffer -1))))

(test buffer-index-of-signals-out-of-bounds
  (do-cases ((x y) (9 10) (10 9) (20 10) (10 20))
    (is (search *index-error*
                  (error-text (lambda () (buffer-index-of (buffer (rect 10 10 10 10)) x y)))))))

(test buffer-cell
  (let ((buffer (buffer-from-lines (list "Hello" "World")))
        (expected (cell-set-symbol (cell) "H")))
    (is (cell= expected (buffer-cell buffer 0 0)))
    (is (null (buffer-cell buffer 10 10)))
    (is (cell= expected (buffer-cell buffer (pos 0 0))))
    (is (null (buffer-cell buffer (pos 10 10))))))

(test buffer-cell-can-be-changed
  (let ((buffer (buffer-from-lines (list "Hello" "World")))
        (expected (cell-set-symbol (cell) "H")))
    (is (cell= expected (buffer-cell buffer 0 0)))
    (cell-set-symbol (buffer-cell buffer 1 1) "0")
    (is (string= "0" (cell-symbol (buffer-cell buffer (pos 1 1)))))
    (is (null (buffer-cell buffer 10 10)))
    (is (null (buffer-cell buffer (pos 10 10))))))

(test buffer-ref
  (let ((buffer (buffer-from-lines (list "Hello" "World")))
        (expected (cell-set-symbol (cell) "H")))
    (is (cell= expected (buffer-ref buffer 0 0)))
    (is (cell= expected (buffer-ref buffer (pos 0 0))))))

(test buffer-ref-signals-out-of-bounds
  (do-cases ((x y) (9 10) (10 9) (20 10) (10 20))
    (is (search *index-error*
                  (error-text (lambda () (buffer-ref (buffer (rect 10 10 10 10)) x y)))))))

(test buffer-ref-can-be-changed
  (let ((buffer (buffer-from-lines (list "Cat" "Dog"))))
    (cell-set-symbol (buffer-ref buffer 0 0) "B")
    (cell-set-symbol (buffer-ref buffer (pos 0 1)) "L")
    (assert-buffer= (buffer-from-lines (list "Bat" "Log")) buffer)))

(test buffer-ref-change-signals-out-of-bounds
  (do-cases ((x y) (9 10) (10 9) (20 10) (10 20))
    (let ((buffer (buffer (rect 10 10 10 10))))
      (is (search *index-error*
                  (error-text (lambda () (cell-set-symbol (buffer-ref buffer x y) "A"))))))))

(test buffer-index-pos-of-u16-max
  ;; regression test for ratatui issue 1441: indexes above 65535
  (let ((buffer (buffer (rect 0 0 256 257))))
    (is (= 65535 (buffer-index-of buffer 255 255)))
    (is (equal '(255 255) (multiple-value-list (buffer-pos-of buffer 65535))))
    (is (= 65536 (buffer-index-of buffer 0 256)))
    (is (equal '(0 256) (multiple-value-list (buffer-pos-of buffer 65536))))
    (is (= 65537 (buffer-index-of buffer 1 256)))
    (is (equal '(1 256) (multiple-value-list (buffer-pos-of buffer 65537))))
    (is (= 65791 (buffer-index-of buffer 255 256)))
    (is (equal '(255 256) (multiple-value-list (buffer-pos-of buffer 65791))))))

;;; Writing text

(test buffer-set-string
  (let ((buffer (buffer (rect 0 0 5 1))))
    ;; zero width
    (buffer-set-stringn buffer 0 0 "aaa" 0 (style))
    (assert-buffer= (buffer-from-lines (list "     ")) buffer)

    (buffer-set-string buffer 0 0 "aaa" (style))
    (assert-buffer= (buffer-from-lines (list "aaa  ")) buffer)

    ;; width limit
    (buffer-set-stringn buffer 0 0 "bbbbbbbbbbbbbb" 4 (style))
    (assert-buffer= (buffer-from-lines (list "bbbb ")) buffer)

    (buffer-set-string buffer 0 0 "12345" (style))
    (assert-buffer= (buffer-from-lines (list "12345")) buffer)

    ;; width truncation
    (buffer-set-string buffer 0 0 "123456" (style))
    (assert-buffer= (buffer-from-lines (list "12345")) buffer)

    ;; several lines
    (setf buffer (buffer (rect 0 0 5 2)))
    (buffer-set-string buffer 0 0 "12345" (style))
    (buffer-set-string buffer 0 1 "67890" (style))
    (assert-buffer= (buffer-from-lines (list "12345" "67890")) buffer)))

(test buffer-set-stringn-returns-the-end-position
  (let ((buffer (buffer (rect 0 0 5 1))))
    (is (equal '(3 0) (multiple-value-list (buffer-set-stringn buffer 0 0 "abc" 10 (style)))))
    (is (equal '(5 0) (multiple-value-list (buffer-set-string buffer 2 0 "abcdef" (style)))))
    (is (equal '(2 0) (multiple-value-list (buffer-set-stringn buffer 2 0 "" 10 (style)))))))

(test buffer-set-string-multi-width-overwrite
  (let ((buffer (buffer (rect 0 0 5 1))))
    (buffer-set-string buffer 0 0 "aaaaa" (style))
    (buffer-set-string buffer 0 0 (u #x79F0 #x53F7) (style))
    (assert-buffer= (buffer-from-lines (list (u #x79F0 #x53F7 "a"))) buffer)))

(test buffer-set-string-zero-width
  (is (= 0 (string-cell-width (u #x200B))))
  (let ((buffer (buffer (rect 0 0 1 1))))
    ;; leading grapheme with zero width
    (buffer-set-stringn buffer 0 0 (u #x200B "a") 1 (style))
    (assert-buffer= (buffer-from-lines (list "a")) buffer)
    ;; trailing grapheme with zero width
    (buffer-set-stringn buffer 0 0 (u "a" #x200B) 1 (style))
    (assert-buffer= (buffer-from-lines (list "a")) buffer)))

(test buffer-set-string-double-width
  (let ((buffer (buffer (rect 0 0 5 1))))
    (buffer-set-string buffer 0 0 (u #x30B3 #x30F3) (style))
    (assert-buffer= (buffer-from-lines (list (u #x30B3 #x30F3 " "))) buffer)
    ;; only one space left
    (buffer-set-string buffer 0 0 (u #x30B3 #x30F3 #x30D4) (style))
    (assert-buffer= (buffer-from-lines (list (u #x30B3 #x30F3 " "))) buffer)))

(test buffer-set-string-halfwidth-katakana-with-dakuten
  (let ((area (rect 0 0 5 1)))
    ;; fullwidth katakana: 2 cells
    (let ((buffer (buffer area))
          (expected (buffer area)))
      (buffer-set-string buffer 0 0 (u #x30AC) (style))
      (buffer-set-string expected 0 0 (u #x30AC) (style))
      (assert-buffer= expected buffer))

    ;; halfwidth katakana without dakuten: 1 cell
    (let ((buffer (buffer area)))
      (buffer-set-string buffer 0 0 (u #xFF76) (style))
      (is (string= (u #xFF76) (symbol-at buffer 0)))
      (is (string= " " (symbol-at buffer 1))))

    ;; halfwidth katakana and a non-combining dakuten: the cluster takes 2 cells
    (let ((buffer (buffer area)))
      (buffer-set-string buffer 0 0 (u #xFF76 #xFF9E) (style))
      (is (string= (u #xFF76 #xFF9E) (symbol-at buffer 0)))
      (is (string= " " (symbol-at buffer 1)))
      (is (string= " " (symbol-at buffer 2))))

    ;; the same with a non-combining handakuten
    (let ((buffer (buffer area)))
      (buffer-set-string buffer 0 0 (u #xFF8A #xFF9F) (style))
      (is (string= (u #xFF8A #xFF9F) (symbol-at buffer 0)))
      (is (string= " " (symbol-at buffer 1)))
      (is (string= " " (symbol-at buffer 2))))

    ;; several clusters with dakuten: 2 cells each
    (let ((buffer (buffer area)))
      (buffer-set-string buffer 0 0 (u #xFF76 #xFF9E #xFF77 #xFF9E) (style))
      (is (string= (u #xFF76 #xFF9E) (symbol-at buffer 0)))
      (is (string= " " (symbol-at buffer 1)))
      (is (string= (u #xFF77 #xFF9E) (symbol-at buffer 2)))
      (is (string= " " (symbol-at buffer 3)))
      (is (string= " " (symbol-at buffer 4))))

    ;; only the first 2 clusters fit (4 cells out of 5)
    (let ((buffer (buffer area)))
      (buffer-set-string buffer 0 0 (u #xFF76 #xFF9E #xFF77 #xFF9E #xFF78 #xFF9E) (style))
      (is (string= (u #xFF76 #xFF9E) (symbol-at buffer 0)))
      (is (string= " " (symbol-at buffer 1)))
      (is (string= (u #xFF77 #xFF9E) (symbol-at buffer 2)))
      (is (string= " " (symbol-at buffer 3)))
      (is (string= " " (symbol-at buffer 4))))))

(test buffer-set-string-combining-vs-halfwidth-dakuten
  (let ((area (rect 0 0 5 1)))
    ;; the combining dakuten (U+3099) makes a cluster of width 1
    (let* ((buffer (buffer area))
           (x (buffer-set-stringn buffer 0 0 (u #xFF76 #x3099) +u16-max+ (style))))
      (is (string= (u #xFF76 #x3099) (symbol-at buffer 0)))
      (is (= 1 (cell-width (svref (buffer-content buffer) 0))))
      (is (= 1 x)))
    ;; the non-combining halfwidth dakuten (U+FF9E) makes a cluster of width 2
    (let* ((buffer (buffer area))
           (x (buffer-set-stringn buffer 0 0 (u #xFF76 #xFF9E) +u16-max+ (style))))
      (is (string= (u #xFF76 #xFF9E) (symbol-at buffer 0)))
      (is (= 2 (cell-width (svref (buffer-content buffer) 0))))
      (is (= 2 x)))))

(test buffer-set-line-raw
  (do-cases ((content expected)
             ("" "     ")
             ("1" "1    ")
             ("12345" "12345")
             ("123456" "12345"))
    (let ((buffer (buffer (rect 0 0 5 1))))
      (buffer-set-line buffer 0 0 (line content) 5)
      ;; with-lines would not do here, since it calls buffer-set-line
      (let ((expected-buffer (buffer (buffer-area buffer))))
        (buffer-set-string expected-buffer 0 0 expected (style))
        (assert-buffer= expected-buffer buffer)))))

(test buffer-set-line-styled
  (do-cases ((content expected)
             ("" "     ")
             ("1" "1    ")
             ("12345" "12345")
             ("123456" "12345"))
    (let ((buffer (buffer (rect 0 0 5 1))))
      (buffer-set-line buffer 0 0 (line content :style :blue) 5)
      ;; set-line only sets the style of the cells it writes (unlike rendering a line)
      (is (string= expected
                   (apply #'concatenate 'string
                          (map 'list #'cell-symbol (buffer-content buffer)))))
      (is (equal (append (make-list (min (length content) 5) :initial-element :blue)
                         (make-list (max 0 (- 5 (length content))) :initial-element :reset))
                 (map 'list #'cell-fg (buffer-content buffer)))))))

(test buffer-set-line-patches-the-style-of-each-span
  (let ((buffer (buffer (rect 0 0 6 1)))
        (line (line (list (red "ab") (span "cd" (style :fg :blue :add-modifier :bold)))
                    :style (style :bg :white :fg :green))))
    (multiple-value-bind (x y) (buffer-set-line buffer 0 0 line 6)
      (is (= 4 x))
      (is (= 0 y)))
    (is (equal '(:red :red :blue :blue :reset :reset)
               (map 'list #'cell-fg (buffer-content buffer))))
    (is (equal '(:white :white :white :white :reset :reset)
               (map 'list #'cell-bg (buffer-content buffer))))
    (is (equal '(0 0 1 1 0 0) (map 'list #'cell-modifier (buffer-content buffer))))))

(test buffer-set-line-stops-at-max-width
  (let ((buffer (buffer (rect 0 0 8 1))))
    (multiple-value-bind (x y) (buffer-set-line buffer 1 0 (list "abc" "def") 4)
      (is (= 5 x))
      (is (= 0 y)))
    (assert-buffer= (buffer-from-lines (list " abcd   ")) buffer)))

(test buffer-set-span
  (let ((buffer (buffer (rect 0 0 6 1))))
    (multiple-value-bind (x y) (buffer-set-span buffer 1 0 (red "hello") 4)
      (is (= 5 x))
      (is (= 0 y)))
    (assert-buffer= (buffer-from-lines (list (list " " (red "hell") " "))) buffer)))

(test buffer-set-style
  (let ((buffer (buffer-from-lines (list "aaaaa" "bbbbb" "ccccc"))))
    (buffer-set-style buffer (rect 0 1 5 1) (red (style)))
    (assert-buffer= (buffer-from-lines (list "aaaaa" (red "bbbbb") "ccccc")) buffer)))

(test buffer-set-style-does-not-fail-when-out-of-area
  (let ((buffer (buffer-from-lines (list "aaaaa" "bbbbb" "ccccc"))))
    (buffer-set-style buffer (rect 0 1 10 3) (red (style)))
    (assert-buffer= (buffer-from-lines (list "aaaaa" (red "bbbbb") (red "ccccc"))) buffer)))

(test buffer-from-lines
  (let ((buffer (buffer-from-lines (list (u #x250C #x2500 #x2500 #x2500 #x2500 #x2500 #x2500 #x2500 #x2500 #x2510)
                                     (u #x2502 #x30B3 #x30F3 #x30D4 #x30E5 #x2502)
                                     (u #x2502 #x30FC "a " #x4E0A #x3067 #x2502)
                                     (u #x2514 #x2500 #x2500 #x2500 #x2500 #x2500 #x2500 #x2500 #x2500 #x2518)))))
    (is (= 0 (rect-x (buffer-area buffer))))
    (is (= 0 (rect-y (buffer-area buffer))))
    (is (= 10 (rect-width (buffer-area buffer))))
    (is (= 4 (rect-height (buffer-area buffer))))))

(test buffer-from-lines-accepts-line-designators
  (let ((buffer (buffer (rect 0 0 3 2))))
    (buffer-set-string buffer 0 0 "foo" (red (style)))
    (buffer-set-string buffer 0 1 "bar" (blue (style)))
    (assert-buffer= (buffer-from-lines (list (red "foo") (blue "bar"))) buffer)))

(test buffer-from-lines-empty
  (is (equalp (rect 0 0 0 0) (buffer-area (buffer-from-lines (list )))))
  (is (equalp (rect 0 0 0 2) (buffer-area (buffer-from-lines (list "" ""))))))

;;; Control sequences and emoji

(test buffer-control-sequence-rendered-full
  (let* ((text (u "I " 27 "[0;36mwas" 27 "[0m here!"))
         (buffer (buffer-filled (rect 0 0 25 3) (cell "x"))))
    (buffer-set-string buffer 1 1 text (style))
    (assert-buffer= (buffer-from-lines (list "xxxxxxxxxxxxxxxxxxxxxxxxx"
                                         "xI [0;36mwas[0m here!xxxx"
                                         "xxxxxxxxxxxxxxxxxxxxxxxxx"))
                    buffer)))

(test buffer-control-sequence-rendered-partially
  (let* ((text (u "I " 27 "[0;36mwas" 27 "[0m here!"))
         (buffer (buffer-filled (rect 0 0 11 3) (cell "x"))))
    (buffer-set-string buffer 1 1 text (style))
    (assert-buffer= (buffer-from-lines (list "xxxxxxxxxxx"
                                         "xI [0;36mwa"
                                         "xxxxxxxxxxx"))
                    buffer)))

(test buffer-renders-emoji
  ;; emoji contain characters that must stay part of the emoji
  (do-cases ((input expected)
             ;; shrug without gender or skin tone: width 2, like every emoji
             ((u #x1F937) (u #x1F937 "xxxxx"))
             ;; a brown bear, a zero-width joiner and a snowflake: one emoji of width 2
             ((u #x1F43B #x200D #x2744 #xFE0F) (u #x1F43B #x200D #x2744 #xFE0F "xxxxx"))
             ;; an eye, a zero-width joiner and a speech bubble, both with emoji variation selectors
             ((u #x1F441 #xFE0F #x200D #x1F5E8 #xFE0F) (u #x1F441 #xFE0F #x200D #x1F5E8 #xFE0F "xxxxx"))
             ;; a keycap: a symbol and VS16 for emoji presentation, one grapheme of width 2
             ((u #x2328 #xFE0F) (u #x2328 #xFE0F "xxxxx")))
    (let ((buffer (buffer-filled (rect 0 0 7 1) (cell "x"))))
      (buffer-set-string buffer 0 0 input (style))
      (assert-buffer= (buffer-from-lines (list expected)) buffer))))

;;; Creating, resizing and resetting

(test buffer-empty
  (let ((buffer (buffer (rect 2 3 4 5))))
    (is (= 20 (length (buffer-content buffer))))
    (is (every (lambda (cell) (cell= (cell) cell)) (buffer-content buffer)))
    (is (equalp (rect 2 3 4 5) (buffer-area buffer)))))

(test buffer-default-is-empty
  (let ((buffer (buffer (rect-zero))))
    (is (zerop (length (buffer-content buffer))))
    (is (equalp (rect-zero) (buffer-area buffer)))))

(test buffer-filled
  (let ((buffer (buffer-filled (rect 0 0 2 2) (cell-set-fg (cell "a") :red))))
    (assert-buffer= (buffer-from-lines (list (list (red "aa")) (list (red "aa")))) buffer)
    ;; the cells are separate copies
    (cell-set-symbol (buffer-ref buffer 0 0) "b")
    (is (string= "a" (symbol-at buffer 1)))))

(test buffer-copy
  (let* ((buffer (buffer-from-lines (list "ab")))
         (copy (copy-buffer buffer)))
    (assert-buffer= buffer copy)
    (cell-set-symbol (buffer-ref copy 0 0) "x")
    (is (string= "a" (symbol-at buffer 0)))))

(test buffer-equality
  (is (buffer= (buffer-from-lines (list "ab")) (buffer-from-lines (list "ab"))))
  (is (not (buffer= (buffer-from-lines (list "ab")) (buffer-from-lines (list "ac")))))
  (is (not (buffer= (buffer-from-lines (list "ab")) (buffer-from-lines (list "ab" "cd")))))
  (let ((moved (buffer-from-lines (list "ab"))))
    (setf (buffer-area moved) (rect 1 0 2 1))
    (is (not (buffer= (buffer-from-lines (list "ab")) moved)))))

(test buffer-resize-grows
  (let ((buffer (buffer-from-lines (list "ab" "cd"))))
    (buffer-resize buffer (rect 0 0 2 3))
    (is (equalp (rect 0 0 2 3) (buffer-area buffer)))
    (assert-buffer= (buffer-from-lines (list "ab" "cd" "  ")) buffer)))

(test buffer-resize-shrinks
  (let ((buffer (buffer-from-lines (list "ab" "cd"))))
    (buffer-resize buffer (rect 0 0 2 1))
    (assert-buffer= (buffer-from-lines (list "ab")) buffer)))

(test buffer-reset
  (let ((buffer (buffer-from-lines (list (red "ab") "cd"))))
    (buffer-reset buffer)
    (assert-buffer= (buffer (rect 0 0 2 2)) buffer)))

;;; Merging

(test buffer-merge
  (do-cases ((one two expected)
             ((rect 0 0 2 2) (rect 0 2 2 2) '("11" "11" "22" "22"))
             ((rect 2 2 2 2) (rect 0 0 2 2) '("22  " "22  " "  11" "  11")))
    (let ((one (buffer-filled one (cell "1")))
          (two (buffer-filled two (cell "2"))))
      (buffer-merge one two)
      (assert-buffer= (buffer-from-lines expected) one))))

(test buffer-merge-with-offset
  (let ((one (buffer-filled (rect 3 3 2 2) (cell "1")))
        (two (buffer-filled (rect 1 1 3 4) (cell "2")))
        (expected (buffer-from-lines (list "222 " "222 " "2221" "2221"))))
    (buffer-merge one two)
    (setf (buffer-area expected) (rect 1 1 4 4))
    (assert-buffer= expected one)))

(test buffer-merge-skip
  (do-cases ((skip-one skip-two expected)
             (:none :skip '(:none :none :skip :skip :skip :skip))
             (:skip :none '(:skip :skip :none :none :none :none)))
    (let ((one (buffer-filled (rect 0 0 2 2) (cell-set-diff-option (cell "1") skip-one)))
          (two (buffer-filled (rect 0 1 2 2) (cell-set-diff-option (cell "2") skip-two))))
      (buffer-merge one two)
      (is (equal expected (map 'list #'cell-diff-option (buffer-content one)))))))

(test buffer-merge-diff-idempotent
  (let ((prev (buffer-from-lines (list "123")))
        (next (buffer-from-lines (list "456"))))
    (buffer-merge prev next)
    (is (null (buffer-diff prev next)))))

(test buffer-merge-diff-forced-width
  (let ((prev (buffer-from-lines (list "123")))
        (next (buffer (rect 0 0 3 1))))
    (cell-set-diff-option (cell-set-symbol (buffer-ref next 0 0) "456") '(:forced-width 3))
    (buffer-merge prev next)
    (is (null (buffer-diff prev next)))))

(test buffer-merge-diff-link
  (let ((prev (buffer-from-lines (list (make-string 4 :initial-element #\_))))
        (next (buffer (rect 0 0 4 1))))
    ;; squeeze everything into the first cell, the remaining cells are irrelevant
    (cell-set-diff-option
     (cell-set-symbol (buffer-ref next 0 0)
                      (u 27 "]8;;http://example.com" 27 "\\link" 27 "]8;;" 27 "\\"))
     '(:forced-width 4))
    (buffer-merge prev next)
    (is (null (buffer-diff prev next)))))

(test buffer-merge-diff-split-link
  (let ((prev (buffer-from-lines (list (make-string 8 :initial-element #\_))))
        (next (buffer (rect 0 0 8 1))))
    ;; squeeze the starting sequence and the first character into the first cell
    (cell-set-diff-option
     (cell-set-symbol (buffer-ref next 0 0) (u 27 "]8;;http://example.com" 27 (u "\\" #x1F517)))
     '(:forced-width 2))
    ;; set the inner characters normally
    (cell-set-symbol (buffer-ref next 2 0) "l")
    (cell-set-symbol (buffer-ref next 3 0) "i")
    (cell-set-symbol (buffer-ref next 4 0) "n")
    (cell-set-symbol (buffer-ref next 5 0) "k")
    ;; squeeze the closing part into the last cell
    (cell-set-diff-option
     (cell-set-symbol (buffer-ref next 7 0) (u (u #x1F517) 27 "]8;;" 27 "\\"))
     '(:forced-width 2))
    (buffer-merge prev next)
    (is (null (buffer-diff prev next)))))

(test buffer-merge-diff-image-sequences
  (let ((prev (buffer (rect 0 0 20 1))))
    ;; The first control sequence stores the state of the cursor, including the foreground
    ;; color, which has to be restored later. The symbol is already wider than one column at
    ;; this point, so its width is forced to 1. The second sets the foreground color to an
    ;; imaginary kitty protocol image id. The rest are reserved placeholder characters: 10EEEE
    ;; is the placeholder, and the three characters after it hold the row, the column and extra
    ;; image id data.
    (cell-set-diff-option
     (cell-set-symbol (buffer-ref prev 0 0)
                      (u 27 "[s" 27 "[38;2;0;0;0m" #x10EEEE #x305 #x305 #x305))
     '(:forced-width 1))
    ;; two follow up placeholders with a natural width of 1
    (cell-set-char (buffer-ref prev 1 0) (code-char #x10EEEE))
    (cell-set-char (buffer-ref prev 2 0) (code-char #x10EEEE))
    ;; the last symbol has a control sequence that restores the style, so its width is forced to
    ;; 1 as well, to avoid skipping the next cell
    (cell-set-diff-option
     (cell-set-symbol (buffer-ref prev 3 0) (u #x10EEEE 27 "[u"))
     '(:forced-width 1))
    (let ((buffer (buffer-filled (rect 0 0 20 1) (cell "x"))))
      (buffer-merge buffer prev)
      (is (null (buffer-diff buffer prev))))))

;;; Diff

(test buffer-diff-empty-empty
  (let ((area (rect 0 0 40 40)))
    (is (null (buffer-diff (buffer area) (buffer area))))))

(test buffer-diff-empty-filled
  (let* ((area (rect 0 0 40 40))
         (diff (buffer-diff (buffer area) (buffer-filled area (cell "a")))))
    (is (= (* 40 40) (length diff)))))

(test buffer-diff-filled-filled
  (let ((area (rect 0 0 40 40)))
    (is (null (buffer-diff (buffer-filled area (cell "a")) (buffer-filled area (cell "a")))))))

(test buffer-diff-single-width
  (let ((prev (buffer-from-lines (list "          "
                                   (u #x250C "Title" #x2500 #x2510 "  ")
                                   (u #x2502 "      " #x2502 "  ")
                                   (u #x2502 "      " #x2502 "  ")
                                   (u #x2514 #x2500 #x2500 #x2500 #x2500 #x2500 #x2500 #x2518 "  "))))
        (next (buffer-from-lines (list "          "
                                   (u #x250C "TITLE" #x2500 #x2510 "  ")
                                   (u #x2502 "      " #x2502 "  ")
                                   (u #x2502 "      " #x2502 "  ")
                                   (u #x2514 #x2500 #x2500 #x2500 #x2500 #x2500 #x2500 #x2518 "  ")))))
    (is (diff= (list (list 2 1 (cell "I"))
                     (list 3 1 (cell "T"))
                     (list 4 1 (cell "L"))
                     (list 5 1 (cell "E")))
               (buffer-diff prev next)))))

(test buffer-diff-multi-width
  (let ((prev (buffer-from-lines (list (u #x250C "Title" #x2500 #x2510 "  ")
                                   (u #x2514 #x2500 #x2500 #x2500 #x2500 #x2500 #x2500 #x2518 "  "))))
        (next (buffer-from-lines (list (u #x250C #x79F0 #x53F7 #x2500 #x2500 #x2510 "  ")
                                   (u #x2514 #x2500 #x2500 #x2500 #x2500 #x2500 #x2500 #x2518 "  ")))))
    (is (diff= (list (list 1 0 (cell (u #x79F0)))
                     ;; skipped i
                     (list 3 0 (cell (u #x53F7)))
                     ;; skipped l
                     (list 5 0 (cell (u #x2500))))
               (buffer-diff prev next)))))

(test buffer-diff-multi-width-offset
  (let ((prev (buffer-from-lines (list (u #x250C #x79F0 #x53F7 #x2500 #x2500 #x2510))))
        (next (buffer-from-lines (list (u #x250C #x2500 #x79F0 #x53F7 #x2500 #x2510)))))
    (is (diff= (list (list 1 0 (cell (u #x2500)))
                     (list 2 0 (cell (u #x79F0)))
                     (list 4 0 (cell (u #x53F7))))
               (buffer-diff prev next)))))

(test buffer-diff-skip
  (let ((prev (buffer-from-lines (list "123")))
        (next (buffer-from-lines (list "456"))))
    (loop for i from 1 below 3
          do (cell-set-diff-option (svref (buffer-content next) i) :skip))
    (is (diff= (list (list 0 0 (cell "4"))) (buffer-diff prev next)))))

(test buffer-diff-clears-trailing-cell-for-wide-grapheme
  ;; write ab, then overwrite it with a wide emoji
  (let ((prev (buffer-from-lines (list "ab")))
        (next (buffer-from-lines (list "  "))))
    (is (= 2 (rect-width (buffer-area prev))))
    (buffer-set-string next 0 0 (u #x2328 #xFE0F) (style))
    ;; the wide grapheme occupies cell 0 and implicitly cell 1
    (assert-buffer= (buffer-from-lines (list (u #x2328 #xFE0F))) next)
    ;; the diff draws the emoji at (0, 0)
    (let ((diff (buffer-diff prev next)))
      (is (find-if (lambda (change)
                     (and (= 0 (first change)) (= 0 (second change))
                          (string= (u #x2328 #xFE0F) (cell-symbol (third change)))))
                   diff))
      ;; and clears the trailing cell (1, 0), since some terminals leave what was there
      (is (find-if (lambda (change)
                     (and (= 1 (first change)) (= 0 (second change))
                          (string= " " (cell-symbol (third change)))))
                   diff)))))

(test buffer-diff-ignores-style-only-changes-in-trailing-cells
  ;; Regression test: the trailing cell of a wide emoji with VS16 used to be drawn when only
  ;; its style changed. A widget had colored the whole area and then a border with emoji was
  ;; drawn on top; the style of a cell hidden by an emoji is not visible, so only changes of the
  ;; symbol must be drawn there.
  (let ((prev (buffer (rect 0 0 3 1)))
        (next (buffer (rect 0 0 3 1))))
    (cell-set-fg (cell-set-symbol (svref (buffer-content prev) 0) " ") :light-blue)
    (cell-set-fg (cell-set-symbol (svref (buffer-content prev) 1) " ") :light-blue)
    (cell-set-symbol (svref (buffer-content prev) 2) "x")
    (cell-set-fg (cell-set-symbol (svref (buffer-content next) 0) (u #x26A0 #xFE0F)) :reset)
    (cell-set-fg (cell-set-symbol (svref (buffer-content next) 1) " ") :reset)
    (cell-set-symbol (svref (buffer-content next) 2) "x")
    (let ((diff (buffer-diff prev next)))
      (is (diff-has-p diff 0 0))
      (is (not (diff-has-p diff 1 0))))))
