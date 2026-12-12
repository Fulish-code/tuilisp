;;;; tests/reflow.lisp
;;;;
;;;; Ported from ratatui-widgets/src/reflow.rs.

(in-package #:tuilisp/tests)

(def-suite reflow :in tuilisp)
(in-suite reflow)

(defun styled-input-lines (text)
  "The input of a line composer for the text designator TEXT: for each of its lines, the
styled graphemes of its spans and its alignment (:LEFT if it has none)."
  (loop for line in (text-lines (ensure-text text))
        collect (cons (loop for span in (line-spans line)
                            append (span-styled-graphemes span (style)))
                      (or (line-alignment line) :left))))

(defun run-composer (which text width)
  "Compose TEXT, a text designator, in lines of at most WIDTH columns, with WHICH: :WRAP-TRIM
or :WRAP-KEEP for the word wrapper, :TRUNCATE for the line truncator. Returns the strings, the
widths and the alignments of the lines, as three lists."
  (let ((composer (ecase which
                    (:wrap-trim (tuilisp::make-word-wrapper (styled-input-lines text) width t))
                    (:wrap-keep (tuilisp::make-word-wrapper (styled-input-lines text) width nil))
                    (:truncate (tuilisp::make-line-truncator (styled-input-lines text) width))))
        (lines '())
        (widths '())
        (alignments '()))
    (loop for wrapped = (tuilisp::next-line composer)
          while wrapped
          do (is (<= (tuilisp::wrapped-line-width wrapped) width))
             (push (apply #'concatenate 'string
                          (mapcar #'styled-grapheme-symbol (tuilisp::wrapped-line-graphemes wrapped)))
                   lines)
             (push (tuilisp::wrapped-line-width wrapped) widths)
             (push (tuilisp::wrapped-line-alignment wrapped) alignments))
    (values (nreverse lines) (nreverse widths) (nreverse alignments))))

(defun repeat-string (string count)
  (apply #'concatenate 'string (loop repeat count collect string)))

(test line-composer-one-line
  (let ((width 40))
    (loop for i from 1 below width
          do (let ((text (make-string i :initial-element #\a)))
               (is (equal (list text) (run-composer :wrap-trim text width)))
               (is (equal (list text) (run-composer :truncate text width)))))))

(test line-composer-short-lines
  (let* ((width 20)
         (lines '("abcdefg" "hijklmno" "pabcdefg" "hijklmn" "opabcdefghijk" "lmnopabcd" "" ""
                  "efghijklmno"))
         (text (format nil "~{~A~^~%~}" lines)))
    (is (equal lines (run-composer :wrap-trim text width)))
    (is (equal lines (run-composer :truncate text width)))))

(test line-composer-long-word
  (let* ((width 20)
         (text "abcdefghijklmnopabcdefghijklmnopabcdefghijklmnopabcdefghijklmno")
         (wrapped (list (subseq text 0 width) (subseq text width (* width 2))
                        (subseq text (* width 2) (* width 3)) (subseq text (* width 3)))))
    (is (equal wrapped (run-composer :wrap-trim text width))
        "The word wrapper should detect the line cannot be broken on a word boundary and break it at the line width limit.")
    (is (equal (list (subseq text 0 width)) (run-composer :truncate text width)))))

(test line-composer-long-sentence
  (let* ((width 20)
         (text "abcd efghij klmnopabcd efgh ijklmnopabcdefg hijkl mnopab c d e f g h i j k l m n o")
         (text-multi-space "abcd efghij    klmnopabcd efgh     ijklmnopabcdefg hijkl mnopab c d e f g h i j k l m n o")
         (word-wrapped '("abcd efghij" "klmnopabcd efgh" "ijklmnopabcdefg" "hijkl mnopab c d e f"
                         "g h i j k l m n o")))
    (is (equal word-wrapped (run-composer :wrap-trim text width)))
    (is (equal word-wrapped (run-composer :wrap-trim text-multi-space width)))
    (is (equal (list (subseq text 0 width)) (run-composer :truncate text width)))))

(test line-composer-zero-width
  (let ((text "abcd efghij klmnopabcd efgh ijklmnopabcdefg hijkl mnopab "))
    (is (null (run-composer :wrap-trim text 0)))
    (is (null (run-composer :truncate text 0)))))

(test line-composer-max-line-width-of-1
  (let* ((text "abcd efghij klmnopabcd efgh ijklmnopabcdefg hijkl mnopab ")
         (expected (remove-if-not (lambda (grapheme)
                                    (some (lambda (char) (not (tuilisp::rust-whitespace-p char)))
                                          grapheme))
                                  (string-graphemes text))))
    (is (equal expected (run-composer :wrap-trim text 1)))
    (is (equal '("a") (run-composer :truncate text 1)))))

(test line-composer-max-line-width-of-1-double-width-characters
  (let ((text (format nil "~A~%aaa~%~A"
                      (u #x30B3 #x30F3 #x30D4 #x30E5 #x30FC #x30BF #x4E0A #x3067 #x6587 #x5B57 #x3092 #x6271 #x3046 #x5834 #x5408 #x3001 #x5178 #x578B #x7684 #x306B #x306F #x6587 #x5B57)
                      (u "a" #x306B #x3088 #x308B #x901A #x4FE1 #x3092 #x884C #x3046 #x5834 #x5408 #x306B #x305D #x306E #x4E21 #x7AEF #x70B9 #x3067 #x306F #x3001))))
    (is (equal '("" "a" "a" "a" "a") (run-composer :wrap-trim text 1)))
    (is (equal '("" "a" "a") (run-composer :truncate text 1)))))

(test line-composer-word-wrapper-mixed-length
  ;; some words are longer than the line, and some are not
  (is (equal '("abcd efghij" "klmnopabcdefghijklmn" "opabcdefghijkl" "mnopab cdefghi j" "klmno")
             (run-composer :wrap-trim
                           "abcd efghij klmnopabcdefghijklmnopabcdefghijkl mnopab cdefghi j klmno"
                           20))))

(test line-composer-double-width-chars
  (let ((text (u #x30B3 #x30F3 #x30D4 #x30E5 #x30FC #x30BF #x4E0A #x3067 #x6587 #x5B57 #x3092 #x6271 #x3046 #x5834 #x5408 #x3001 #x5178 #x578B #x7684 #x306B #x306F #x6587 #x5B57 #x306B #x3088 #x308B #x901A #x4FE1 #x3092 #x884C #x3046 #x5834 #x5408 #x306B #x305D #x306E #x4E21 #x7AEF #x70B9 #x3067 #x306F #x3001)))
    (is (equal (list (u #x30B3 #x30F3 #x30D4 #x30E5 #x30FC #x30BF #x4E0A #x3067 #x6587 #x5B57)) (run-composer :truncate text 20)))
    (multiple-value-bind (lines widths) (run-composer :wrap-trim text 20)
      (is (equal (list (u #x30B3 #x30F3 #x30D4 #x30E5 #x30FC #x30BF #x4E0A #x3067 #x6587 #x5B57) (u #x3092 #x6271 #x3046 #x5834 #x5408 #x3001 #x5178 #x578B #x7684 #x306B) (u #x306F #x6587 #x5B57 #x306B #x3088 #x308B #x901A #x4FE1 #x3092 #x884C)
                   (u #x3046 #x5834 #x5408 #x306B #x305D #x306E #x4E21 #x7AEF #x70B9 #x3067) (u #x306F #x3001))
                 lines))
      (is (equal '(20 20 20 20 4) widths)))))

(test line-composer-leading-whitespace-removal
  (let ((text "AAAAAAAAAAAAAAAAAAAA    AAA"))
    (is (equal '("AAAAAAAAAAAAAAAAAAAA" "AAA") (run-composer :wrap-trim text 20)))
    (is (equal '("AAAAAAAAAAAAAAAAAAAA") (run-composer :truncate text 20)))))

(test line-composer-lots-of-spaces
  ;; truncation of leading whitespace
  (let ((text (make-string 69 :initial-element #\Space)))
    (is (equal '("") (run-composer :wrap-trim text 20)))
    (is (equal (list (make-string 20 :initial-element #\Space)) (run-composer :truncate text 20)))))

(test line-composer-char-plus-lots-of-spaces
  ;; An input that starts with a letter and has many spaces after it: part of what happens is
  ;; incidental. The first line is consumed and its trailing spaces are dropped, then after 20
  ;; of them a word break happens (which maybe should not), and the second break drops all the
  ;; spaces. The result should probably be just "a", but it does not matter much.
  (let ((text (u "a" (make-string 69 :initial-element #\Space))))
    (is (equal '("a" "") (run-composer :wrap-trim text 20)))
    (is (equal (list (u "a" (make-string 19 :initial-element #\Space)))
               (run-composer :truncate text 20)))))

(test line-composer-word-wrapper-double-width-chars-mixed-with-spaces
  ;; Japanese does not use spaces, but we should break on them anyway. This is also a test of
  ;; mixed widths, as the spaces are one column wide.
  (let ((text (u #x30B3 #x30F3 #x30D4 #x30E5 " " #x30FC #x30BF #x4E0A #x3067 #x6587 #x5B57 #x3092 #x6271 #x3046 #x5834 #x5408 #x3001 " " #x5178 #x578B #x7684 #x306B #x306F #x6587 " " #x5B57 #x306B #x3088 #x308B " " #x901A #x4FE1 #x3092 #x884C " " #x3046 #x5834 #x5408 #x306B #x305D #x306E #x4E21 #x7AEF #x70B9 #x3067 #x306F #x3001)))
    (multiple-value-bind (lines widths) (run-composer :wrap-trim text 20)
      (is (equal (list (u #x30B3 #x30F3 #x30D4 #x30E5) (u #x30FC #x30BF #x4E0A #x3067 #x6587 #x5B57 #x3092 #x6271 #x3046 #x5834) (u #x5408 #x3001 " " #x5178 #x578B #x7684 #x306B #x306F #x6587)
                   (u #x5B57 #x306B #x3088 #x308B " " #x901A #x4FE1 #x3092 #x884C) (u #x3046 #x5834 #x5408 #x306B #x305D #x306E #x4E21 #x7AEF #x70B9 #x3067) (u #x306F #x3001))
                 lines))
      ;; the odd widths have a space in them
      (is (equal '(8 20 17 17 20 4) widths)))))

(test line-composer-word-wrapper-nbsp
  ;; words separated by a no-break space wrap as if they were one
  (let ((text (u "AAAAAAAAAAAAAAA AAAA" #xA0 "AAA")))
    (multiple-value-bind (lines widths) (run-composer :wrap-trim text 20)
      (is (equal (list "AAAAAAAAAAAAAAA" (u "AAAA" #xA0 "AAA")) lines))
      (is (equal '(15 8) widths))))
  ;; with an ordinary space the line breaks in another place
  (multiple-value-bind (lines widths)
      (run-composer :wrap-trim "AAAAAAAAAAAAAAA AAAA AAA" 20)
    (is (equal '("AAAAAAAAAAAAAAA AAAA" "AAA") lines))
    (is (equal '(20 3) widths))))

(test line-composer-word-wrapper-preserve-indentation
  (is (equal '("AAAAAAAAAAAAAAAAAAAA" "   AAA")
             (run-composer :wrap-keep "AAAAAAAAAAAAAAAAAAAA    AAA" 20))))

(test line-composer-word-wrapper-preserve-indentation-with-wrap
  (is (equal '("AAA AAA" "AAAAA AA" "AAAAAA" " B" "  C" "   D")
             (run-composer :wrap-keep (format nil "AAA AAA AAAAA AA AAAAAA~% B~%  C~%   D") 10))))

(test line-composer-word-wrapper-preserve-indentation-lots-of-whitespace
  (is (equal '("          " "    4" "Indent" "          " "      must" "wrap!")
             (run-composer :wrap-keep
                           (format nil "               4 Indent~%                 must wrap!")
                           10))))

(test line-composer-zero-width-at-end
  (let ((line (u "foo" #x200B)))
    (is (equal '("foo") (run-composer :wrap-trim line 3)))
    (is (equal (list (u "foo" #x200B)) (run-composer :truncate line 3)))))

(test line-composer-preserves-line-alignment
  (let ((lines (list (line "Something that is left aligned." :alignment :left)
                     (line "This is right aligned and half short." :alignment :right)
                     (line "This should sit in the center." :alignment :center))))
    (is (equal '(:left :left :right :right :right :center :center)
               (nth-value 2 (run-composer :wrap-trim lines 20))))
    (is (equal '(:left :right :center) (nth-value 2 (run-composer :truncate lines 20))))))

(test line-composer-zero-width-white-space
  (is (equal '("foo" "bar") (run-composer :wrap-trim (u "foo" #x200B "bar") 3))))

;;; Not in Ratatui

(test line-truncator-horizontal-offset
  (let ((truncator (tuilisp::make-line-truncator (styled-input-lines "abcdef") 4 2)))
    (is (string= "cdef" (apply #'concatenate 'string
                                (mapcar #'styled-grapheme-symbol
                                        (tuilisp::wrapped-line-graphemes
                                         (tuilisp::next-line truncator)))))))
  ;; the offset only applies to lines aligned to the left
  (let ((truncator (tuilisp::make-line-truncator
                    (styled-input-lines (line "abcdef" :alignment :right)) 4 2)))
    (is (string= "abcd" (apply #'concatenate 'string
                               (mapcar #'styled-grapheme-symbol
                                       (tuilisp::wrapped-line-graphemes
                                        (tuilisp::next-line truncator)))))))
  ;; the offset can fall in the middle of a wide character, which is then removed whole
  (let ((truncator (tuilisp::make-line-truncator (styled-input-lines (u "a" #x3042 "bc")) 5 2)))
    (is (string= (u #x3042 "bc")
                 (apply #'concatenate 'string
                        (mapcar #'styled-grapheme-symbol
                                (tuilisp::wrapped-line-graphemes (tuilisp::next-line truncator))))))))

(test line-composers-read-lazily-from-a-function
  (let* ((calls 0)
         (lines (list (cons (list (styled-grapheme "a")) :left)
                      (cons (list (styled-grapheme "b")) :left)))
         (wrapper (tuilisp::make-word-wrapper (lambda () (incf calls) (pop lines)) 5 t)))
    (is (zerop calls))
    (is (string= "a" (tuilisp::styled-grapheme-symbol
                      (first (tuilisp::wrapped-line-graphemes (tuilisp::next-line wrapper))))))
    (is (= 1 calls))
    (tuilisp::next-line wrapper)
    (is (null (tuilisp::next-line wrapper)))))
