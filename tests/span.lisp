;;;; tests/span.lisp
;;;;
;;;; Ported from ratatui-core/src/text/{grapheme,masked,span}.rs. The tests that render into a
;;;; Buffer (the `widget` module and issue_1160 in span.rs) wait for phase 7, and so does
;;;; ToSpan's Display of arbitrary types, which is covered by DISPLAY-STRING instead. Rust's
;;;; width/precision formatting ({span:.4}) has no Lisp equivalent and is not ported.

(in-package #:tuilisp/tests)

(def-suite span :in tuilisp)
(in-suite span)

;;; StyledGrapheme

(test styled-grapheme-new
  (let* ((style (yellow (style)))
         (grapheme (styled-grapheme "a" style)))
    (is (string= "a" (styled-grapheme-symbol grapheme)))
    (is (equalp style (styled-grapheme-style grapheme)))))

(test styled-grapheme-style
  (let ((style (yellow (style))))
    (is (equalp style (style-of (styled-grapheme "a" style))))))

(test styled-grapheme-set-style
  (let* ((style (on-red (yellow (style))))
         (style2 (green (style)))
         (grapheme (restyle (styled-grapheme "a" style) style2)))
    (is (equalp style2 (styled-grapheme-style grapheme)))))

(test styled-grapheme-stylize
  (let* ((style (on-red (yellow (style))))
         (grapheme (green (styled-grapheme "a" style))))
    (is (equalp (on-red (green (style))) (styled-grapheme-style grapheme)))))

(test styled-grapheme-whitespace
  (do-cases ((symbol expected)
             (" " t) ("" t) ((u 9) t) ((u #x200B) t) ((u #x3000) t) ((u #xA0) nil)
             ("a" nil) ("a " nil) ((u #x1F980) nil))
    (is (eq expected (styled-grapheme-whitespace-p (styled-grapheme symbol))))))

;;; Masked

(test masked-new
  (let ((masked (masked "12345" #\x)))
    (is (string= "12345" (tuilisp::masked-inner masked)))
    (is (char= #\x (masked-mask-char masked)))))

(test masked-value
  (is (string= "xxxxx" (masked-value (masked "12345" #\x))))
  (is (string= "" (masked-value (masked "" #\x)))))

(test masked-mask-char
  (is (char= #\x (masked-mask-char (masked "12345" #\x)))))

(test masked-debug
  ;; Rust's Debug shows the underlying string
  (is (string= "#<MASKED \"12345\">" (prin1-to-string (masked "12345" #\x)))))

(test masked-display
  (is (string= "xxxxx" (princ-to-string (masked "12345" #\x)))))

(test masked-into-text
  (let ((masked (masked "12345" #\x)))
    (is (text= (text "xxxxx") (ensure-text masked)))
    (is (equal '("xxxxx") (mapcar #'line-string (text-lines (ensure-text masked)))))))

(test masked-into-span-content
  (is (span= (span "xxxxx") (ensure-span (masked "12345" #\x)))))

;;; Span

(test span-default
  (let ((span (span "")))
    (is (string= "" (span-content span)))
    (is (equalp (style) (span-style span)))))

(test span-raw
  (let ((span (span "test content")))
    (is (string= "test content" (span-content span)))
    (is (equalp (style) (span-style span)))))

(test span-styled
  (let ((span (span "test content" (red (style)))))
    (is (string= "test content" (span-content span)))
    (is (equalp (red (style)) (span-style span))))
  ;; any style designator works
  (is (span= (span "x" (red (style))) (span "x" :red))))

(test span-set-content
  (is (string= "test content" (span-content (span-with-content (span "") "test content")))))

(test span-set-style
  (is (equalp (green (style)) (span-style (restyle (span "") (green (style)))))))

(test span-from-strings
  ;; Ratatui has one test per string type; Lisp only has strings
  (let ((content "test content"))
    (is (span= (span content) (ensure-span content)))
    (is (string= content (span-content (ensure-span content))))
    (is (equalp (style) (span-style (ensure-span content))))))

(test span-to-span
  (is (span= (span "42") (to-span 42)))
  (is (span= (span "test") (to-span "test"))))

(test span-reset-style
  (is (equalp (style-reset) (span-style (reset-style (span "test content" (green (style))))))))

(test span-patch-style
  (let ((span (patch-style (span "test content" (on-yellow (green (style))))
                           (bold (red (style))))))
    (is (equalp (bold (on-yellow (red (style)))) (span-style span)))))

(test span-width
  (is (= 0 (span-width (span ""))))
  (is (= 4 (span-width (span "test"))))
  (is (= 12 (span-width (span "test content"))))
  ;; needs reconsideration: https://github.com/ratatui/ratatui/issues/1271
  (is (= 12 (span-width (span (u "test" 10 "content"))))))

(test span-stylize
  (let ((span (green (span "test content"))))
    (is (string= "test content" (span-content span)))
    (is (equalp (green (style)) (span-style span))))
  (let ((stylized (bold (on-yellow (span "test content" (green (style)))))))
    (is (string= "test content" (span-content stylized)))
    (is (equalp (bold (on-yellow (green (style)))) (span-style stylized)))))

(test span-display
  (is (string= "test content" (princ-to-string (span "test content")))))

(test span-display-newline
  (is (string= "testcontent" (princ-to-string (span (u "test" 10 "content"))))))

(test span-display-styled
  (is (string= "stylized test content"
               (princ-to-string (span "stylized test content" (green (style)))))))

(test span-left-aligned
  (let ((line (left-aligned (span "Test Content" (italic (green (style)))))))
    (is (eq :left (line-alignment line)))))

(test span-centered
  (is (eq :center (line-alignment (centered (span "Test Content" (italic (green (style)))))))))

(test span-right-aligned
  (is (eq :right (line-alignment (right-aligned (span "Test Content" (italic (green (style)))))))))

(test span-add
  (do-cases ((a b)
             ((span "") (span ""))
             ((span "") (span "test"))
             ((span "test") (span ""))
             ((span "test") (span "content")))
    (is (line= (line (list a b)) (span-add a b)))
    (is (= 2 (length (line-spans (span-add a b)))))))

(test span-debug
  ;; Ratatui's Debug text is replaced by the form that rebuilds the value
  (do-cases ((span expected)
             ((span "") '(span ""))
             ((span "test") '(span "test"))
             ((span "test" (green (style))) '(span "test" (style :fg :green)))
             ((span "test" (italic (green (style))))
              '(span "test" (style :fg :green :add-modifier :italic))))
    (is (equal expected (span-form span)))
    (is (span= span (eval (span-form span))))
    ;; the printed form is written in the TUILISP package, whatever *package* is
    (let ((*package* (find-package '#:tuilisp)))
      (is (string= (format nil "#<SPAN ~{~S~^ ~}>" (rest expected)) (prin1-to-string span))))))

(test span-styled-graphemes
  (let* ((red (red (style)))
         (span (span (u "He" 9 "l") red))
         (graphemes (span-styled-graphemes span (on-white (style)))))
    ;; the tab is a control character and is left out
    (is (equal '("H" "e" "l") (mapcar #'styled-grapheme-symbol graphemes)))
    (is (every (lambda (g) (equalp (on-white (red (style))) (styled-grapheme-style g)))
               graphemes)))
  ;; a grapheme is never split
  (is (equal (list "a" (u #x1F1FA #x1F1F8) (u "e" #x301))
             (mapcar #'styled-grapheme-symbol
                     (span-styled-graphemes (span (u "a" #x1F1FA #x1F1F8 "e" #x301)))))))

(test span-equality-is-case-sensitive
  ;; EQUALP would say these are equal
  (is (not (span= (span "A") (span "a"))))
  (is (not (span= (span "a") (span "a" :red)))))
