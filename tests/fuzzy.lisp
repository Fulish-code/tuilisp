;;;; tests/fuzzy.lisp

(in-package #:tuilisp/tests)

(def-suite fuzzy :in tuilisp)
(in-suite fuzzy)

(test the-letters-must-come-in-order
  (is (null (fuzzy-match "ba" "abc")))
  (is (equal '(0 2) (nth-value 1 (fuzzy-match "AC" "abc"))))
  (is (eql 0 (fuzzy-match "" "abc"))))

(test together-and-at-the-start-of-a-word-score-more
  (is (> (fuzzy-match "op" "open") (fuzzy-match "op" "stop it")))
  (is (> (fuzzy-match "sf" "save-file") (fuzzy-match "sf" "transfer"))))

(test filtering-ranks-the-matches-and-keeps-ties-in-order
  (is (equal '("open" "stop it") (fuzzy-filter "op" '("stop it" "close" "open"))))
  (is (equal '("b" "a") (fuzzy-filter "" '("b" "a"))))
  (is (equal '((2 "quit")) (fuzzy-filter "q" '((1 "open") (2 "quit")) :key #'second))))

(test the-best-places-are-used-not-the-first-ones
  ;; the F that starts a word, not the one inside "profile"
  (is (equal '(9) (nth-value 1 (fuzzy-match "f" "profile: file"))))
  (is (equal '(3 4 5) (nth-value 1 (fuzzy-match "cat" "ca cat"))))
  (is (equal '("new file" "profile") (fuzzy-filter "fi" '("profile" "new file")))))
