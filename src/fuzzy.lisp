;;;; src/fuzzy.lisp
;;;;
;;;; Matching what was typed against a name: the letters must appear in order, not necessarily
;;;; together. Case does not matter.

(in-package #:tuilisp)

(defun fuzzy-match (pattern string)
  "If the characters of PATTERN appear in STRING in order, a score, higher for a better match, and
as a second value the positions matched. Otherwise NIL. Letters that follow each other and letters
that start a word score more."
  (let ((score 0)
        (positions '())
        (from 0)
        (previous -2))
    (loop for char across pattern
          do (let ((found (position char string :start from :test #'char-equal)))
               (unless found
                 (return-from fuzzy-match (values nil nil)))
               (incf score)
               (when (= found (1+ previous))
                 (incf score 3))
               (when (or (zerop found) (member (char string (1- found)) '(#\Space #\- #\_ #\. #\/ #\:)))
                 (incf score 2))
               (push found positions)
               (setf previous found
                     from (1+ found))))
    (values score (nreverse positions))))
(defun fuzzy-filter (pattern items &key (key #'identity))
  "The ITEMS whose name, (KEY item), matches PATTERN, best first. Items that match equally keep
their order, so an empty PATTERN returns them all as they were."
  (mapcar #'cdr
          (stable-sort (loop for item in items
                             for score = (fuzzy-match pattern (funcall key item))
                             when score
                               collect (cons score item))
                       #'> :key #'car)))
