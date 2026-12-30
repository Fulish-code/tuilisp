;;;; src/fuzzy.lisp
;;;;
;;;; Matching what was typed against a name: the letters must appear in order, not necessarily
;;;; together. Case does not matter.

(in-package #:tuilisp)

(defun fuzzy-word-start-p (string index)
  "True if a word of STRING starts at INDEX."
  (or (zerop index)
      (and (member (char string (1- index)) '(#\Space #\- #\_ #\. #\/ #\:)) t)))

(defun fuzzy-subsequence-p (pattern string)
  "True if the characters of PATTERN appear in STRING in order."
  (let ((from 0))
    (loop for char across pattern
          always (let ((found (position char string :start from :test #'char-equal)))
                   (when found
                     (setf from (1+ found)))))))

(defun fuzzy-best-positions (pattern string)
  "The best score of PATTERN, a subsequence of STRING that is not empty, and where its characters
are for that score. The earliest places win a tie."
  (let* ((m (length pattern))
         (n (length string))
         ;; best score with character I of the pattern at J, and where character I-1 was then
         (best (make-array (list m n) :initial-element nil))
         (from (make-array (list m n) :initial-element nil)))
    (dotimes (i m)
      (let ((apart nil)                 ; the best of the row before, two or more to the left
            (apart-at nil))
        (dotimes (j n)
          (when (and (plusp i) (>= j 2))
            (let ((score (aref best (1- i) (- j 2))))
              (when (and score (or (null apart) (> score apart)))
                (setf apart score
                      apart-at (- j 2)))))
          (when (char-equal (char pattern i) (char string j))
            (let ((own (if (fuzzy-word-start-p string j) 3 1))
                  (next (and (plusp i) (plusp j) (aref best (1- i) (1- j)))))
              (cond ((zerop i) (setf (aref best i j) own))
                    ((and next (or (null apart) (>= (+ next 3) apart)))
                     (setf (aref best i j) (+ next 3 own)
                           (aref from i j) (1- j)))
                    (apart (setf (aref best i j) (+ apart own)
                                 (aref from i j) apart-at))))))))
    (let ((score nil)
          (end nil)
          (positions '()))
      (dotimes (j n)
        (let ((here (aref best (1- m) j)))
          (when (and here (or (null score) (> here score)))
            (setf score here
                  end j))))
      (loop for i from (1- m) downto 0
            for j = end then (aref from (1+ i) j)
            do (push j positions))
      (values score positions))))

(defun fuzzy-match (pattern string)
  "If the characters of PATTERN appear in STRING in order, a score, higher for a better match, and
as a second value the positions matched. Otherwise NIL. Letters that follow each other and letters
that start a word score more, and of all the places the letters may be taken from, the ones that
score the most are used."
  (cond ((zerop (length pattern)) (values 0 '()))
        ((fuzzy-subsequence-p pattern string) (fuzzy-best-positions pattern string))
        (t (values nil nil))))

(defun fuzzy-filter (pattern items &key (key #'identity))
  "The ITEMS whose name, (KEY item), matches PATTERN, best first. Items that match equally keep
their order, so an empty PATTERN returns them all as they were."
  (mapcar #'cdr
          (stable-sort (loop for item in items
                             for score = (fuzzy-match pattern (funcall key item))
                             when score
                               collect (cons score item))
                       #'> :key #'car)))
