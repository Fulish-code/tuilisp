;;;; repl/editor.lisp
;;;;
;;;; The text being typed: several lines and a cursor, which moves by grapheme clusters, and the
;;;; history of what was submitted.

(in-package #:tuilisp-repl)

(defstruct (editor (:constructor make-editor ())
                   (:copier nil))
  (text "" :type string)
  (cursor 0 :type (integer 0))          ; characters before the cursor
  (goal nil)                            ; the column that Up and Down try to keep
  (history '())                         ; submitted texts, newest first
  (history-index nil)                   ; which entry is shown, or NIL for the draft
  (draft ""))

(defun clean-input (string)
  "STRING with its line breaks made into newlines, its tabs into two spaces and the other control
characters removed."
  (with-output-to-string (out)
    (loop with length = (length string)
          for i from 0 below length
          for char = (char string i)
          for code = (char-code char)
          do (cond ((= code 13)
                    (unless (and (< (1+ i) length) (= (char-code (char string (1+ i))) 10))
                      (write-char #\Newline out)))
                   ((= code 10) (write-char #\Newline out))
                   ((= code 9) (write-string "  " out))
                   ((or (< code 32) (<= 127 code 159)))
                   (t (write-char char out))))))

(defun editor-set-text (editor text)
  "Replace the text, leaving the cursor at its end."
  (setf (editor-text editor) text
        (editor-cursor editor) (length text)
        (editor-goal editor) nil)
  editor)

(defun editor-replace (editor start end new)
  "Put NEW in place of the characters from START to END and leave the cursor after it."
  (let ((text (editor-text editor)))
    (setf (editor-text editor) (concatenate 'string (subseq text 0 start) new (subseq text end))
          (editor-cursor editor) (+ start (length new))
          (editor-goal editor) nil
          (editor-history-index editor) nil)
    editor))

(defun editor-insert (editor string)
  (editor-replace editor (editor-cursor editor) (editor-cursor editor) string))

(defun line-start (text position)
  (let ((newline (position #\Newline text :end position :from-end t)))
    (if newline (1+ newline) 0)))

(defun line-end (text position)
  (or (position #\Newline text :start position) (length text)))

(defun boundaries (text start end)
  "The positions between the grapheme clusters of TEXT from START to END, both included."
  (let ((position start))
    (cons start (loop for grapheme in (string-graphemes (subseq text start end))
                      collect (incf position (length grapheme))))))

(defun previous-position (text position)
  (cond ((zerop position) 0)
        ((char= (char text (1- position)) #\Newline) (1- position))
        (t (loop with previous = (line-start text position)
                 for boundary in (boundaries text previous (line-end text position))
                 while (< boundary position)
                 do (setf previous boundary)
                 finally (return previous)))))

(defun next-position (text position)
  (cond ((>= position (length text)) (length text))
        ((char= (char text position) #\Newline) (1+ position))
        (t (or (find-if (lambda (boundary) (> boundary position))
                        (boundaries text (line-start text position) (line-end text position)))
               (length text)))))

(defun word-position (text position step)
  "Where the cursor goes when it moves a word back (STEP -1) or forward (1) from POSITION."
  (flet ((word-p (index) (let ((char (char text index)))
                           (and (symbol-constituent-p char) (not (find char "-:."))))))
    (if (minusp step)
        (progn (loop while (and (plusp position) (not (word-p (1- position)))) do (decf position))
               (loop while (and (plusp position) (word-p (1- position))) do (decf position)))
        (let ((end (length text)))
          (loop while (and (< position end) (not (word-p position))) do (incf position))
          (loop while (and (< position end) (word-p position)) do (incf position))))
    position))

(defun editor-move-to (editor position)
  (setf (editor-cursor editor) position
        (editor-goal editor) nil)
  editor)

(defun editor-move-line (editor step)
  "Move the cursor a line up (-1) or down (1). False if there is no such line."
  (let* ((text (editor-text editor))
         (cursor (editor-cursor editor))
         (start (line-start text cursor))
         (end (line-end text cursor)))
    (unless (if (minusp step) (zerop start) (= end (length text)))
      (let* ((goal (or (editor-goal editor) (string-width (subseq text start cursor))))
             (other (if (minusp step) (line-start text (1- start)) (1+ end)))
             (other-end (line-end text other))
             (position other))
        (dolist (boundary (boundaries text other other-end))
          (when (<= (string-width (subseq text other boundary)) goal)
            (setf position boundary)))
        (setf (editor-cursor editor) position
              (editor-goal editor) goal)
        t))))

(defun editor-history-move (editor step)
  "Show the entry STEP older (or newer, if negative) than the one shown."
  (let* ((history (editor-history editor))
         (index (+ (or (editor-history-index editor) -1) step)))
    (when (< -2 index (length history))
      (unless (editor-history-index editor)
        (setf (editor-draft editor) (editor-text editor)))
      (editor-set-text editor (if (= index -1) (editor-draft editor) (nth index history)))
      (setf (editor-history-index editor) (if (= index -1) nil index)))
    editor))

(defun editor-history-search (editor pattern)
  "Show the next entry older than the one shown that contains PATTERN, ignoring case. False if
there is none."
  (let* ((history (editor-history editor))
         (index (position-if (lambda (entry) (search pattern entry :test #'char-equal))
                             history
                             :start (min (length history)
                                         (1+ (or (editor-history-index editor) -1))))))
    (when index
      (unless (editor-history-index editor)
        (setf (editor-draft editor) (editor-text editor)))
      (editor-set-text editor (nth index history))
      (setf (editor-history-index editor) index)
      t)))

(defun editor-remember (editor text)
  "Add TEXT to the history."
  (unless (equal text (first (editor-history editor)))
    (push text (editor-history editor)))
  (setf (editor-history-index editor) nil
        (editor-draft editor) ""))
