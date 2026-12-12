;;;; src/reflow.lisp
;;;;
;;;; Line composers: they turn the lines of a text into the lines that are drawn, either by
;;;; wrapping the words (WORD-WRAPPER) or by cutting what does not fit (LINE-TRUNCATOR).
;;;; Port of ratatui-widgets/src/reflow.rs. This is internal to the paragraph widget, as it is in
;;;; Ratatui, so its names are not exported.
;;;;
;;;; A composer reads LINES, one at a time: a list of (GRAPHEMES . ALIGNMENT), or a function that
;;;; returns the next one, or NIL when there are no more, so that a long text is converted only as
;;;; far as it is drawn. GRAPHEMES is a list of styled graphemes and ALIGNMENT one of :LEFT,
;;;; :CENTER or :RIGHT. NEXT-LINE returns the next WRAPPED-LINE, or NIL at the end.

(in-package #:tuilisp)

(defstruct (wrapped-line (:constructor wrapped-line (graphemes width alignment))
                         (:copier nil))
  "A line to draw: its styled graphemes, their width in columns and its alignment."
  (graphemes '() :type list :read-only t)
  (width 0 :type integer :read-only t)
  (alignment :left :type horizontal-alignment :read-only t))

(defgeneric next-line (composer)
  (:documentation "The next WRAPPED-LINE of COMPOSER, or NIL when it has no more lines. A
composer with a maximum width of 0 has no lines."))

(defun input-lines-function (lines)
  "A function that returns the next input line of LINES, a list or a function, each time."
  (if (functionp lines)
      lines
      (lambda () (pop lines))))

(defun graphemes-width (graphemes)
  (loop for grapheme in graphemes
        sum (string-cell-width (styled-grapheme-symbol grapheme))))

;;; Word wrapper

(defstruct (word-wrapper (:constructor %make-word-wrapper (input max-line-width trim))
                         (:copier nil))
  "Breaks lines at the spaces between words, and in the middle of the words that are too long.
When TRIM is true, the spaces at the start of the lines are removed."
  (input nil :type function)
  (max-line-width 0 :type integer)
  (trim nil)
  ;; the lines that are ready, in order: a list and its last cons
  (wrapped '() :type list)
  (wrapped-tail nil)
  (current-alignment :left))

(defun make-word-wrapper (lines max-line-width trim)
  "A word wrapper for LINES (see the top of this file) that makes lines of at most
MAX-LINE-WIDTH columns, removing leading spaces if TRIM is true."
  (%make-word-wrapper (input-lines-function lines) max-line-width trim))

(defun word-wrapper-push-line (wrapper graphemes)
  (let ((cell (list graphemes)))
    (if (word-wrapper-wrapped wrapper)
        (setf (cdr (word-wrapper-wrapped-tail wrapper)) cell)
        (setf (word-wrapper-wrapped wrapper) cell))
    (setf (word-wrapper-wrapped-tail wrapper) cell)))

(defun word-wrapper-process-input (wrapper input)
  "Break the graphemes INPUT of one line into lines and queue them in WRAPPER."
  (let* ((max-width (word-wrapper-max-line-width wrapper))
         (trim (word-wrapper-trim wrapper))
         ;; the line being built and the word and spaces that wait to be added to it: the line
         ;; and the word are kept in reverse order, the spaces as a list in order
         (pending-line '())
         (pending-word '())
         (pending-whitespace '())
         (line-width 0)
         (word-width 0)
         (whitespace-width 0)
         (non-whitespace-previous nil))
    (flet ((flush-whitespace ()
             (setf pending-line (revappend pending-whitespace pending-line)
                   pending-whitespace '()))
           (flush-word ()
             (setf pending-line (append pending-word pending-line)
                   pending-word '())))
      (dolist (grapheme input)
        (let* ((is-whitespace (styled-grapheme-whitespace-p grapheme))
               (symbol-width (string-cell-width (styled-grapheme-symbol grapheme))))
          ;; ignore symbols wider than the line
          (unless (> symbol-width max-width)
            (block next-grapheme
              (let* ((word-found (and non-whitespace-previous is-whitespace))
                     (line-empty (null pending-line))
                     ;; the word would overflow after removing the spaces
                     (trimmed-overflow (and line-empty trim
                                            (> (+ word-width symbol-width) max-width)))
                     ;; the spaces would overflow on their own
                     (whitespace-overflow (and line-empty trim
                                               (> (+ whitespace-width symbol-width) max-width)))
                     ;; the whole word, with the spaces, would overflow
                     (untrimmed-overflow (and line-empty (not trim)
                                              (> (+ word-width whitespace-width symbol-width)
                                                 max-width))))
                ;; add the finished segment to the line
                (when (or word-found trimmed-overflow whitespace-overflow untrimmed-overflow)
                  (when (or pending-line (not trim))
                    (flush-whitespace)
                    (incf line-width whitespace-width))
                  (flush-word)
                  (incf line-width word-width)
                  (setf pending-whitespace '()
                        whitespace-width 0
                        word-width 0))
                (let ((line-full (>= line-width max-width))
                      (pending-word-overflow (and (plusp symbol-width)
                                                  (>= (+ line-width whitespace-width word-width)
                                                      max-width))))
                  ;; queue the finished line
                  (when (or line-full pending-word-overflow)
                    (let ((remaining-width (sat- max-width line-width)))
                      (word-wrapper-push-line wrapper (reverse pending-line))
                      (setf pending-line '()
                            line-width 0)
                      ;; remove the spaces up to the end of the line
                      (loop while pending-whitespace
                            do (let ((width (string-cell-width
                                             (styled-grapheme-symbol (first pending-whitespace)))))
                                 (when (> width remaining-width)
                                   (return))
                                 (decf whitespace-width width)
                                 (decf remaining-width width)
                                 (pop pending-whitespace)))
                      ;; the first space does not count towards the next word
                      (when (and is-whitespace (null pending-whitespace))
                        (return-from next-grapheme))))
                  (cond (is-whitespace
                         (incf whitespace-width symbol-width)
                         (setf pending-whitespace (append pending-whitespace (list grapheme))))
                        (t
                         (incf word-width symbol-width)
                         (push grapheme pending-word)))
                  (setf non-whitespace-previous (not is-whitespace))))))))
      ;; add what is left
      (when (and (null pending-line) (null pending-word) pending-whitespace trim)
        (word-wrapper-push-line wrapper '()))
      (when (or pending-line (not trim))
        (flush-whitespace))
      (flush-word)
      (when pending-line
        (word-wrapper-push-line wrapper (reverse pending-line)))
      (unless (word-wrapper-wrapped wrapper)
        (word-wrapper-push-line wrapper '())))))

(defmethod next-line ((wrapper word-wrapper))
  (unless (zerop (word-wrapper-max-line-width wrapper))
    (loop
      ;; the next line that is ready
      (when (word-wrapper-wrapped wrapper)
        (let ((graphemes (pop (word-wrapper-wrapped wrapper))))
          (return (wrapped-line graphemes (graphemes-width graphemes)
                                (word-wrapper-current-alignment wrapper)))))
      ;; otherwise convert more of the input
      (let ((input (funcall (word-wrapper-input wrapper))))
        (unless input
          (return nil))
        (setf (word-wrapper-current-alignment wrapper) (cdr input))
        (word-wrapper-process-input wrapper (car input))))))

;;; Line truncator

(defstruct (line-truncator (:constructor %make-line-truncator (input max-line-width))
                           (:copier nil))
  "Cuts the lines at the maximum width. With a left alignment, HORIZONTAL-OFFSET columns are
also removed from the start of the lines."
  (input nil :type function)
  (max-line-width 0 :type integer)
  (horizontal-offset 0 :type integer))

(defun make-line-truncator (lines max-line-width &optional (horizontal-offset 0))
  "A line truncator for LINES (see the top of this file) that cuts lines at MAX-LINE-WIDTH
columns, after removing HORIZONTAL-OFFSET columns from the start of the lines that are left
aligned."
  (let ((truncator (%make-line-truncator (input-lines-function lines) max-line-width)))
    (setf (line-truncator-horizontal-offset truncator) horizontal-offset)
    truncator))

(defun trim-offset (string offset)
  "STRING without the graphemes that fit in the first OFFSET columns."
  (let ((start 0))
    (dolist (grapheme (string-graphemes string))
      (let ((width (string-cell-width grapheme)))
        (if (<= width offset)
            (setf offset (- offset width)
                  start (+ start (length grapheme)))
            (return))))
    (subseq string start)))

(defmethod next-line ((truncator line-truncator))
  (let ((max-width (line-truncator-max-line-width truncator)))
    (unless (zerop max-width)
      (let ((input (funcall (line-truncator-input truncator))))
        (when input
          (destructuring-bind (graphemes . alignment) input
            (let ((kept '())
                  (width 0)
                  (offset (line-truncator-horizontal-offset truncator)))
              (dolist (grapheme graphemes)
                (let* ((symbol (styled-grapheme-symbol grapheme))
                       (symbol-width (string-cell-width symbol)))
                  ;; ignore the characters wider than the line
                  (unless (> symbol-width max-width)
                    (when (> (+ width symbol-width) max-width)
                      (return))
                    (let ((symbol (cond ((or (zerop offset) (not (eq alignment :left)))
                                         symbol)
                                        ((> symbol-width offset)
                                         (prog1 (trim-offset symbol offset)
                                           (setf offset 0)))
                                        (t (decf offset symbol-width)
                                           ""))))
                      (incf width (string-cell-width symbol))
                      (push (%styled-grapheme symbol (styled-grapheme-style grapheme)) kept)))))
              (wrapped-line (nreverse kept) width alignment))))))))
