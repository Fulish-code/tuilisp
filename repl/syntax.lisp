;;;; repl/syntax.lisp
;;;;
;;;; A reader of the shape of Lisp text, for the editor: whether a form is complete, how far to
;;;; indent the next line and what can complete a symbol. It never calls READ, which would intern
;;;; symbols and could evaluate with #. while the user is still typing.

(in-package #:tuilisp-repl)

(defun whitespace-char-p (char)
  (member char '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed)))

(defun scan-text (text)
  "Look at TEXT and return two values: the positions of the parentheses still open, innermost
first, and what else is unfinished: :STRING, :COMMENT (a block comment), :SYMBOL (|...|),
:ESCAPE, :PREFIX (a quote with nothing after it) or NIL."
  (let ((open '())
        (state nil)
        (comment-depth 0)
        (prefix nil)
        (length (length text))
        (i 0))
    (flet ((next () (if (< (1+ i) length) (char text (1+ i)) nil)))
      (loop while (< i length)
            do (let ((char (char text i)))
                 (case state
                   (:string (cond ((char= char #\\) (incf i))
                                  ((char= char #\") (setf state nil))))
                   (:symbol (cond ((char= char #\\) (incf i))
                                  ((char= char #\|) (setf state nil))))
                   (:line-comment (when (char= char #\Newline) (setf state nil)))
                   (:comment (cond ((and (char= char #\|) (eql (next) #\#))
                                    (incf i)
                                    (when (zerop (decf comment-depth)) (setf state nil)))
                                   ((and (char= char #\#) (eql (next) #\|))
                                    (incf i)
                                    (incf comment-depth))))
                   (t (cond ((whitespace-char-p char))
                            ((char= char #\;) (setf state :line-comment))
                            ((and (char= char #\#) (eql (next) #\|))
                             (incf i)
                             (setf state :comment comment-depth 1))
                            ((member char '(#\' #\` #\,)) (setf prefix t))
                            ((and (char= char #\@) prefix))
                            ((and (char= char #\#) (eql (next) #\')) (incf i) (setf prefix t))
                            (t (setf prefix nil)
                               (case char
                                 (#\( (push i open))
                                 (#\) (pop open))
                                 (#\" (setf state :string))
                                 (#\| (setf state :symbol))
                                 (#\\ (if (next) (incf i) (setf state :escape)))
                                 (#\# (when (eql (next) #\\)
                                        ;; a character: #\( does not open a list
                                        (if (< (+ i 2) length)
                                            (incf i 2)
                                            (setf state :escape i length)))))))))
                 (incf i))))
    (values open
            (cond ((member state '(:string :comment :symbol :escape)) state)
                  (prefix :prefix)))))

(defun complete-input-p (text)
  "True if TEXT can be given to the reader: nothing in it is left open. Too many closing
parentheses count as complete, so that the reader reports them."
  (multiple-value-bind (open unfinished) (scan-text text)
    (and (null unfinished)
         (or (null open)
             (> (count #\) text) (count #\( text))))))

(defun matching-paren (text cursor)
  "The positions of the pair of parentheses at CURSOR (the one just closed before it, or the one
that opens at it), as two values, or NIL."
  (flet ((opener (close)
           ;; the parenthesis that the ")" at CLOSE closes, unless it is inside something else
           (multiple-value-bind (open unfinished) (scan-text (subseq text 0 close))
             (and (null unfinished) (first open)))))
    (when (<= (length text) 4000)       ; looked at on every frame
      (cond ((and (plusp cursor) (char= (char text (1- cursor)) #\)))
             (let ((open (opener (1- cursor))))
               (when open (values open (1- cursor)))))
            ((and (< cursor (length text)) (char= (char text cursor) #\())
             (loop for close = (position #\) text :start (1+ cursor))
                     then (position #\) text :start (1+ close))
                   while close
                   do (when (eql (opener close) cursor)
                        (return (values cursor close)))))))))

;;; Coloring

(defun text-regions (text)
  "The strings and comments of TEXT, as a list of (KIND START END) in order, KIND being :STRING
or :COMMENT. One that is not closed yet reaches the end of the text."
  (let ((regions '())
        (length (length text))
        (i 0))
    (labels ((at (j char) (and (< j length) (char= (char text j) char)))
             (note (kind start end)
               (push (list kind start (min end length)) regions)
               (setf i end))
             (string-end (from)
               (loop for j from from below length
                     do (cond ((at j #\\) (incf j))
                              ((at j #\") (return (1+ j))))
                     finally (return length)))
             (comment-end (from)
               (let ((depth 1))
                 (loop for j from from below length
                       do (cond ((and (at j #\|) (at (1+ j) #\#))
                                 (incf j)
                                 (when (zerop (decf depth)) (return (1+ j))))
                                ((and (at j #\#) (at (1+ j) #\|))
                                 (incf j)
                                 (incf depth)))
                       finally (return length)))))
      (loop while (< i length)
            do (cond ((at i #\\) (incf i 2))
                     ((at i #\") (note :string i (string-end (1+ i))))
                     ((at i #\;) (note :comment i (or (position #\Newline text :start i) length)))
                     ((and (at i #\#) (at (1+ i) #\|)) (note :comment i (comment-end (+ i 2))))
                     (t (incf i)))))
    (nreverse regions)))

;;; Indentation

(defparameter *body-operators*
  '("let" "let*" "lambda" "when" "unless" "dolist" "dotimes" "flet" "labels" "macrolet"
    "handler-case" "handler-bind" "restart-case" "progn" "progv" "prog1" "block" "catch" "case"
    "ecase" "ccase" "typecase" "etypecase" "ctypecase" "multiple-value-bind"
    "destructuring-bind" "eval-when" "unwind-protect" "do" "do*" "ignore-errors" "loop"
    "defun" "defmacro" "defmethod" "defgeneric" "defclass" "defstruct" "defpackage"
    "defparameter" "defvar" "defconstant" "define-condition" "symbol-macrolet"))

(defun body-operator-p (name)
  (or (member name *body-operators* :test #'string-equal)
      (flet ((starts (prefix)
               (and (> (length name) (length prefix))
                    (string-equal prefix name :end2 (length prefix)))))
        (or (starts "def") (starts "with-") (starts "do-")))))

(defun indentation (text)
  "How many columns to indent a new line added at the end of TEXT."
  (multiple-value-bind (open unfinished) (scan-text text)
    (if (or (null open) (member unfinished '(:string :comment :symbol)))
        0
        (let* ((paren (first open))
               (start (let ((newline (position #\Newline text :end paren :from-end t)))
                        (if newline (1+ newline) 0)))
               (column (string-width (subseq text start paren)))
               (head (1+ paren))
               (head-end (or (position-if (lambda (c) (or (whitespace-char-p c) (find c "()\"'")))
                                          text :start head)
                             (length text)))
               (name (subseq text head head-end)))
          (cond ((zerop (length name)) (+ column 1))
                ((find (char name 0) ":&") (+ column 1))
                ((body-operator-p name) (+ column 2))
                (t (let ((argument (position-if-not #'whitespace-char-p text :start head-end)))
                     (if (and argument
                              (not (find #\Newline text :start head-end :end argument)))
                         (+ column 1 (string-width (subseq text head argument)))
                         (+ column 1)))))))))

;;; Completion

(defun symbol-constituent-p (char)
  (not (or (whitespace-char-p char) (find char "()'`,\";"))))

(defun token-start (text end)
  "Where the symbol that ends at END of TEXT starts."
  (let ((i end))
    (loop while (and (plusp i) (symbol-constituent-p (char text (1- i))))
          do (decf i))
    (when (and (< i end) (char= (char text i) #\#))
      (incf i))
    i))

(defun meaningful-symbol-p (symbol)
  (or (fboundp symbol) (boundp symbol) (find-class symbol nil) (special-operator-p symbol)))

(defun symbol-completions (token package)
  "The ways to complete TOKEN, a symbol prefix as typed with PACKAGE current, sorted."
  (let* ((colon (position #\: token))
         (qualifier (and colon (subseq token 0 colon)))
         (colons (and colon (if (and (< (1+ colon) (length token))
                                     (char= (char token (1+ colon)) #\:))
                                2 1)))
         (prefix (if colon (subseq token (+ colon colons)) token))
         (wanted (string-upcase prefix))
         (lower (notany #'upper-case-p token))
         (found '()))
    (labels ((matches-p (name)
               (and (<= (length wanted) (length name))
                    (string= wanted name :end2 (length wanted))))
             (spell (name) (if lower (string-downcase name) name))
             (collect (symbol head)
               (let ((name (symbol-name symbol)))
                 (when (and (matches-p name) (notany #'lower-case-p name))
                   (push (concatenate 'string head (spell name)) found)))))
      (cond ((equal qualifier "")
             (do-symbols (symbol (find-package "KEYWORD"))
               (collect symbol ":")))
            (qualifier
             (let ((other (find-package (string-upcase qualifier)))
                   (head (subseq token 0 (+ colon colons))))
               (when other
                 (if (= colons 1)
                     (do-external-symbols (symbol other) (collect symbol head))
                     (do-symbols (symbol other) (collect symbol head))))))
            (t
             (do-symbols (symbol package)
               (when (meaningful-symbol-p symbol)
                 (collect symbol "")))
             (dolist (other (list-all-packages))
               (dolist (name (cons (package-name other) (package-nicknames other)))
                 (when (matches-p name)
                   (push (concatenate 'string (spell name) ":") found)))))))
    (sort (remove-duplicates found :test #'string=) #'string<)))

(defun common-prefix (strings)
  "The longest string that every one of STRINGS starts with."
  (if (null strings)
      ""
      (let ((end (length (first strings))))
        (dolist (string (rest strings))
          (setf end (min end (or (mismatch (first strings) string) end))))
        (subseq (first strings) 0 end))))
