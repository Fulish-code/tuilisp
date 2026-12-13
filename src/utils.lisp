;;;; src/utils.lisp -- small internal helpers shared by the other files

(in-package #:tuilisp)

(defmacro with-debug-output ((object stream) &body body)
  "Like PRINT-UNREADABLE-OBJECT with :TYPE T, but identical on every implementation: it
writes #<TYPE-NAME followed by a space, then what BODY writes to STREAM, then >. The type name
is always uppercase (some implementations print it using *PRINT-CASE* or in lowercase), and BODY
runs with the printer variables that affect ~S output bound to their standard values, so the
result does not depend on what the user has set. *PRINT-PRETTY* is true so that
(QUOTE X) is always written as 'X."
  (let ((out (gensym "STREAM")))
    `(let ((,out ,stream))
       (write-string "#<" ,out)
       (write-string (symbol-name (class-name (class-of ,object))) ,out)
       (write-char #\Space ,out)
       (let ((,stream ,out)
             (*print-case* :upcase)
             (*print-escape* t)
             (*print-pretty* t)
             (*print-right-margin* most-positive-fixnum) ; never break long output into lines
             (*print-readably* nil)
             (*print-base* 10)
             (*print-radix* nil)
             (*print-circle* nil)
             (*print-length* nil)
             (*print-level* nil)
             (*print-lines* nil)
             (*print-gensym* t)
             (*print-array* t)
             (*package* (find-package '#:tuilisp)))
         ,@body)
       (write-char #\> ,out))))

(defun ustring (&rest parts)
  "A string made of PARTS: strings are copied, integers are character codes and characters
are themselves. It lets the source files stay ASCII while holding Unicode symbols."
  (apply #'concatenate 'string
         (mapcar (lambda (part)
                   (typecase part
                     (integer (string (code-char part)))
                     (character (string part))
                     (t part)))
                 parts)))

(deftype usize ()
  "An index or a count: a non-negative integer of at most 64 bits, as Rust's usize."
  '(integer 0 #.(1- (expt 2 64))))

(defconstant +usize-max+ (1- (expt 2 64))
  "The largest USIZE. The selection of a list or table is set to it to mean 'the last row'
before the number of rows is known; the widget brings it back inside when it renders.")
