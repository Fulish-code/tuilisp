;;;; apps/sqlite-explorer/src/json.lisp
;;;;
;;;; A reader for what `sqlite3 -json` writes: arrays of flat objects. It reads from a stream, so
;;;; that a long result can be abandoned after the rows that are wanted, keeps the order of the
;;;; keys (two columns may have the same name) and keeps numbers as they were written.
;;;;
;;;; A value is a string, :NULL or (:NUMBER "text").

(in-package #:tuilisp-sqlite)

(defun json-next-char (stream)
  "The next character of STREAM that is not white space, or NIL at its end."
  (loop for char = (read-char stream nil)
        while char
        unless (member (char-code char) '(32 9 10 13)) return char))

(defun json-expect (stream expected)
  (let ((char (json-next-char stream)))
    (unless (eql char expected)
      (error 'database-error :message (format nil "Unexpected output from sqlite3 (wanted ~C)."
                                              expected)))))

(defun json-hex4 (stream)
  (let ((code 0))
    (dotimes (i 4 code)
      (setf code (+ (* code 16) (or (digit-char-p (read-char stream) 16)
                                    (error 'database-error :message "Bad escape from sqlite3.")))))))

(defun json-unicode-escape (stream)
  (let ((code (json-hex4 stream)))
    (when (and (<= #xD800 code #xDBFF) (eql (peek-char nil stream nil) #\\))
      (read-char stream)
      (read-char stream)                ; the u
      (let ((low (json-hex4 stream)))
        (setf code (+ #x10000 (ash (- code #xD800) 10) (- low #xDC00)))))
    (if (< code char-code-limit) (code-char code) (code-char #xFFFD))))

(defun json-string-body (stream)
  "The string whose opening quote has been read."
  (with-output-to-string (out)
    (loop for char = (read-char stream)
          until (char= char #\")
          do (if (char= char #\\)
                 (let ((escape (read-char stream)))
                   (write-char (case escape
                                 (#\n (code-char 10))
                                 (#\t (code-char 9))
                                 (#\r (code-char 13))
                                 (#\b (code-char 8))
                                 (#\f (code-char 12))
                                 (#\u (json-unicode-escape stream))
                                 (t escape))
                               out))
                 (write-char char out)))))

(defun json-value (stream)
  (let ((char (json-next-char stream)))
    (if (eql char #\")
        (json-string-body stream)
        (let ((token (with-output-to-string (out)
                       (write-char char out)
                       (loop for next = (peek-char nil stream nil)
                             while (and next (not (member next '(#\, #\} #\]))))
                             do (write-char (read-char stream) out)))))
          (setf token (string-trim '(#\Space #\Tab #\Return #\Newline) token))
          (if (string= token "null") :null (list :number token))))))

(defun json-object (stream)
  "The object whose opening brace has been read, as two lists: keys and values."
  (loop with keys = '() and values = '()
        do (json-expect stream #\")
           (push (json-string-body stream) keys)
           (json-expect stream #\:)
           (push (json-value stream) values)
           (unless (eql (json-next-char stream) #\,)
             (return (values (nreverse keys) (nreverse values))))))

(defun json-read-table (stream limit max-characters)
  "Read one array of objects whose opening bracket has been read. Returns the column names, the
rows (lists of values) and whether rows were left unread: after LIMIT rows, or after
MAX-CHARACTERS characters of text."
  (let ((columns '())
        (rows '())
        (count 0)
        (size 0))
    (loop
      (json-expect stream #\{)
      (multiple-value-bind (keys values) (json-object stream)
        (when (or (>= count limit) (> size max-characters))
          (return (values columns (nreverse rows) t)))
        (unless columns (setf columns keys))
        (push values rows)
        (incf count)
        (dolist (value values)
          (incf size (if (stringp value) (length value) 8))))
      (unless (eql (json-next-char stream) #\,)
        (return (values columns (nreverse rows) nil))))))
