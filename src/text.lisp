;;;; src/text.lisp
;;;;
;;;; Styled text: graphemes, spans, lines, texts and masked strings.
;;;; Port of ratatui-core/src/text.rs and text/{grapheme,span,line,text,masked}.rs, and of the
;;;; Stylize implementations for strings, characters and numbers in style/stylize.rs.
;;;;
;;;; The three types form a hierarchy: a SPAN is a string with one style, a LINE is a list of
;;;; spans (plus a style and an optional alignment) and a TEXT is a list of lines (plus a style
;;;; and an optional alignment). All of them are immutable structures: the operations return new
;;;; values. Compare them with SPAN=, LINE= and TEXT=, not with EQUALP, because EQUALP compares
;;;; strings without regard to case.
;;;;
;;;; Wherever a span, line or text is expected, a designator works too (see ENSURE-SPAN,
;;;; ENSURE-LINE and ENSURE-TEXT): a string, a list of designators of the next smaller type, or
;;;; a value of a smaller type. Strings, characters and numbers can also be styled directly:
;;;; (RED "hello") is a span.

(in-package #:tuilisp)

;;; Character and string helpers

(defun rust-whitespace-p (char)
  "True if CHAR has the White_Space property (Rust's char::is_whitespace)."
  (let ((code (char-code char)))
    (or (<= #x9 code #xD) (= code #x20) (= code #x85) (= code #xA0) (= code #x1680)
        (<= #x2000 code #x200A) (= code #x2028) (= code #x2029) (= code #x202F)
        (= code #x205F) (= code #x3000))))

(defun rust-control-char-p (char)
  "True if CHAR is a control character, category Cc (Rust's char::is_control)."
  (let ((code (char-code char)))
    (or (<= code #x1F) (<= #x7F code #x9F))))

(defun rust-lines (string)
  "The lines of STRING as Rust's str::lines splits them: at LF, dropping a CR before the LF
and the empty piece after a final LF."
  (let ((lines '())
        (start 0)
        (end (length string)))
    (loop while (< start end)
          do (let ((newline (position #\Newline string :start start)))
               (cond (newline
                      (let ((stop (if (and (> newline start)
                                           (char= (char string (1- newline)) #\Return))
                                      (1- newline)
                                      newline)))
                        (push (subseq string start stop) lines)
                        (setf start (1+ newline))))
                     (t (push (subseq string start) lines)
                        (setf start end)))))
    (nreverse lines)))

(defun float-display-string (float)
  "FLOAT as Rust's Display prints it: the shortest digits that read back the same, without an
exponent and without a trailing \".0\"."
  (let* ((*read-default-float-format* (if (typep float 'double-float) 'double-float 'single-float))
         (negative (minusp float))
         (printed (prin1-to-string (abs float)))
         (e (position-if (lambda (c) (member c '(#\e #\E #\d #\D #\f #\F #\s #\S #\l #\L)))
                         printed))
         (mantissa (subseq printed 0 e))
         (exponent (if e (parse-integer printed :start (1+ e)) 0))
         (dot (or (position #\. mantissa) (length mantissa)))
         (digits (remove #\. mantissa))
         (point (+ dot exponent))
         (text (cond ((<= point 0)
                      (concatenate 'string "0." (make-string (- point) :initial-element #\0)
                                   digits))
                     ((>= point (length digits))
                      (concatenate 'string digits
                                   (make-string (- point (length digits)) :initial-element #\0)))
                     (t (concatenate 'string (subseq digits 0 point) "." (subseq digits point))))))
    (when (find #\. text)
      (setf text (string-right-trim "0" text))
      (setf text (string-right-trim "." text)))
    (when (string= text "") (setf text "0"))
    (if negative (concatenate 'string "-" text) text)))

(defun display-string (object)
  "OBJECT printed the way Rust's Display would: strings and characters as they are, floats
without an exponent, anything else with PRINC."
  (typecase object
    (string object)
    (character (string object))
    (float (float-display-string object))
    (t (let ((*print-base* 10) (*print-radix* nil))
         (princ-to-string object)))))

;;; Styled graphemes

(defstruct (styled-grapheme (:constructor %styled-grapheme (symbol style))
                            (:copier nil)
                            (:predicate styled-grapheme-p))
  "A grapheme (a string) with a style: the smallest unit of text, used for rendering. It is
not a part of the text hierarchy. Ratatui's StyledGrapheme."
  (symbol "" :type string :read-only t)
  (style (style) :type style :read-only t))

(defun styled-grapheme (symbol &optional style)
  "A styled grapheme with the string SYMBOL and STYLE (a style designator)."
  (check-type symbol string)
  (%styled-grapheme symbol (ensure-style style)))

(defun styled-grapheme= (a b)
  "True if the styled graphemes A and B have the same symbol and style."
  (and (string= (styled-grapheme-symbol a) (styled-grapheme-symbol b))
       (equalp (styled-grapheme-style a) (styled-grapheme-style b))))

(defun styled-grapheme-whitespace-p (grapheme)
  "True if GRAPHEME is a zero-width space or only whitespace other than a no-break space."
  (let ((symbol (styled-grapheme-symbol grapheme)))
    (or (string= symbol (string (code-char #x200B)))
        (and (every #'rust-whitespace-p symbol)
             (not (string= symbol (string (code-char #xA0))))))))

(defmethod print-object ((grapheme styled-grapheme) stream)
  (print-unreadable-object (grapheme stream :type t)
    (format stream "~S ~S" (styled-grapheme-symbol grapheme)
            (style-form (styled-grapheme-style grapheme)))))

;;; Masked strings

(defstruct (masked (:constructor masked (inner mask-char))
                   (:copier nil)
                   (:predicate masked-p))
  "A string that is shown as a series of the same character, such as a password. Ratatui's
Masked. PRINC prints the masked value; PRIN1 prints the underlying string, like Rust's Debug."
  (inner "" :type string :read-only t)
  (mask-char (code-char 0) :type character :read-only t))

(defun masked-value (masked)
  "The string of MASKED with every character replaced by the mask character."
  (make-string (length (masked-inner masked)) :initial-element (masked-mask-char masked)))

(defmethod print-object ((masked masked) stream)
  (if *print-escape*
      (print-unreadable-object (masked stream :type t)
        (format stream "~S" (masked-inner masked)))
      (write-string (masked-value masked) stream)))

;;; Spans

(defstruct (span (:constructor %span (content style))
                 (:copier nil)
                 (:predicate span-p))
  "A string with a single style. Ratatui's Span."
  (content "" :type string :read-only t)
  (style (style) :type style :read-only t))

(defun ensure-content (designator)
  "The string for a span's content: a string, or a masked string (its masked value)."
  (etypecase designator
    (string designator)
    (masked (masked-value designator))))

(defun span (content &optional style)
  "A span with CONTENT (a string) and STYLE (a style designator). (SPAN \"\") is the empty span.
Ratatui's Span::raw and Span::styled."
  (%span (ensure-content content) (ensure-style style)))

(defun ensure-span (designator)
  "Turn a span designator into a span: a span, a string, or a masked string."
  (if (span-p designator) designator (span designator)))

(defun span-with-content (span content)
  "SPAN with CONTENT (a string) in place of its content. Ratatui's Span::content."
  (%span (ensure-content content) (span-style span)))

(defun span= (a b)
  "True if the spans A and B have the same content and style."
  (and (string= (span-content a) (span-content b))
       (equalp (span-style a) (span-style b))))

(defun span-width (span)
  "The number of terminal columns the content of SPAN takes."
  (string-width (span-content span)))

(defun span-string (span)
  "The content of SPAN with its line breaks removed, as Rust's Display prints a span."
  (apply #'concatenate 'string (rust-lines (span-content span))))

(defun span-styled-graphemes (span &optional base-style)
  "The graphemes of SPAN as a list of styled graphemes. Their style is BASE-STYLE patched with
the style of SPAN. Graphemes that contain a control character are left out."
  (let ((style (patch-style (ensure-style base-style) (span-style span))))
    (loop for grapheme in (string-graphemes (span-content span))
          unless (find-if #'rust-control-char-p grapheme)
            collect (%styled-grapheme grapheme style))))

(defun span-form (span)
  "A Lisp form that evaluates to SPAN."
  (if (equalp (span-style span) (style))
      `(span ,(span-content span))
      `(span ,(span-content span) ,(style-form (span-style span)))))

(defmethod print-object ((span span) stream)
  (if *print-escape*
      (print-unreadable-object (span stream :type t)
        (format stream "~{~S~^ ~}" (rest (span-form span))))
      (write-string (span-string span) stream)))

;;; Lines

(defstruct (line (:constructor %line (spans style alignment))
                 (:copier nil)
                 (:predicate line-p))
  "A list of spans with a style and an optional alignment (:LEFT, :CENTER or :RIGHT, or NIL
when the line has none). Ratatui's Line."
  (spans '() :type list :read-only t)
  (style (style) :type style :read-only t)
  (alignment nil :type (or null horizontal-alignment) :read-only t))

(defun raw-line-spans (string)
  "The spans for a string: one per line of the string."
  (mapcar #'span (rust-lines string)))

(defun ensure-line (designator)
  "Turn a line designator into a line: a line, a span, a string or masked string (one span per
line of the string), or a list of span designators."
  (etypecase designator
    (line designator)
    (span (%line (list designator) (style) nil))
    (string (%line (raw-line-spans designator) (style) nil))
    (list (%line (mapcar #'ensure-span designator) (style) nil))))

(defun line (designator &key (style nil style-p) (alignment nil alignment-p))
  "A line made from DESIGNATOR (see ENSURE-LINE) with STYLE (a style designator) and ALIGNMENT.
(LINE NIL) is the empty line. A style or an alignment that is given replaces the one of
DESIGNATOR when that is already a line. Ratatui's Line::raw, Line::styled and Line::from."
  (let ((base (ensure-line designator)))
    (when alignment-p (check-type alignment (or null horizontal-alignment)))
    (if (or style-p alignment-p)
        (%line (line-spans base)
               (if style-p (ensure-style style) (line-style base))
               (if alignment-p alignment (line-alignment base)))
        base)))

(defun line= (a b)
  "True if the lines A and B have the same spans, style and alignment."
  (and (eql (line-alignment a) (line-alignment b))
       (equalp (line-style a) (line-style b))
       (= (length (line-spans a)) (length (line-spans b)))
       (every #'span= (line-spans a) (line-spans b))))

(defun line-with-spans (line spans)
  "LINE with SPANS (a list of span designators) in place of its spans."
  (%line (mapcar #'ensure-span spans) (line-style line) (line-alignment line)))

(defun line-width (line)
  "The number of terminal columns LINE takes: the sum of the widths of its spans."
  (reduce #'+ (line-spans line) :key #'span-width))

(defun line-string (line)
  "The contents of the spans of LINE joined into a string (line breaks included)."
  (apply #'concatenate 'string (mapcar #'span-content (line-spans line))))

(defun line-styled-graphemes (line &optional base-style)
  "The graphemes of LINE as a list of styled graphemes. Their style is BASE-STYLE patched with
the style of LINE and then with the style of each span."
  (let ((style (patch-style (ensure-style base-style) (line-style line))))
    (loop for span in (line-spans line)
          append (span-styled-graphemes span style))))

(defun line-push-span (line span)
  "LINE with the span designator SPAN added at the end. Ratatui's Line::push_span, and
`Line + Span` and `Line += Span`."
  (%line (append (line-spans line) (list (ensure-span span)))
         (line-style line) (line-alignment line)))

(defun line-extend (line spans)
  "LINE with the span designators in the list SPANS added at the end."
  (%line (append (line-spans line) (mapcar #'ensure-span spans))
         (line-style line) (line-alignment line)))

(defun span-add (span other)
  "The line made of the spans SPAN and OTHER. Ratatui's `Span + Span`."
  (%line (list (ensure-span span) (ensure-span other)) (style) nil))

(defun line-form (line)
  "A Lisp form that evaluates to LINE."
  `(line ,(and (line-spans line) `(list ,@(mapcar #'span-form (line-spans line))))
         ,@(unless (equalp (line-style line) (style))
             (list :style (style-form (line-style line))))
         ,@(when (line-alignment line)
             (list :alignment (line-alignment line)))))

(defmethod print-object ((line line) stream)
  (if *print-escape*
      (print-unreadable-object (line stream :type t)
        (format stream "~{~S~^ ~}" (rest (line-form line))))
      (dolist (span (line-spans line))
        (write-string (span-string span) stream))))

;;; Texts

(defstruct (text (:constructor %text (lines style alignment))
                 (:copier nil)
                 (:predicate text-p))
  "A list of lines with a style and an optional alignment (:LEFT, :CENTER or :RIGHT, or NIL
when the text has none). Ratatui's Text."
  (lines '() :type list :read-only t)
  (style (style) :type style :read-only t)
  (alignment nil :type (or null horizontal-alignment) :read-only t))

(defun raw-text-lines (string)
  "The lines for a string: one per line of the string, or a single empty line if it is empty."
  (if (zerop (length string))
      (list (ensure-line ""))
      (mapcar #'ensure-line (rust-lines string))))

(defun ensure-text (designator)
  "Turn a text designator into a text: a text, a line, a span, a string or masked string (one
line per line of the string), or a list of line designators."
  (etypecase designator
    (text designator)
    (line (%text (list designator) (style) nil))
    (span (%text (list (ensure-line designator)) (style) nil))
    (string (%text (raw-text-lines designator) (style) nil))
    (masked (%text (raw-text-lines (masked-value designator)) (style) nil))
    (list (%text (mapcar #'ensure-line designator) (style) nil))))

(defun text (designator &key (style nil style-p) (alignment nil alignment-p))
  "A text made from DESIGNATOR (see ENSURE-TEXT) with STYLE (a style designator) and ALIGNMENT.
(TEXT NIL) is the empty text. A style or an alignment that is given replaces the one of
DESIGNATOR when that is already a text. Ratatui's Text::raw, Text::styled and Text::from."
  (let ((base (ensure-text designator)))
    (when alignment-p (check-type alignment (or null horizontal-alignment)))
    (if (or style-p alignment-p)
        (%text (text-lines base)
               (if style-p (ensure-style style) (text-style base))
               (if alignment-p alignment (text-alignment base)))
        base)))

(defun text= (a b)
  "True if the texts A and B have the same lines, style and alignment."
  (and (eql (text-alignment a) (text-alignment b))
       (equalp (text-style a) (text-style b))
       (= (length (text-lines a)) (length (text-lines b)))
       (every #'line= (text-lines a) (text-lines b))))

(defun text-width (text)
  "The width in terminal columns of the widest line of TEXT (0 if it has none)."
  (reduce #'max (text-lines text) :key #'line-width :initial-value 0))

(defun text-height (text)
  "The number of lines of TEXT."
  (length (text-lines text)))

(defun text-push-line (text line)
  "TEXT with the line designator LINE added at the end. Ratatui's Text::push_line, and
`Text + Line` and `Text += Line`."
  (%text (append (text-lines text) (list (ensure-line line)))
         (text-style text) (text-alignment text)))

(defun text-push-span (text span)
  "TEXT with the span designator SPAN added at the end of its last line, or as a new line if
the text has none. Ratatui's Text::push_span."
  (let ((lines (text-lines text))
        (span (ensure-span span)))
    (%text (if lines
               (append (butlast lines) (list (line-push-span (car (last lines)) span)))
               (list (ensure-line span)))
           (text-style text) (text-alignment text))))

(defun text-extend (text lines)
  "TEXT with the line designators in the list LINES added at the end."
  (%text (append (text-lines text) (mapcar #'ensure-line lines))
         (text-style text) (text-alignment text)))

(defun text-add-text (text other)
  "TEXT with the lines of the text OTHER added at the end; the style and alignment of OTHER
are dropped. Ratatui's `Text + Text` and `Text += Text`."
  (%text (append (text-lines text) (text-lines (ensure-text other)))
         (text-style text) (text-alignment text)))

(defun line-add-line (line other)
  "The text made of the lines LINE and OTHER. Ratatui's `Line + Line`."
  (%text (list (ensure-line line) (ensure-line other)) (style) nil))

(defun text-form (text)
  "A Lisp form that evaluates to TEXT."
  `(text ,(and (text-lines text) `(list ,@(mapcar #'line-form (text-lines text))))
         ,@(unless (equalp (text-style text) (style))
             (list :style (style-form (text-style text))))
         ,@(when (text-alignment text)
             (list :alignment (text-alignment text)))))

(defmethod print-object ((text text) stream)
  (if *print-escape*
      (print-unreadable-object (text stream :type t)
        (format stream "~{~S~^ ~}" (rest (text-form text))))
      (format stream "~{~A~^~%~}" (text-lines text))))

;;; Conversions from any object (Ratatui's ToSpan, ToLine and ToText)

(defun to-span (object)
  "A span with the text OBJECT displays as (see DISPLAY-STRING)."
  (span (display-string object)))

(defun to-line (object)
  "A line with the text OBJECT displays as."
  (ensure-line (display-string object)))

(defun to-text (object)
  "A text with the text OBJECT displays as."
  (ensure-text (display-string object)))

;;; Alignment

(defgeneric with-alignment (object alignment)
  (:documentation "OBJECT (a line or a text) with ALIGNMENT, one of :LEFT, :CENTER, :RIGHT or
NIL (none). Ratatui's Line::alignment and Text::alignment."))

(defmethod with-alignment ((line line) alignment)
  (check-type alignment (or null horizontal-alignment))
  (%line (line-spans line) (line-style line) alignment))

(defmethod with-alignment ((text text) alignment)
  (check-type alignment (or null horizontal-alignment))
  (%text (text-lines text) (text-style text) alignment))

(defmethod with-alignment ((span span) alignment)
  (with-alignment (ensure-line span) alignment))

(defun left-aligned (object)
  "OBJECT, a span, line or text, left aligned. A span becomes a line."
  (with-alignment object :left))

(defun centered (object)
  "OBJECT, a span, line or text, centered. A span becomes a line."
  (with-alignment object :center))

(defun right-aligned (object)
  "OBJECT, a span, line or text, right aligned. A span becomes a line."
  (with-alignment object :right))

;;; The styling protocol (see stylize.lisp)

(defmethod style-of ((object span)) (span-style object))
(defmethod style-of ((object line)) (line-style object))
(defmethod style-of ((object text)) (text-style object))
(defmethod style-of ((object styled-grapheme)) (styled-grapheme-style object))
(defmethod style-of ((object string)) (style))
(defmethod style-of ((object character)) (style))
(defmethod style-of ((object number)) (style))

(defmethod restyle ((object span) style)
  (%span (span-content object) (ensure-style style)))

(defmethod restyle ((object line) style)
  (%line (line-spans object) (ensure-style style) (line-alignment object)))

(defmethod restyle ((object text) style)
  (%text (text-lines object) (ensure-style style) (text-alignment object)))

(defmethod restyle ((object styled-grapheme) style)
  (%styled-grapheme (styled-grapheme-symbol object) (ensure-style style)))

(defmethod restyle ((object string) style)
  (span object style))

(defmethod restyle ((object character) style)
  (span (string object) style))

(defmethod restyle ((object number) style)
  (span (display-string object) style))

(defmethod patch-style ((object span) other)
  (restyle object (patch-style (span-style object) other)))

(defmethod patch-style ((object line) other)
  (restyle object (patch-style (line-style object) other)))

(defmethod patch-style ((object text) other)
  (restyle object (patch-style (text-style object) other)))
