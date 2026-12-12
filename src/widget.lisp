;;;; src/widget.lisp
;;;;
;;;; The widget protocol, and the widgets of the text hierarchy: strings, spans, lines and texts.
;;;; Port of ratatui-core/src/widgets/{widget,stateful_widget}.rs and of the Widget
;;;; implementations in text/{span,line,text}.rs.
;;;;
;;;; A widget is any object with a RENDER method: it draws itself into a part of a buffer.
;;;; A stateful widget has a RENDER-STATEFUL method as well, which also reads and updates a
;;;; state object that the application keeps between frames. Widgets draw only inside the
;;;; intersection of their area and the area of the buffer, and never signal an error because
;;;; they are too big. Ratatui implements the same traits for references and for owned values;
;;;; in Lisp every widget is used through a reference, so there is only one method.

(in-package #:tuilisp)

(defgeneric render (widget area buffer)
  (:documentation "Draw WIDGET into the part AREA of BUFFER. A NIL widget draws nothing, like
Ratatui's None."))

(defgeneric render-stateful (widget area buffer state)
  (:documentation "Draw WIDGET into the part AREA of BUFFER, reading and updating STATE."))

(defmethod render ((widget null) area buffer)
  (declare (ignore area buffer))
  nil)

(defmethod render ((widget string) area buffer)
  "Draw the string on the first row of AREA, cut at its width, with no style."
  (buffer-set-stringn buffer (rect-x area) (rect-y area) widget (rect-width area) (style))
  nil)

;;; Spans

(defmethod render ((span span) area buffer)
  (let ((area (rect-intersection area (buffer-area buffer))))
    (unless (rect-empty-p area)
      (let ((x (rect-x area))
            (y (rect-y area)))
        (loop for grapheme in (span-styled-graphemes span (style))
              for first = t then nil
              do (let* ((symbol (styled-grapheme-symbol grapheme))
                        (style (styled-grapheme-style grapheme))
                        (symbol-width (string-cell-width symbol))
                        (next-x (sat+ x symbol-width)))
                   (when (> next-x (rect-right area))
                     (return))
                   (cond (first
                          ;; the first grapheme is always set on the cell
                          (cell-set-style (cell-set-symbol (buffer-ref buffer x y) symbol) style))
                         ((= x (rect-x area))
                          ;; there are zero-width graphemes in the first cell, so the symbol
                          ;; is appended to it
                          (cell-set-style (cell-append-symbol (buffer-ref buffer x y) symbol)
                                          style))
                         ((zerop symbol-width)
                          ;; zero-width graphemes are appended to the previous cell
                          (cell-set-style (cell-append-symbol (buffer-ref buffer (1- x) y) symbol)
                                          style))
                         (t
                          (cell-set-style (cell-set-symbol (buffer-ref buffer x y) symbol)
                                          style)))
                   ;; a wide grapheme hides the cells it covers, which are reset so that they
                   ;; are not drawn again if the grapheme is overwritten (their style is not
                   ;; changed, as BUFFER-SET-SPAN does)
                   (loop for hidden from (1+ x) below next-x
                         do (cell-reset (buffer-ref buffer hidden y)))
                   (setf x next-x)))))
    nil))

;;; Lines

(defun spans-after-width (spans skip-width)
  "The spans of SPANS that are visible after the first SKIP-WIDTH columns of a line, as a list
of (SPAN WIDTH OFFSET): a span that is only partly visible is cut at the start, WIDTH is the
width of what is left and OFFSET the columns to leave blank before it, when the cut falls in
the middle of a wide grapheme. Spans entirely before SKIP-WIDTH are dropped."
  (let ((result '()))
    (dolist (span spans)
      (let ((span-width (span-width span)))
        (if (>= skip-width span-width)
            (setf skip-width (- skip-width span-width))
            (let ((available (- span-width skip-width)))
              (setf skip-width 0)
              (if (<= span-width available)
                  (push (list span span-width 0) result)
                  (multiple-value-bind (content actual-width)
                      (truncate-string-start (span-content span) available)
                    (push (list (span content (span-style span))
                                actual-width
                                (min +u16-max+ (- available actual-width)))
                          result)))))))
    (nreverse result)))

(defun render-spans (spans area buffer span-skip-width)
  "Draw the spans of SPANS that are visible, one after another, starting at the left of AREA."
  (dolist (entry (spans-after-width spans span-skip-width))
    (destructuring-bind (span span-width offset) entry
      (setf area (rect-indent-x area offset))
      (when (rect-empty-p area)
        (return))
      (render span area buffer)
      (setf area (rect-indent-x area (min +u16-max+ span-width))))))

(defun render-line-with-alignment (line area buffer parent-alignment)
  "Draw LINE into the first row of AREA. A line with no alignment of its own is aligned as
PARENT-ALIGNMENT says, which is how a text or a paragraph aligns its lines."
  (let ((area (rect-intersection area (buffer-area buffer))))
    (when (rect-empty-p area)
      (return-from render-line-with-alignment nil))
    (let ((area (%rect (rect-x area) (rect-y area) (rect-width area) 1))
          (line-width (line-width line)))
      (when (zerop line-width)
        (return-from render-line-with-alignment nil))
      (buffer-set-style buffer area (line-style line))
      (let ((alignment (or (line-alignment line) parent-alignment))
            (area-width (rect-width area)))
        (if (<= line-width area-width)
            (let ((indent (min +u16-max+
                               (ecase alignment
                                 (:center (floor (- area-width line-width) 2))
                                 (:right (- area-width line-width))
                                 ((:left nil) 0)))))
              (render-spans (line-spans line) (rect-indent-x area indent) buffer 0))
            ;; There is not enough space for the whole line. The right side is cut by the
            ;; width of the area, so only the left side needs to be skipped.
            (render-spans (line-spans line) area buffer
                          (ecase alignment
                            (:center (floor (- line-width area-width) 2))
                            (:right (- line-width area-width))
                            ((:left nil) 0))))))
    nil))

(defmethod render ((line line) area buffer)
  (render-line-with-alignment line area buffer nil))

;;; Texts

(defmethod render ((text text) area buffer)
  (let ((area (rect-intersection area (buffer-area buffer))))
    (buffer-set-style buffer area (text-style text))
    (loop for line in (text-lines text)
          for line-area in (rect-rows area)
          do (render-line-with-alignment line line-area buffer (text-alignment text)))
    nil))
