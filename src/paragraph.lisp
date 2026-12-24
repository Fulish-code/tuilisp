;;;; src/paragraph.lisp
;;;;
;;;; The paragraph widget: text with optional wrapping, scrolling, alignment and a block.
;;;; Port of ratatui-widgets/src/paragraph.rs.
;;;;
;;;; A paragraph is immutable: PARAGRAPH-WITH returns a changed copy, as Ratatui's builder methods
;;;; do (and LEFT-ALIGNED, CENTERED, RIGHT-ALIGNED and the style shorthands work on it too).
;;;; Without wrapping, a line that does not fit is cut at the right edge, and the paragraph can
;;;; be scrolled sideways. With wrapping, lines are broken at the spaces between words, and
;;;; words longer than the area are broken in the middle.

(in-package #:tuilisp)

(deftype wrap ()
  "How a paragraph breaks the lines that are too long for its area: NIL (it does not: they are
cut), :TRIM (at the spaces between words, removing the spaces at the start of the lines it
makes) or :NO-TRIM (the same, keeping them, which preserves indentation). Ratatui's
Option<Wrap> and Wrap { trim }."
  '(member nil :trim :no-trim))

(defstruct (paragraph (:constructor %paragraph (block style wrap text scroll-y scroll-x alignment))
                      (:copier nil)
                      (:predicate paragraph-p))
  "A text with a block around it, a style, wrapping, a scroll offset and an alignment. Ratatui's
Paragraph."
  (block nil :read-only t)
  (style (style) :type style :read-only t)
  (wrap nil :type wrap :read-only t)
  (text (text nil) :type text :read-only t)
  (scroll-y 0 :type u16 :read-only t)
  (scroll-x 0 :type u16 :read-only t)
  (alignment :left :type horizontal-alignment :read-only t))

(defun paragraph (text &key block style wrap (scroll '(0 0)) alignment)
  "A paragraph of TEXT, a text designator (see ENSURE-TEXT). BLOCK is a block that goes around
it, STYLE a style designator for the whole area, WRAP one of the values of the type WRAP and
SCROLL a list (VERTICAL HORIZONTAL) of the lines and columns to skip at the start. The lines
that have no alignment are aligned as ALIGNMENT says, which is the alignment of TEXT, or :LEFT
if it has none. Ratatui's Paragraph::new with its builder methods."
  (let ((text (ensure-text text)))
    (check-type wrap wrap)
    (check-type alignment (or null horizontal-alignment))
    (check-type block (or null block-widget))
    (destructuring-bind (scroll-y scroll-x) scroll
      (%paragraph block (ensure-style style) wrap text scroll-y scroll-x
                  (or alignment (text-alignment text) :left)))))

(defun make-paragraph (text &rest keys &key block style wrap scroll alignment)
  "The same as PARAGRAPH, under the MAKE- name that the other widget constructors have."
  (declare (ignore block style wrap scroll alignment))
  (apply #'paragraph text keys))

(defun paragraph-scroll (paragraph)
  "The scroll offset of PARAGRAPH, as a list (VERTICAL HORIZONTAL)."
  (list (paragraph-scroll-y paragraph) (paragraph-scroll-x paragraph)))

(defun paragraph-with (paragraph &key (block (paragraph-block paragraph))
                                   (style (paragraph-style paragraph))
                                   (wrap (paragraph-wrap paragraph))
                                   (scroll (paragraph-scroll paragraph))
                                   (alignment (paragraph-alignment paragraph)))
  "PARAGRAPH with some of its parts replaced. The keywords are those of PARAGRAPH, and a part
that is not given stays as it is (give NIL to remove the block or the wrapping)."
  (check-type wrap wrap)
  (check-type alignment horizontal-alignment)
  (check-type block (or null block-widget))
  (destructuring-bind (scroll-y scroll-x) scroll
    (%paragraph block (ensure-style style) wrap (paragraph-text paragraph) scroll-y scroll-x
                alignment)))

(defmethod style-of ((paragraph paragraph)) (paragraph-style paragraph))

(defmethod restyle ((paragraph paragraph) style)
  (paragraph-with paragraph :style style))

(defmethod with-alignment ((paragraph paragraph) alignment)
  (paragraph-with paragraph :alignment alignment))

(defmethod print-object ((paragraph paragraph) stream)
  (with-debug-output (paragraph stream)
    (format stream "~S" (paragraph-text paragraph))))

;;; Measuring

(defun paragraph-line-count (paragraph width)
  "The number of lines PARAGRAPH takes when it is rendered in an area WIDTH columns wide,
including the rows of its block (borders, titles and padding). Zero if WIDTH is zero. Ratatui's
Paragraph::line_count."
  (if (< width 1)
      0
      (multiple-value-bind (top bottom)
          (if (paragraph-block paragraph) (block-vertical-space (paragraph-block paragraph)) (values 0 0))
        (let ((count
                (if (paragraph-wrap paragraph)
                    (let ((composer (make-word-wrapper
                                     (loop for line in (text-lines (paragraph-text paragraph))
                                           collect (cons (loop for span in (line-spans line)
                                                               append (span-styled-graphemes
                                                                       span (paragraph-style paragraph)))
                                                         (or (line-alignment line)
                                                             (paragraph-alignment paragraph))))
                                     width (eq (paragraph-wrap paragraph) :trim)))
                          (count 0))
                      (loop while (next-line composer)
                            do (incf count))
                      count)
                    (text-height (paragraph-text paragraph)))))
          (+ count top bottom)))))

(defun paragraph-line-width (paragraph)
  "The width in columns of the widest line of PARAGRAPH, with the columns of its block (borders
and padding). Ratatui's Paragraph::line_width."
  (multiple-value-bind (left right)
      (if (paragraph-block paragraph) (block-horizontal-space (paragraph-block paragraph)) (values 0 0))
    (+ (text-width (paragraph-text paragraph)) left right)))

;;; Rendering

(defmethod render ((paragraph paragraph) area buffer)
  (let ((area (rect-intersection area (buffer-area buffer))))
    (buffer-set-style buffer area (paragraph-style paragraph))
    (render (paragraph-block paragraph) area buffer)
    (render-paragraph-text paragraph (block-inner (paragraph-block paragraph) area) buffer)
    nil))

(defun render-paragraph-text (paragraph text-area buffer)
  "Draw the text of PARAGRAPH into TEXT-AREA, which is the area inside its block."
  (unless (rect-empty-p text-area)
    (buffer-set-style buffer text-area (paragraph-style paragraph))
    (let* ((text (paragraph-text paragraph))
           (lines (text-lines text))
           (default-alignment (paragraph-alignment paragraph)))
      (flet ((input-function (lines)
               ;; the graphemes of each line are only made when the composer asks for the line
               (lambda ()
                 (let ((line (pop lines)))
                   (when line
                     (cons (line-styled-graphemes line (text-style text))
                           (or (line-alignment line) default-alignment)))))))
        (if (paragraph-wrap paragraph)
            (let ((composer (make-word-wrapper (input-function lines) (rect-width text-area)
                                               (eq (paragraph-wrap paragraph) :trim))))
              ;; compute the lines until the scroll offset is reached
              (dotimes (i (paragraph-scroll-y paragraph))
                (unless (next-line composer)
                  (return-from render-paragraph-text nil)))
              (render-composed-lines composer text-area buffer))
            ;; skip directly to the first line that is drawn
            (render-composed-lines
             (make-line-truncator (input-function (nthcdr (paragraph-scroll-y paragraph) lines))
                                  (rect-width text-area) (paragraph-scroll-x paragraph))
             text-area buffer))))))

(defun render-composed-lines (composer area buffer)
  "Draw the lines of COMPOSER one under the other from the top of AREA, up to its height."
  (loop for y from 0 below (rect-height area)
        for wrapped = (next-line composer)
        while wrapped
        do (render-wrapped-line wrapped area buffer y)))

(defun line-offset (line-width area-width alignment)
  "The column where a line LINE-WIDTH columns wide starts in an area AREA-WIDTH columns wide."
  (ecase alignment
    (:center (sat- (floor area-width 2) (floor line-width 2)))
    (:right (sat- area-width line-width))
    (:left 0)))

(defun render-wrapped-line (wrapped area buffer y)
  "Draw the line WRAPPED on the row Y of AREA."
  (let ((x (line-offset (wrapped-line-width wrapped) (rect-width area)
                        (wrapped-line-alignment wrapped))))
    (dolist (grapheme (wrapped-line-graphemes wrapped))
      (let* ((symbol (styled-grapheme-symbol grapheme))
             (width (string-cell-width symbol)))
        (unless (zerop width)
          (cell-set-style (cell-set-symbol (buffer-ref buffer (sat+ (rect-left area) x)
                                                       (sat+ (rect-top area) y))
                                           symbol)
                          (styled-grapheme-style grapheme))
          (incf x width))))))
