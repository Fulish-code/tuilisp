;;;; src/block.lisp
;;;;
;;;; The block widget: a border, titles and padding around an area, which holds other widgets.
;;;; Port of ratatui-widgets/src/block.rs.
;;;;
;;;; BLOCK and FILL are names of the CL package, so the structure is called BLOCK-WIDGET; its
;;;; constructor is MAKE-BLOCK and its accessors start with BLOCK-. Blocks are immutable:
;;;; BLOCK-WITH and BLOCK-WITH-TITLE return a changed copy, as Ratatui's builder methods do.
;;;;
;;;; A block is used as the frame of another widget (see PARAGRAPH): ask it for the area inside
;;;; with BLOCK-INNER, render the block, then render the content in that area.

(in-package #:tuilisp)

(deftype title-position ()
  "Where the titles of a block go: :TOP or :BOTTOM."
  '(member :top :bottom))

(defstruct (block-widget (:conc-name block-)
                         (:constructor %make-block (titles titles-style titles-alignment
                                                    titles-position borders border-style
                                                    border-set style padding merge-borders
                                                    shadow))
                         (:copier nil)
                         (:predicate block-p))
  "A block: optional borders on each side, titles on the top and bottom borders, padding and a
style. TITLES is a list of (POSITION . LINE), where POSITION is :TOP, :BOTTOM or NIL when the
title goes where TITLES-POSITION says. Ratatui's Block."
  (titles '() :type list :read-only t)
  (titles-style (style) :type style :read-only t)
  (titles-alignment :left :type horizontal-alignment :read-only t)
  (titles-position :top :type title-position :read-only t)
  (borders +borders-none+ :type borders :read-only t)
  (border-style (style) :type style :read-only t)
  (border-set +border-plain+ :type border-set :read-only t)
  (style (style) :type style :read-only t)
  (padding (padding-zero) :type padding :read-only t)
  (merge-borders :replace :type merge-strategy :read-only t)
  (shadow nil :read-only t))

(defun ensure-title (designator)
  "The (POSITION . LINE) entry for a title designator: a line designator (see ENSURE-LINE),
which goes where the block puts its titles by default, or (:TOP designator) and
(:BOTTOM designator), which go on that side."
  (if (and (consp designator) (member (car designator) '(:top :bottom)))
      (cons (car designator) (ensure-line (second designator)))
      (cons nil (ensure-line designator))))

(defun make-block (&key titles (titles-style (style)) (titles-alignment :left)
                     (titles-position :top) (borders +borders-none+) (border-style (style))
                     border-type border-set (style (style)) (padding (padding-zero))
                     (merge-borders :replace) shadow)
  "A block. BORDERS is a set of borders (see ENSURE-BORDERS), BORDER-TYPE one of the types of
BORDER-TYPE or BORDER-SET a border set that is used instead (the default is :PLAIN). TITLES is a
list of titles (see ENSURE-TITLE); TITLES-STYLE, TITLES-ALIGNMENT and TITLES-POSITION apply to
the titles that do not set their own. STYLE, BORDER-STYLE and TITLES-STYLE are style designators,
PADDING is a padding or an integer, MERGE-BORDERS a merge strategy and SHADOW a shadow widget.
Ratatui's Block::new with its builder methods."
  (check-type titles-alignment horizontal-alignment)
  (check-type titles-position title-position)
  (check-type merge-borders merge-strategy)
  (%make-block (mapcar #'ensure-title titles) (ensure-style titles-style) titles-alignment
               titles-position (ensure-borders borders) (ensure-style border-style)
               (cond (border-set (check-type border-set border-set) border-set)
                     (border-type (border-type-set border-type))
                     (t +border-plain+))
               (ensure-style style) (ensure-padding padding) merge-borders shadow))

(defun bordered-block (&rest keys &key (borders +borders-all+) &allow-other-keys)
  "A block with borders on all sides, unless BORDERS says otherwise. The other keywords are
those of MAKE-BLOCK. Ratatui's Block::bordered."
  (apply #'make-block :borders borders keys))

(defun block-with (block &key (titles nil titles-p) (titles-style (block-titles-style block))
                           (titles-alignment (block-titles-alignment block))
                           (titles-position (block-titles-position block))
                           (borders (block-borders block))
                           (border-style (block-border-style block))
                           border-type border-set (style (block-style block))
                           (padding (block-padding block))
                           (merge-borders (block-merge-borders block))
                           (shadow (block-shadow block)))
  "BLOCK with the parts that are given replaced. The keywords are those of MAKE-BLOCK; TITLES
replaces all the titles (see BLOCK-WITH-TITLE to add one). Ratatui's builder methods."
  (check-type titles-alignment horizontal-alignment)
  (check-type titles-position title-position)
  (check-type merge-borders merge-strategy)
  (%make-block (if titles-p (mapcar #'ensure-title titles) (block-titles block))
               (ensure-style titles-style) titles-alignment titles-position
               (ensure-borders borders) (ensure-style border-style)
               (cond (border-set (check-type border-set border-set) border-set)
                     (border-type (border-type-set border-type))
                     (t (block-border-set block)))
               (ensure-style style) (ensure-padding padding) merge-borders shadow))

(defun block-with-title (block title &optional position)
  "BLOCK with the title designator TITLE (see ENSURE-LINE) added. POSITION is :TOP, :BOTTOM or
NIL for the position of the block. Ratatui's Block::title, title_top and title_bottom."
  (check-type position (or null title-position))
  (flet ((title-form (position title)
           (if position (list position title) title)))
    (block-with block :titles (append (mapcar (lambda (entry)
                                                (title-form (car entry) (cdr entry)))
                                              (block-titles block))
                                      (list (title-form position title))))))

(defmethod style-of ((block block-widget)) (block-style block))

(defmethod restyle ((block block-widget) style)
  (block-with block :style style))

(defmethod print-object ((block block-widget) stream)
  (with-debug-output (block stream)
    (format stream "~A" (borders-string (block-borders block)))))

;;; Areas

(defun block-has-title-at-position-p (block position)
  "True if BLOCK has a title that goes at POSITION, :TOP or :BOTTOM."
  (some (lambda (entry) (eq (or (car entry) (block-titles-position block)) position))
        (block-titles block)))

(defun block-inner (block area)
  "The part of AREA inside BLOCK: without the borders, the titles that take a row of their own
and the padding. A NIL BLOCK has no borders, so it is AREA. Ratatui's Block::inner and
BlockExt::inner_if_some."
  (if (null block)
      area
      (let* ((borders (block-borders block))
             (padding (block-padding block))
             (x (rect-x area))
             (y (rect-y area))
             (width (rect-width area))
             (height (rect-height area)))
        (when (borders-intersects-p borders +borders-left+)
          (setf x (min (sat+ x 1) (rect-right area))
                width (sat- width 1)))
        (when (or (borders-intersects-p borders +borders-top+)
                  (block-has-title-at-position-p block :top))
          (setf y (min (sat+ y 1) (rect-bottom area))
                height (sat- height 1)))
        (when (borders-intersects-p borders +borders-right+)
          (setf width (sat- width 1)))
        (when (or (borders-intersects-p borders +borders-bottom+)
                  (block-has-title-at-position-p block :bottom))
          (setf height (sat- height 1)))
        (setf x (sat+ x (padding-left padding))
              y (sat+ y (padding-top padding))
              width (sat- width (sat+ (padding-left padding) (padding-right padding)))
              height (sat- height (sat+ (padding-top padding) (padding-bottom padding))))
        (%rect x y width height))))

(defun block-horizontal-space (block)
  "The columns BLOCK takes on its left and on its right, as two values: borders and padding."
  (values (sat+ (padding-left (block-padding block))
                (if (borders-contains-p (block-borders block) +borders-left+) 1 0))
          (sat+ (padding-right (block-padding block))
                (if (borders-contains-p (block-borders block) +borders-right+) 1 0))))

(defun block-vertical-space (block)
  "The rows BLOCK takes at its top and at its bottom, as two values: borders, titles and
padding."
  (let ((has-top (or (borders-contains-p (block-borders block) +borders-top+)
                     (block-has-title-at-position-p block :top)))
        (has-bottom (or (borders-contains-p (block-borders block) +borders-bottom+)
                        (block-has-title-at-position-p block :bottom))))
    (values (sat+ (padding-top (block-padding block)) (if has-top 1 0))
            (sat+ (padding-bottom (block-padding block)) (if has-bottom 1 0)))))

;;; Rendering

(defmethod render ((block block-widget) area buffer)
  (let ((area (rect-intersection area (buffer-area buffer))))
    (unless (rect-empty-p area)
      (buffer-set-style buffer area (block-style block))
      (render-block-borders block area buffer)
      (render-block-titles block area buffer)
      (when (block-shadow block)
        (render (block-shadow block) area buffer)))
    nil))

(defun render-block-borders (block area buffer)
  (render-block-sides block area buffer)
  (render-block-corners block area buffer))

(defun render-block-sides (block area buffer)
  "Draw the sides of the borders of BLOCK, without the corners when the borders merge."
  (let* ((borders (block-borders block))
         (strategy (block-merge-borders block))
         (set (block-border-set block))
         (left (rect-left area))
         (top (rect-top area))
         ;; the right and bottom of a rect are outside of it
         (right (sat- (rect-right area) 1))
         (bottom (sat- (rect-bottom area) 1))
         ;; The first and last cell of each side are left out when there is an adjacent side,
         ;; as a merge would make a corner of a symbol of the side before the corner is
         ;; drawn, and some strategies would not give the right character from that.
         (merging (not (eq strategy :replace)))
         (left-inset (sat+ left (if (and merging (borders-contains-p borders +borders-left+)) 1 0)))
         (top-inset (sat+ top (if (and merging (borders-contains-p borders +borders-top+)) 1 0)))
         (right-inset (sat- right (if (and merging (borders-contains-p borders +borders-right+))
                                      1 0)))
         (bottom-inset (sat- bottom (if (and merging (borders-contains-p borders +borders-bottom+))
                                        1 0))))
    (flet ((draw (border x-start x-end y-start y-end symbol)
             (when (borders-contains-p borders border)
               (loop for x from x-start to x-end
                     do (loop for y from y-start to y-end
                              do (cell-set-style
                                  (cell-merge-symbol (buffer-ref buffer x y) symbol strategy)
                                  (block-border-style block)))))))
      (draw +borders-left+ left left top-inset bottom-inset (border-set-vertical-left set))
      (draw +borders-top+ left-inset right-inset top top (border-set-horizontal-top set))
      (draw +borders-right+ right right top-inset bottom-inset (border-set-vertical-right set))
      (draw +borders-bottom+ left-inset right-inset bottom bottom
            (border-set-horizontal-bottom set)))))

(defun render-block-corners (block area buffer)
  "Draw the corners of the borders of BLOCK."
  (let* ((borders (block-borders block))
         (strategy (block-merge-borders block))
         (set (block-border-set block))
         (right (sat- (rect-right area) 1))
         (bottom (sat- (rect-bottom area) 1)))
    (loop for (sides x y symbol)
            in (list (list (logior +borders-right+ +borders-bottom+) right bottom
                           (border-set-bottom-right set))
                     (list (logior +borders-right+ +borders-top+) right (rect-top area)
                           (border-set-top-right set))
                     (list (logior +borders-left+ +borders-bottom+) (rect-left area) bottom
                           (border-set-bottom-left set))
                     (list (logior +borders-left+ +borders-top+) (rect-left area) (rect-top area)
                           (border-set-top-left set)))
          when (borders-contains-p borders sides)
            do (cell-set-style (cell-merge-symbol (buffer-ref buffer x y) symbol strategy)
                               (block-border-style block)))))

(defun block-filtered-titles (block position alignment)
  "The lines of the titles of BLOCK that go at POSITION and are aligned as ALIGNMENT says."
  (loop for (title-position . line) in (block-titles block)
        when (and (eq (or title-position (block-titles-position block)) position)
                  (eq (or (line-alignment line) (block-titles-alignment block)) alignment))
          collect line))

(defun title-line-width (line)
  (min +u16-max+ (line-width line)))

(defun block-titles-area (block area position)
  "The one-row area of the titles at POSITION: the top or bottom row of AREA, without the
columns of the left and right borders."
  (let ((left-border (if (borders-contains-p (block-borders block) +borders-left+) 1 0))
        (right-border (if (borders-contains-p (block-borders block) +borders-right+) 1 0)))
    (%rect (sat+ (rect-left area) left-border)
           (ecase position
             (:top (rect-top area))
             (:bottom (sat- (rect-bottom area) 1)))
           (sat- (sat- (rect-width area) left-border) right-border)
           1)))

(defun render-block-titles (block area buffer)
  (render-block-title-position block :top area buffer)
  (render-block-title-position block :bottom area buffer))

(defun render-block-title-position (block position area buffer)
  ;; the order of these calls decides which title wins when they overlap
  (render-block-left-titles block position area buffer)
  (render-block-center-titles block position area buffer)
  (render-block-right-titles block position area buffer))

(defun render-block-left-titles (block position area buffer)
  (let ((titles (block-filtered-titles block position :left))
        (titles-area (block-titles-area block area position)))
    (dolist (title titles)
      (when (rect-empty-p titles-area)
        (return))
      (let* ((title-width (title-line-width title))
             (title-area (%rect (rect-x titles-area) (rect-y titles-area)
                                (min title-width (rect-width titles-area))
                                (rect-height titles-area)))
             (advance (sat+ title-width 1)))
        (buffer-set-style buffer title-area (block-titles-style block))
        (render title title-area buffer)
        ;; move the area of the titles to the right and make it narrower
        (setf titles-area (%rect (sat+ (rect-x titles-area) advance) (rect-y titles-area)
                                 (sat- (rect-width titles-area) advance)
                                 (rect-height titles-area)))))))

(defun render-block-right-titles (block position area buffer)
  (let ((titles (block-filtered-titles block position :right))
        (titles-area (block-titles-area block area position)))
    ;; the titles are drawn from the last one, so that they are aligned to the right
    (dolist (title (reverse titles))
      (when (rect-empty-p titles-area)
        (return))
      (let* ((title-width (title-line-width title))
             (title-area (%rect (max (sat- (rect-right titles-area) title-width)
                                     (rect-left titles-area))
                                (rect-y titles-area)
                                (min title-width (rect-width titles-area))
                                (rect-height titles-area))))
        (buffer-set-style buffer title-area (block-titles-style block))
        (render title title-area buffer)
        ;; make the area of the titles narrower on its right, with a space between titles
        (setf titles-area (%rect (rect-x titles-area) (rect-y titles-area)
                                 (sat- (sat- (rect-width titles-area) title-width) 1)
                                 (rect-height titles-area)))))))

(defun render-block-center-titles (block position area buffer)
  (let* ((area (block-titles-area block area position))
         (titles (block-filtered-titles block position :center))
         ;; the titles have a space after each one, except the last
         (total-width (sat- (reduce #'sat+ titles :key (lambda (title)
                                                         (sat+ (title-line-width title) 1))
                                                  :initial-value 0)
                            1)))
    (if (<= total-width (rect-width area))
        (render-centered-titles-without-truncation block titles total-width area buffer)
        (render-centered-titles-with-truncation block titles total-width area buffer))))

(defun render-centered-titles-without-truncation (block titles total-width area buffer)
  "Draw the centered TITLES, which fit in AREA, in the middle of it."
  (let ((x (sat+ (rect-left area) (floor (sat- (rect-width area) total-width) 2)))
        (width (rect-width area)))
    (dolist (title titles)
      (let* ((title-width (title-line-width title))
             (title-area (%rect x (rect-y area) title-width (rect-height area)))
             (advance (sat+ title-width 1)))
        (buffer-set-style buffer title-area (block-titles-style block))
        (render title title-area buffer)
        ;; move to the right, leaving a column between titles
        (setf x (sat+ x advance)
              width (sat- width advance))))))

(defun render-centered-titles-with-truncation (block titles total-width area buffer)
  "Draw the centered TITLES, which do not fit in AREA: the left side is cut by an offset, and
the right side by the width of the area."
  (let ((offset (floor (sat- total-width (rect-width area)) 2))
        (x (rect-x area))
        (width (rect-width area)))
    (dolist (title titles)
      (when (zerop width)
        (return))
      (let* ((title-width (sat- (min width (title-line-width title)) offset))
             (title-area (%rect x (rect-y area) title-width (rect-height area)))
             (advance (sat+ title-width 1)))
        (buffer-set-style buffer title-area (block-titles-style block))
        (cond ((plusp offset)
               ;; cut the left side of the title to make it fit
               (render (right-aligned title) title-area buffer)
               (setf offset (sat- (sat- offset title-width) 1)))
              (t
               ;; cut the right side of the title, if needed
               (render (left-aligned title) title-area buffer)))
        ;; leave a column between titles
        (setf x (sat+ x advance)
              width (sat- width advance))))))
