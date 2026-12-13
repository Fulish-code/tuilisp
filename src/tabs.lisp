;;;; src/tabs.lisp
;;;;
;;;; The tabs widget: a row of titles, one of which can be selected.
;;;; Port of ratatui-widgets/src/tabs.rs.
;;;;
;;;; Tabs are immutable: TABS-WITH returns a changed copy. The selected tab is part of the
;;;; widget, as in Ratatui (there is no state): the application keeps the index and builds the
;;;; tabs with it.

(in-package #:tuilisp)

(defstruct (tabs (:constructor %make-tabs (block titles selected style highlight-style divider
                                           padding-left padding-right))
                 (:copier nil)
                 (:predicate tabs-p))
  "A row of tab titles (lines), the index of the selected tab or NIL, the styles of the row and
of the selected tab, the divider between the tabs and the padding around each title. Ratatui's
Tabs."
  (block nil :read-only t)
  (titles '() :type list :read-only t)
  (selected nil :type (or null usize) :read-only t)
  (style (style) :type style :read-only t)
  (highlight-style (style :add-modifier :reversed) :type style :read-only t)
  (divider (span (ustring #x2502)) :type span :read-only t)
  (padding-left (line " ") :type line :read-only t)
  (padding-right (line " ") :type line :read-only t))

(defun make-tabs (titles &key block (selected nil selected-p) style
                           (highlight-style (style :add-modifier :reversed))
                           (divider (span (ustring #x2502))) (padding-left " ") (padding-right " "))
  "Tabs with TITLES, a list of line designators (see ENSURE-LINE). BLOCK is a block that goes
around them and STYLE a style designator for the whole area. SELECTED is the index of the
selected tab, or NIL for none; by default it is the first tab, if there is one. The selected
tab gets HIGHLIGHT-STYLE (reversed by default), DIVIDER (a span designator) goes between the
tabs and each title has PADDING-LEFT and PADDING-RIGHT (line designators) around it. Ratatui's
Tabs::new with its builder methods."
  (check-type selected (or null usize))
  (check-type block (or null block-widget))
  (let ((titles (mapcar #'ensure-line titles)))
    (%make-tabs block titles
                (if selected-p selected (and titles 0))
                (ensure-style style) (ensure-style highlight-style) (ensure-span divider)
                (ensure-line padding-left) (ensure-line padding-right))))

(defun tabs-with (tabs &key (titles nil titles-p) (block (tabs-block tabs))
                         (selected nil selected-p) (style (tabs-style tabs))
                         (highlight-style (tabs-highlight-style tabs))
                         (divider (tabs-divider tabs))
                         (padding-left (tabs-padding-left tabs))
                         (padding-right (tabs-padding-right tabs)))
  "TABS with some of its parts replaced. The keywords are those of MAKE-TABS, and a part that is
not given stays as it is (give NIL to remove the block or to select no tab). New TITLES keep the
selected tab if there is still one, limit it to the last tab if there is not, and select the
first tab if none was selected (as Ratatui's Tabs::titles); a SELECTED that is given then
replaces it, even if it is out of the titles."
  (let* ((new-titles (if titles-p (mapcar #'ensure-line titles) (tabs-titles tabs)))
         (new-selected (cond (selected-p selected)
                             ((not titles-p) (tabs-selected tabs))
                             ((null new-titles) nil)
                             (t (min (or (tabs-selected tabs) 0) (1- (length new-titles)))))))
    (check-type new-selected (or null usize))
    (check-type block (or null block-widget))
    (%make-tabs block new-titles new-selected (ensure-style style) (ensure-style highlight-style)
                (ensure-span divider) (ensure-line padding-left) (ensure-line padding-right))))

(defun tabs-width (tabs)
  "The width in columns that TABS takes without a block: the titles, the padding around each of
them and the dividers between them. Ratatui's UnicodeWidthStr::width for Tabs."
  (let ((count (length (tabs-titles tabs))))
    (+ (reduce #'+ (tabs-titles tabs) :key #'line-width)
       (* (max 0 (1- count)) (span-width (tabs-divider tabs)))
       (* count (line-width (tabs-padding-left tabs)))
       (* count (line-width (tabs-padding-right tabs))))))

(defmethod style-of ((tabs tabs)) (tabs-style tabs))

(defmethod restyle ((tabs tabs) style)
  (tabs-with tabs :style style))

(defmethod print-object ((tabs tabs) stream)
  (with-debug-output (tabs stream)
    (format stream "~D titles, selected ~S" (length (tabs-titles tabs)) (tabs-selected tabs))))

(defmethod render ((tabs tabs) area buffer)
  (buffer-set-style buffer area (tabs-style tabs))
  (render (tabs-block tabs) area buffer)
  (render-tabs tabs (block-inner (tabs-block tabs) area) buffer)
  nil)

(defun render-tabs (tabs tabs-area buffer)
  "Draw the titles of TABS on the first row of TABS-AREA."
  (unless (rect-empty-p tabs-area)
    (let ((x (rect-left tabs-area))
          (y (rect-top tabs-area))
          (title-count (length (tabs-titles tabs))))
      (flet ((remaining () (sat- (rect-right tabs-area) x)))
        (loop for title in (tabs-titles tabs)
              for i from 0
              for last-title = (= i (1- title-count))
              do (when (zerop (remaining))
                   (return))
                 ;; left padding
                 (setf x (buffer-set-line buffer x y (tabs-padding-left tabs) (remaining)))
                 (when (zerop (remaining))
                   (return))
                 ;; title
                 (let ((end (buffer-set-line buffer x y title (remaining))))
                   (when (eql i (tabs-selected tabs))
                     (buffer-set-style buffer (rect x y (sat- end x) 1) (tabs-highlight-style tabs)))
                   (setf x end))
                 (when (zerop (remaining))
                   (return))
                 ;; right padding
                 (setf x (buffer-set-line buffer x y (tabs-padding-right tabs) (remaining)))
                 (when (or (zerop (remaining)) last-title)
                   (return))
                 (setf x (buffer-set-span buffer x y (tabs-divider tabs) (remaining))))))))
