;;;; src/sparkline.lisp
;;;;
;;;; The sparkline widget: a small chart of bars made of block characters, one column for each
;;;; value. Port of ratatui-widgets/src/sparkline.rs.
;;;;
;;;; The data is a list or vector whose elements are non-negative integers (at most 64 bits), NIL
;;;; for a value that is absent, or SPARKLINE-BARs, which also have a style of their own. The data
;;;; is not copied if it is a simple vector. Without a MAX the sparkline looks at all the values to
;;;; find the largest, so give one when there are many; only as many values as the area is wide
;;;; are drawn.

(in-package #:tuilisp)

(deftype render-direction ()
  "The direction in which a sparkline draws its values: :LEFT-TO-RIGHT (the default) or
:RIGHT-TO-LEFT. Ratatui's RenderDirection."
  '(member :left-to-right :right-to-left))

(defparameter *render-direction-names*
  '((:left-to-right . "LeftToRight") (:right-to-left . "RightToLeft"))
  "The names of the render directions as Rust's strum prints and parses them.")

(defun render-direction-string (direction)
  "The name of DIRECTION as Ratatui's Display shows it: \"LeftToRight\" or \"RightToLeft\"."
  (check-type direction render-direction)
  (cdr (assoc direction *render-direction-names*)))

(defun parse-render-direction (string)
  "The render direction named STRING (as RENDER-DIRECTION-STRING prints it), or NIL if there is
none."
  (car (rassoc string *render-direction-names* :test #'string=)))

(deftype u64 ()
  "An unsigned 64-bit integer."
  '(unsigned-byte 64))

;;; Bars

(defstruct (sparkline-bar (:constructor %make-sparkline-bar (value style))
                          (:copier nil)
                          (:predicate sparkline-bar-p))
  "A value of a sparkline (NIL if it is absent) and the style of its bar, or NIL to use the
style of the sparkline. Ratatui's SparklineBar."
  (value nil :type (or null u64) :read-only t)
  (style nil :type (or null style) :read-only t))

(defun make-sparkline-bar (value &key style)
  "A bar for VALUE, an integer or NIL for an absent value, with STYLE, a style designator or NIL
for the style of the sparkline. Ratatui's SparklineBar::from with its style method."
  (check-type value (or null u64))
  (%make-sparkline-bar value (and style (ensure-style style))))

(defun ensure-sparkline-bar (designator)
  "Turn a data designator into a sparkline bar: a bar, an integer or NIL."
  (if (sparkline-bar-p designator) designator (make-sparkline-bar designator)))

(defmethod print-object ((bar sparkline-bar) stream)
  (with-debug-output (bar stream)
    (format stream "~S" (sparkline-bar-value bar))))

;;; The widget

(defstruct (sparkline (:constructor %make-sparkline (block style absent-value-style
                                                     absent-value-symbol data max bar-set direction))
                      (:copier nil)
                      (:predicate sparkline-p))
  "A sparkline: the data (a simple vector), the largest value (or NIL to find it in the data), the
symbols of the bars, the direction, and the style and symbol of the values that are absent.
Ratatui's Sparkline."
  (block nil :read-only t)
  (style (style) :type style :read-only t)
  (absent-value-style (style) :type style :read-only t)
  (absent-value-symbol "" :type string :read-only t)
  (data #() :type simple-vector :read-only t)
  (max nil :type (or null u64) :read-only t)
  (bar-set +bar-nine-levels+ :type level-set :read-only t)
  (direction :left-to-right :type render-direction :read-only t))

(defun make-sparkline (&key block style absent-value-style (absent-value-symbol +shade-empty+)
                         data max (bar-set +bar-nine-levels+) (direction :left-to-right))
  "A sparkline of DATA, a list or vector of values (see the top of this file). BLOCK is a block
that goes around it and STYLE a style designator for the bars. MAX is the value that makes a full
bar; by default it is the largest value of DATA. The bars are made of the symbols of BAR-SET, a
level set (see +BAR-NINE-LEVELS+ and +BAR-THREE-LEVELS+), and drawn in DIRECTION. A value that is
absent (NIL) is drawn as ABSENT-VALUE-SYMBOL, a string, with ABSENT-VALUE-STYLE (a style
designator) over the whole height of the bar. Ratatui's Sparkline::default with its builder
methods."
  (check-type block (or null block-widget))
  (check-type absent-value-symbol string)
  (check-type max (or null u64))
  (check-type bar-set level-set)
  (check-type direction render-direction)
  (%make-sparkline block (ensure-style style) (ensure-style absent-value-style)
                   absent-value-symbol
                   (if (simple-vector-p data) data (coerce data 'simple-vector))
                   max bar-set direction))

(defun sparkline-with (sparkline &key (block (sparkline-block sparkline))
                                   (style (sparkline-style sparkline))
                                   (absent-value-style (sparkline-absent-value-style sparkline))
                                   (absent-value-symbol (sparkline-absent-value-symbol sparkline))
                                   (data (sparkline-data sparkline)) (max (sparkline-max sparkline))
                                   (bar-set (sparkline-bar-set sparkline))
                                   (direction (sparkline-direction sparkline)))
  "SPARKLINE with some of its parts replaced. The keywords are those of MAKE-SPARKLINE, and a
part that is not given stays as it is (give NIL as MAX to look for it in the data again)."
  (make-sparkline :block block :style style :absent-value-style absent-value-style
                  :absent-value-symbol absent-value-symbol :data data :max max :bar-set bar-set
                  :direction direction))

(defmethod style-of ((sparkline sparkline)) (sparkline-style sparkline))

(defmethod restyle ((sparkline sparkline) style)
  (sparkline-with sparkline :style style))

(defmethod print-object ((sparkline sparkline) stream)
  (with-debug-output (sparkline stream)
    (format stream "~D values" (length (sparkline-data sparkline)))))

;;; Rendering

(defun sparkline-symbol-for-height (sparkline height)
  "The symbol of the bar set of SPARKLINE for a cell filled up to HEIGHT eighths."
  (let ((set (sparkline-bar-set sparkline)))
    (case height
      (0 (level-set-empty set))
      (1 (level-set-one-eighth set))
      (2 (level-set-one-quarter set))
      (3 (level-set-three-eighths set))
      (4 (level-set-half set))
      (5 (level-set-five-eighths set))
      (6 (level-set-three-quarters set))
      (7 (level-set-seven-eighths set))
      (t (level-set-full set)))))

(defun sparkline-scale-height (value max max-height)
  "The height in eighths of a bar for VALUE when MAX makes a full bar of MAX-HEIGHT cells."
  (if (zerop max)
      0
      (let ((max-ticks (* max-height 8)))
        (min max-ticks (floor (* value max-ticks) max)))))

(defmethod render ((sparkline sparkline) area buffer)
  (render (sparkline-block sparkline) area buffer)
  (render-sparkline sparkline (block-inner (sparkline-block sparkline) area) buffer)
  nil)

(defun render-sparkline (sparkline spark-area buffer)
  "Draw the bars of SPARKLINE in SPARK-AREA."
  (unless (rect-empty-p spark-area)
    (let* ((data (sparkline-data sparkline))
           (max-height (or (sparkline-max sparkline)
                           (let ((largest nil))
                             (loop for item across data
                                   do (let ((value (sparkline-bar-value (ensure-sparkline-bar item))))
                                        (when (and value (or (null largest) (> value largest)))
                                          (setf largest value))))
                             (or largest 1))))
           (max-index (min (rect-width spark-area) (length data))))
      (dotimes (i max-index)
        (let* ((item (ensure-sparkline-bar (svref data i)))
               (x (if (eq (sparkline-direction sparkline) :left-to-right)
                      (+ (rect-left spark-area) i)
                      (- (rect-right spark-area) i 1)))
               (value (sparkline-bar-value item))
               ;; an absent value fills the whole height with the absent value symbol; any other
               ;; value has a symbol for the height that is left in each cell
               (height (if value
                           (sparkline-scale-height value max-height (rect-height spark-area))
                           (* (rect-height spark-area) 8)))
               (symbol (if value nil (sparkline-absent-value-symbol sparkline)))
               (style (patch-style (sparkline-style sparkline)
                                   (if value
                                       (or (sparkline-bar-style item) (style))
                                       (sparkline-absent-value-style sparkline)))))
          (loop for j from (1- (rect-height spark-area)) downto 0
                do (let ((cell (buffer-ref buffer x (+ (rect-top spark-area) j))))
                     (cell-set-style (cell-set-symbol cell (or symbol
                                                               (sparkline-symbol-for-height
                                                                sparkline height)))
                                     style)
                     (setf height (if (> height 8) (- height 8) 0)))))))))
