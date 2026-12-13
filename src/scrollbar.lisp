;;;; src/scrollbar.lisp
;;;;
;;;; The scrollbar widget: a track with a thumb that shows where the visible part of some content
;;;; is, with optional arrows at both ends. Port of ratatui-widgets/src/scrollbar.rs.
;;;;
;;;; The scrollbar is drawn along one side of an area (usually the area of the widget that
;;;; scrolls, and over its border if it has one). It is immutable (SCROLLBAR-WITH returns a changed
;;;; copy); the length of the content and the position in it are in a SCROLLBAR-STATE.

(in-package #:tuilisp)

(deftype scrollbar-orientation ()
  "The side of the area where a scrollbar is drawn: :VERTICAL-RIGHT (the default), :VERTICAL-LEFT,
:HORIZONTAL-BOTTOM or :HORIZONTAL-TOP. Ratatui's ScrollbarOrientation."
  '(member :vertical-right :vertical-left :horizontal-bottom :horizontal-top))

(deftype scroll-direction ()
  "The direction of a scroll: :FORWARD or :BACKWARD. Ratatui's ScrollDirection."
  '(member :forward :backward))

(defparameter *scrollbar-orientation-names*
  '((:vertical-right . "VerticalRight") (:vertical-left . "VerticalLeft")
    (:horizontal-bottom . "HorizontalBottom") (:horizontal-top . "HorizontalTop"))
  "The names of the scrollbar orientations as Rust's strum prints and parses them.")

(defparameter *scroll-direction-names*
  '((:forward . "Forward") (:backward . "Backward"))
  "The names of the scroll directions as Rust's strum prints and parses them.")

(defun scrollbar-orientation-string (orientation)
  "The name of ORIENTATION as Ratatui's Display shows it: \"VerticalRight\"..."
  (check-type orientation scrollbar-orientation)
  (cdr (assoc orientation *scrollbar-orientation-names*)))

(defun parse-scrollbar-orientation (string)
  "The orientation named STRING (as SCROLLBAR-ORIENTATION-STRING prints it), or NIL if there is
none."
  (car (rassoc string *scrollbar-orientation-names* :test #'string=)))

(defun scroll-direction-string (direction)
  "The name of DIRECTION as Ratatui's Display shows it: \"Forward\" or \"Backward\"."
  (check-type direction scroll-direction)
  (cdr (assoc direction *scroll-direction-names*)))

(defun parse-scroll-direction (string)
  "The scroll direction named STRING (as SCROLL-DIRECTION-STRING prints it), or NIL if there is
none."
  (car (rassoc string *scroll-direction-names* :test #'string=)))

(defun scrollbar-orientation-vertical-p (orientation)
  "True if ORIENTATION is :VERTICAL-RIGHT or :VERTICAL-LEFT. Ratatui's is_vertical."
  (and (member orientation '(:vertical-right :vertical-left)) t))

(defun scrollbar-orientation-horizontal-p (orientation)
  "True if ORIENTATION is :HORIZONTAL-BOTTOM or :HORIZONTAL-TOP. Ratatui's is_horizontal."
  (and (member orientation '(:horizontal-bottom :horizontal-top)) t))

;;; State

(defstruct (scrollbar-state (:constructor %make-scrollbar-state (content-length position
                                                                 viewport-content-length))
                            (:copier copy-scrollbar-state)
                            (:predicate scrollbar-state-p))
  "The length of the content that a scrollbar stands for, the position in it, and the length of
the part that is visible (0 to use the length of the area). Ratatui's ScrollbarState. Its slots
can be changed with SETF."
  (content-length 0 :type usize)
  (position 0 :type usize)
  (viewport-content-length 0 :type usize))

(defun make-scrollbar-state (content-length &key (position 0) (viewport-content-length 0))
  "A scrollbar state for content CONTENT-LENGTH long (in lines or columns, as the content is),
at POSITION. VIEWPORT-CONTENT-LENGTH is the length of the part that is visible, and the default
of 0 means the length of the area where the scrollbar is rendered. Ratatui's ScrollbarState::new
with its builder methods."
  (check-type content-length usize)
  (check-type position usize)
  (check-type viewport-content-length usize)
  (%make-scrollbar-state content-length position viewport-content-length))

(defmethod print-object ((state scrollbar-state) stream)
  (with-debug-output (state stream)
    (format stream "content-length=~D position=~D viewport-content-length=~D"
            (scrollbar-state-content-length state) (scrollbar-state-position state)
            (scrollbar-state-viewport-content-length state))))

(defun scrollbar-state-prev (state)
  "Move the position one step back, if it is not at the start. Returns STATE. Ratatui's
ScrollbarState::prev."
  (setf (scrollbar-state-position state) (max 0 (1- (scrollbar-state-position state))))
  state)

(defun scrollbar-state-next (state)
  "Move the position one step forward, if it is not at the end. Returns STATE. Ratatui's
ScrollbarState::next."
  (setf (scrollbar-state-position state)
        (min (1+ (scrollbar-state-position state))
             (max 0 (1- (scrollbar-state-content-length state)))))
  state)

(defun scrollbar-state-first (state)
  "Move the position to the start. Returns STATE. Ratatui's ScrollbarState::first."
  (setf (scrollbar-state-position state) 0)
  state)

(defun scrollbar-state-last (state)
  "Move the position to the end. Returns STATE. Ratatui's ScrollbarState::last."
  (setf (scrollbar-state-position state) (max 0 (1- (scrollbar-state-content-length state))))
  state)

(defun scrollbar-state-scroll (state direction)
  "Move the position one step in DIRECTION, :FORWARD or :BACKWARD. Returns STATE. Ratatui's
ScrollbarState::scroll."
  (check-type direction scroll-direction)
  (ecase direction
    (:forward (scrollbar-state-next state))
    (:backward (scrollbar-state-prev state))))

;;; The widget

(defstruct (scrollbar (:constructor %make-scrollbar (orientation thumb-symbol thumb-style
                                                     track-symbol track-style begin-symbol
                                                     begin-style end-symbol end-style))
                      (:copier nil)
                      (:predicate scrollbar-p))
  "A scrollbar: its orientation, and the symbols and styles of the thumb, the track and the
begin and end arrows. The symbols of the track and of the arrows are NIL when they are not drawn.
Ratatui's Scrollbar."
  (orientation :vertical-right :type scrollbar-orientation :read-only t)
  (thumb-symbol "" :type string :read-only t)
  (thumb-style (style) :type style :read-only t)
  (track-symbol nil :type (or null string) :read-only t)
  (track-style (style) :type style :read-only t)
  (begin-symbol nil :type (or null string) :read-only t)
  (begin-style (style) :type style :read-only t)
  (end-symbol nil :type (or null string) :read-only t)
  (end-style (style) :type style :read-only t))

(defun default-scrollbar-set (orientation)
  "The symbols a scrollbar of ORIENTATION has unless it is given others."
  (if (scrollbar-orientation-vertical-p orientation)
      +scrollbar-double-vertical+
      +scrollbar-double-horizontal+))

(defun make-scrollbar (&optional (orientation :vertical-right)
                       &key (symbols (default-scrollbar-set orientation))
                         (thumb-symbol (scrollbar-set-thumb symbols))
                         (track-symbol (scrollbar-set-track symbols))
                         (begin-symbol (scrollbar-set-begin symbols))
                         (end-symbol (scrollbar-set-end symbols))
                         style thumb-style track-style begin-style end-style)
  "A scrollbar on the side of an area that ORIENTATION says. SYMBOLS is a scrollbar set (see
+SCROLLBAR-DOUBLE-VERTICAL+ and the other sets), which has the double line symbols by default;
THUMB-SYMBOL, TRACK-SYMBOL, BEGIN-SYMBOL and END-SYMBOL replace one of its symbols, and NIL for
the last three means that it is not drawn (there is no arrow, or the content under the track
shows). STYLE is a style designator for all the parts, and THUMB-STYLE, TRACK-STYLE, BEGIN-STYLE
and END-STYLE for one of them. Ratatui's Scrollbar::new with its builder methods."
  (check-type orientation scrollbar-orientation)
  (check-type symbols scrollbar-set)
  (check-type thumb-symbol string)
  (check-type track-symbol (or null string))
  (check-type begin-symbol (or null string))
  (check-type end-symbol (or null string))
  (let ((style (ensure-style style)))
    (flet ((part-style (part) (if part (ensure-style part) style)))
      (%make-scrollbar orientation thumb-symbol (part-style thumb-style) track-symbol
                       (part-style track-style) begin-symbol (part-style begin-style)
                       end-symbol (part-style end-style)))))

(defun scrollbar-with (scrollbar &key (orientation nil orientation-p) (symbols nil symbols-p)
                                   (thumb-symbol nil thumb-symbol-p)
                                   (track-symbol nil track-symbol-p)
                                   (begin-symbol nil begin-symbol-p)
                                   (end-symbol nil end-symbol-p) (style nil style-p)
                                   (thumb-style nil thumb-style-p) (track-style nil track-style-p)
                                   (begin-style nil begin-style-p) (end-style nil end-style-p))
  "SCROLLBAR with some of its parts replaced. The keywords are those of MAKE-SCROLLBAR, and a
part that is not given stays as it is (give NIL as a symbol to remove the track or an arrow).
They work as Ratatui's builder methods do, one after the other: a new ORIENTATION puts the double
symbols of that orientation in the thumb and in the track and arrows that the scrollbar has;
SYMBOLS does the same with a scrollbar set; then come the single symbols. STYLE sets the four
styles, and then the individual styles are set."
  (let ((orientation (if orientation-p orientation (scrollbar-orientation scrollbar)))
        (thumb (scrollbar-thumb-symbol scrollbar))
        (track (scrollbar-track-symbol scrollbar))
        (begin (scrollbar-begin-symbol scrollbar))
        (end (scrollbar-end-symbol scrollbar))
        (thumb-st (scrollbar-thumb-style scrollbar))
        (track-st (scrollbar-track-style scrollbar))
        (begin-st (scrollbar-begin-style scrollbar))
        (end-st (scrollbar-end-style scrollbar)))
    (check-type orientation scrollbar-orientation)
    (flet ((put-symbols (set)
             (setf thumb (scrollbar-set-thumb set))
             (when track (setf track (scrollbar-set-track set)))
             (when begin (setf begin (scrollbar-set-begin set)))
             (when end (setf end (scrollbar-set-end set)))))
      (when orientation-p
        (put-symbols (default-scrollbar-set orientation)))
      (when symbols-p
        (check-type symbols scrollbar-set)
        (put-symbols symbols)))
    (when thumb-symbol-p (setf thumb thumb-symbol))
    (when track-symbol-p (setf track track-symbol))
    (when begin-symbol-p (setf begin begin-symbol))
    (when end-symbol-p (setf end end-symbol))
    (when style-p
      (setf thumb-st (ensure-style style) track-st thumb-st begin-st thumb-st end-st thumb-st))
    (when thumb-style-p (setf thumb-st (ensure-style thumb-style)))
    (when track-style-p (setf track-st (ensure-style track-style)))
    (when begin-style-p (setf begin-st (ensure-style begin-style)))
    (when end-style-p (setf end-st (ensure-style end-style)))
    (check-type thumb string)
    (check-type track (or null string))
    (check-type begin (or null string))
    (check-type end (or null string))
    (%make-scrollbar orientation thumb thumb-st track track-st begin begin-st end end-st)))

(defmethod style-of ((scrollbar scrollbar)) (scrollbar-track-style scrollbar))

(defmethod restyle ((scrollbar scrollbar) style)
  (scrollbar-with scrollbar :style style))

(defmethod print-object ((scrollbar scrollbar) stream)
  (with-debug-output (scrollbar stream)
    (format stream "~A" (scrollbar-orientation-string (scrollbar-orientation scrollbar)))))

;;; Rendering

(defun scrollbar-track-length-excluding-arrow-heads (scrollbar area)
  "The number of cells of the track of SCROLLBAR in AREA: the length of the area minus the arrows.
Ratatui's Scrollbar::track_length_excluding_arrow_heads."
  (let ((arrows (sat+ (if (scrollbar-begin-symbol scrollbar)
                          (string-cell-width (scrollbar-begin-symbol scrollbar))
                          0)
                      (if (scrollbar-end-symbol scrollbar)
                          (string-cell-width (scrollbar-end-symbol scrollbar))
                          0))))
    (sat- (if (scrollbar-orientation-vertical-p (scrollbar-orientation scrollbar))
              (rect-height area)
              (rect-width area))
          arrows)))

(defun scrollbar-viewport-length (scrollbar state area)
  "The length of the visible part of the content: the one of STATE, or the length of AREA."
  (cond ((/= 0 (scrollbar-state-viewport-content-length state))
         (scrollbar-state-viewport-content-length state))
        ((scrollbar-orientation-vertical-p (scrollbar-orientation scrollbar))
         (rect-height area))
        (t (rect-width area))))

(defun rounding-divide (numerator denominator)
  "NUMERATOR over DENOMINATOR rounded to the nearest integer, halves up."
  (floor (+ numerator (floor denominator 2)) denominator))

(defun scrollbar-part-lengths (scrollbar area state)
  "The lengths of the three parts of the track of SCROLLBAR in AREA: the track before the thumb,
the thumb, and the track after it, as three values. Ratatui's Scrollbar::part_lengths."
  (let ((track-length (scrollbar-track-length-excluding-arrow-heads scrollbar area)))
    (if (zerop track-length)
        (values 0 0 0)
        (let* ((viewport-length (scrollbar-viewport-length scrollbar state area))
               (max-position (max 0 (1- (scrollbar-state-content-length state))))
               (start-position (max 0 (min (scrollbar-state-position state) max-position)))
               (max-viewport-position (+ max-position viewport-length)))
          (if (zerop max-viewport-position)
              (values 0 track-length 0)
              (let* ((thumb-length (max 1 (min track-length
                                               (rounding-divide (* viewport-length track-length)
                                                                max-viewport-position))))
                     ;; the thumb always fits in the track (Ratatui issue 2582)
                     (thumb-start (max 0 (min (- track-length thumb-length)
                                              (rounding-divide (* start-position track-length)
                                                               max-viewport-position)))))
                (values thumb-start thumb-length
                        (max 0 (- track-length (+ thumb-start thumb-length))))))))))

(defun scrollbar-area (scrollbar area)
  "The row or column of AREA where SCROLLBAR is drawn, or NIL if AREA is empty on that
direction. Ratatui's Scrollbar::scrollbar_area."
  (ecase (scrollbar-orientation scrollbar)
    (:vertical-left (and (plusp (rect-width area))
                         (rect (rect-left area) (rect-top area) 1 (rect-height area))))
    (:vertical-right (and (plusp (rect-width area))
                          (rect (1- (rect-right area)) (rect-top area) 1 (rect-height area))))
    (:horizontal-top (and (plusp (rect-height area))
                          (rect (rect-left area) (rect-top area) (rect-width area) 1)))
    (:horizontal-bottom (and (plusp (rect-height area))
                             (rect (rect-left area) (1- (rect-bottom area)) (rect-width area) 1)))))

(defmethod render-stateful ((scrollbar scrollbar) area buffer (state scrollbar-state))
  (unless (or (zerop (scrollbar-state-content-length state))
              (zerop (scrollbar-track-length-excluding-arrow-heads scrollbar area)))
    (let ((bar-area (scrollbar-area scrollbar area)))
      (when bar-area
        (multiple-value-bind (track-start-length thumb-length track-end-length)
            (scrollbar-part-lengths scrollbar bar-area state)
          (let ((vertical (scrollbar-orientation-vertical-p (scrollbar-orientation scrollbar)))
                (buffer-area (buffer-area buffer))
                (index 0)
                (limit (if (scrollbar-orientation-vertical-p (scrollbar-orientation scrollbar))
                           (rect-height bar-area)
                           (rect-width bar-area))))
            (flet ((put (symbol style)
                     ;; a NIL symbol leaves the cell as it is
                     (when (< index limit)
                       (let ((x (if vertical (rect-x bar-area) (+ (rect-x bar-area) index)))
                             (y (if vertical (+ (rect-y bar-area) index) (rect-y bar-area))))
                         (when (and symbol (rect-contains-p buffer-area (pos x y)))
                           (buffer-set-string buffer x y symbol style)))
                       (incf index))))
              (when (scrollbar-begin-symbol scrollbar)
                (put (scrollbar-begin-symbol scrollbar) (scrollbar-begin-style scrollbar)))
              (dotimes (i track-start-length)
                (put (scrollbar-track-symbol scrollbar) (scrollbar-track-style scrollbar)))
              (dotimes (i thumb-length)
                (put (scrollbar-thumb-symbol scrollbar) (scrollbar-thumb-style scrollbar)))
              (dotimes (i track-end-length)
                (put (scrollbar-track-symbol scrollbar) (scrollbar-track-style scrollbar)))
              (when (scrollbar-end-symbol scrollbar)
                (put (scrollbar-end-symbol scrollbar) (scrollbar-end-style scrollbar)))))))))
  nil)
