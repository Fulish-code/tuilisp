;;;; src/layout.lisp
;;;;
;;;; Constraints, flex modes and the layout solver that splits a rect into sub-rects.
;;;; Port of ratatui-core/src/layout/{constraint,flex,layout}.rs and the layout-dependent parts of
;;;; rect.rs. The linear problem is solved by the Cassowary port in cassowary.lisp.
;;;;
;;;; Constraints are lists headed by a keyword: (:MIN n), (:MAX n), (:LENGTH n), (:PERCENTAGE n),
;;;; (:RATIO numerator denominator) and (:FILL weight). Wherever a constraint is expected a bare
;;;; integer N also works and means (:LENGTH N). Flex is one of :LEGACY, :START (default), :END,
;;;; :CENTER, :SPACE-BETWEEN, :SPACE-EVENLY, :SPACE-AROUND. Spacing is an integer: positive for
;;;; space between segments, negative for overlap; (:SPACE n) and (:OVERLAP n) mean the same.

(in-package #:tuilisp)

;;; Constraints

(deftype u32 ()
  "An unsigned 32-bit integer."
  '(unsigned-byte 32))

(defun constraint-min (value)
  "At least VALUE cells."
  (check-type value u16)
  (list :min value))

(defun constraint-max (value)
  "At most VALUE cells."
  (check-type value u16)
  (list :max value))

(defun constraint-length (value)
  "Exactly VALUE cells."
  (check-type value u16)
  (list :length value))

(defun constraint-percentage (value)
  "VALUE percent of the area."
  (check-type value u16)
  (list :percentage value))

(defun constraint-ratio (numerator denominator)
  "NUMERATOR/DENOMINATOR of the area. A zero denominator counts as 1."
  (check-type numerator u32)
  (check-type denominator u32)
  (list :ratio numerator denominator))

(defun constraint-fill (&optional (weight 1))
  "A share of the remaining space, proportional to WEIGHT."
  (check-type weight u16)
  (list :fill weight))

(defun ensure-constraint (designator)
  "The constraint for DESIGNATOR: a constraint list, or an integer meaning (:LENGTH n)."
  (typecase designator
    (u16 (list :length designator))
    (cons (destructuring-bind (kind &rest args) designator
            (ecase kind
              (:min (constraint-min (first args)))
              (:max (constraint-max (first args)))
              (:length (constraint-length (first args)))
              (:percentage (constraint-percentage (first args)))
              (:ratio (constraint-ratio (first args) (second args)))
              (:fill (constraint-fill (first args))))))
    (t (error "~S is not a constraint." designator))))

(defun constraint-kind (constraint)
  "The keyword that tells what kind of constraint CONSTRAINT is."
  (first constraint))

(defun constraint-default ()
  "The constraint that a layout uses when none is given: Percentage(100)."
  (constraint-percentage 100))

(defun constraint-string (constraint)
  "CONSTRAINT as Ratatui prints it, such as Percentage(50) or Ratio(1, 2)."
  (let ((constraint (ensure-constraint constraint)))
    (ecase (constraint-kind constraint)
      (:min (format nil "Min(~D)" (second constraint)))
      (:max (format nil "Max(~D)" (second constraint)))
      (:length (format nil "Length(~D)" (second constraint)))
      (:percentage (format nil "Percentage(~D)" (second constraint)))
      (:ratio (format nil "Ratio(~D, ~D)" (second constraint) (third constraint)))
      (:fill (format nil "Fill(~D)" (second constraint))))))

(defun constraints-from-lengths (values)
  "Length constraints from a list of numbers."
  (mapcar #'constraint-length values))

(defun constraints-from-ratios (pairs)
  "Ratio constraints from a list of (numerator denominator) pairs."
  (mapcar (lambda (pair) (constraint-ratio (first pair) (second pair))) pairs))

(defun constraints-from-percentages (values)
  "Percentage constraints from a list of numbers."
  (mapcar #'constraint-percentage values))

(defun constraints-from-maxes (values)
  "Max constraints from a list of numbers."
  (mapcar #'constraint-max values))

(defun constraints-from-mins (values)
  "Min constraints from a list of numbers."
  (mapcar #'constraint-min values))

(defun constraints-from-fills (weights)
  "Fill constraints from a list of weights."
  (mapcar #'constraint-fill weights))

;;; Flex and spacing

(deftype flex ()
  "How a layout distributes the space that its constraints leave over: :LEGACY, :START, :END,
  :CENTER, :SPACE-BETWEEN, :SPACE-EVENLY or :SPACE-AROUND."
  '(member :legacy :start :end :center :space-between :space-evenly :space-around))

(defun ensure-spacing (designator)
  "The spacing for DESIGNATOR as (:SPACE n) or (:OVERLAP n). An integer means space if it is
not negative and overlap otherwise, clamped to the i16 range."
  (etypecase designator
    (integer (let ((n (max -32768 (min 32767 designator))))
               (if (< n 0)
                   (list :overlap (- n))
                   (list :space n))))
    (cons (destructuring-bind (kind n) designator
            (check-type n u16)
            (ecase kind
              (:space (list :space n))
              (:overlap (list :overlap n)))))))

;;; Layout

(defconstant +default-layout-cache-size+ 500
  "The number of layouts that the layout cache keeps by default.")

(defstruct (layout (:constructor %layout (direction constraints margin flex spacing))
                   (:copier nil)
                   (:predicate layout-p))
  "A description of how to split a rect: along DIRECTION, into one segment per constraint,
inside MARGIN, with FLEX deciding what to do with spare space and SPACING separating the
segments. Build one with LAYOUT, then use SPLIT or LAYOUT-AREAS. Compare with EQUALP."
  (direction :vertical :type direction :read-only t)
  (constraints nil :type list :read-only t)
  (margin (margin 0 0) :type margin :read-only t)
  (flex :start :type flex :read-only t)
  (spacing (list :space 0) :type list :read-only t))

(defmethod print-object ((l layout) stream)
  (with-debug-output (l stream)
    (format stream "~S ~S ~S ~S ~S"
            (layout-direction l) (layout-constraints l)
            (layout-margin l) (layout-flex l) (layout-spacing l))))

(defun ensure-margin (designator)
  (etypecase designator
    (margin designator)
    (u16 (margin designator designator))))

(defun layout (direction constraints &key (margin 0) horizontal-margin vertical-margin
                                          (flex :start) (spacing 0))
  "A layout that splits along DIRECTION (:HORIZONTAL or :VERTICAL) into one segment per item
of CONSTRAINTS. MARGIN is a number (both axes) or a MARGIN; HORIZONTAL-MARGIN and
VERTICAL-MARGIN override one axis. FLEX is a flex keyword and SPACING a spacing designator."
  (check-type direction direction)
  (check-type flex flex)
  (let ((margin (ensure-margin margin)))
    (%layout direction
             (mapcar #'ensure-constraint constraints)
             (margin (or horizontal-margin (margin-horizontal margin))
                     (or vertical-margin (margin-vertical margin)))
             flex
             (ensure-spacing spacing))))

(defun layout-vertical (constraints &rest keys &key margin horizontal-margin vertical-margin
                                                    flex spacing)
  "Like LAYOUT with direction :VERTICAL."
  (declare (ignore margin horizontal-margin vertical-margin flex spacing))
  (apply #'layout :vertical constraints keys))

(defun layout-horizontal (constraints &rest keys &key margin horizontal-margin vertical-margin
                                                      flex spacing)
  "Like LAYOUT with direction :HORIZONTAL."
  (declare (ignore margin horizontal-margin vertical-margin flex spacing))
  (apply #'layout :horizontal constraints keys))

(defun layout-default ()
  "The layout Ratatui calls Layout::default(): vertical, no constraints, no margin, flex :START."
  (layout :vertical '()))

(defun layout-with (layout &key (direction nil direction-p) (constraints nil constraints-p)
                                (margin nil margin-p) (horizontal-margin nil horizontal-p)
                                (vertical-margin nil vertical-p) (flex nil flex-p)
                                (spacing nil spacing-p))
  "A copy of LAYOUT with the given parts replaced."
  (let ((new-margin (if margin-p (ensure-margin margin) (layout-margin layout))))
    (when (or horizontal-p vertical-p)
      (setf new-margin (margin (if horizontal-p horizontal-margin (margin-horizontal new-margin))
                               (if vertical-p vertical-margin (margin-vertical new-margin)))))
    (when direction-p (check-type direction direction))
    (when flex-p (check-type flex flex))
    (%layout (if direction-p direction (layout-direction layout))
             (if constraints-p (mapcar #'ensure-constraint constraints) (layout-constraints layout))
             new-margin
             (if flex-p flex (layout-flex layout))
             (if spacing-p (ensure-spacing spacing) (layout-spacing layout)))))

;;; Strengths of the layout constraints, from highest to lowest priority

(defconstant +float-precision+ 100d0
  "Layout is solved in hundredths of a cell so that rounding can spread the leftovers.")

(defparameter *spacer-size-eq* (strength-div +strength-required+ 10d0))
(defparameter *max-size-le* (strength-mul +strength-strong+ 100d0))
(defparameter *min-size-ge* (strength-mul +strength-strong+ 100d0))
(defparameter *length-size-eq* (strength-mul +strength-strong+ 10d0))
(defparameter *percentage-size-eq* +strength-strong+)
(defparameter *ratio-size-eq* (strength-div +strength-strong+ 10d0))
(defparameter *min-size-eq* (strength-mul +strength-medium+ 10d0))
(defparameter *max-size-eq* (strength-mul +strength-medium+ 10d0))
(defparameter *fill-grow* +strength-medium+)
(defparameter *grow* (strength-div +strength-medium+ 10d0))
(defparameter *space-grow* (strength-mul +strength-weak+ 10d0))
(defparameter *all-segment-grow* +strength-weak+)

;;; Elements: a start and an end variable

(defstruct (layout-element (:constructor make-layout-element (start end)) (:copier nil))
  (start nil :type solver-variable :read-only t)
  (end nil :type solver-variable :read-only t))

(defun layout-element-size (element)
  (linear- (layout-element-end element) (layout-element-start element)))

(defun solver-cells (n)
  "N cells as a double in the units the solver works in."
  (* (float n 1d0) +float-precision+))

(defun layout-has-max-size (element size strength)
  (constrain (layout-element-size element) :le (solver-cells size) strength))

(defun layout-has-min-size (element size strength)
  (constrain (layout-element-size element) :ge (solver-cells size) strength))

(defun layout-has-int-size (element size strength)
  (constrain (layout-element-size element) :eq (solver-cells size) strength))

(defun layout-has-size (element size strength)
  "SIZE is a number, an expression or an element (meaning its size)."
  (constrain (layout-element-size element) :eq
             (if (layout-element-p size) (layout-element-size size) size)
             strength))

(defun layout-has-double-size (element size strength)
  (constrain (layout-element-size element) :eq (linear* (layout-element-size size) 2d0) strength))

(defun layout-is-empty (element)
  (constrain (layout-element-size element) :eq 0d0 (strength-sub +strength-required+ +strength-weak+)))

(defun ordered-pairs (list)
  "Every pair (a b) of items of LIST where a comes before b."
  (loop for (a . rest) on list
        nconc (loop for b in rest collect (list a b))))

(defun configure-area (solver area start end)
  (solver-add-constraint solver (constrain (layout-element-start area) :eq start))
  (solver-add-constraint solver (constrain (layout-element-end area) :eq end)))

(defun configure-variable-in-area-constraints (solver variables area)
  (dolist (variable variables)
    (solver-add-constraint solver (constrain variable :ge (layout-element-start area)))
    (solver-add-constraint solver (constrain variable :le (layout-element-end area)))))

(defun configure-variable-constraints (solver variables)
  (loop for (left right) on (rest variables) by #'cddr
        while right
        do (solver-add-constraint solver (constrain left :le right))))

(defun configure-constraints (solver area segments constraints flex)
  (loop for constraint in constraints
        for segment in segments
        do (ecase (constraint-kind constraint)
             (:max
              (let ((max (second constraint)))
                (solver-add-constraint solver (layout-has-max-size segment max *max-size-le*))
                (solver-add-constraint solver (layout-has-int-size segment max *max-size-eq*))))
             (:min
              (let ((min (second constraint)))
                ;; Rust casts the u16 to i16, so values above 32767 wrap around.
                (solver-add-constraint
                 solver (layout-has-min-size segment (if (> min 32767) (- min 65536) min) *min-size-ge*))
                (if (eq flex :legacy)
                    (solver-add-constraint solver (layout-has-int-size segment min *min-size-eq*))
                    (solver-add-constraint
                     solver (layout-has-size segment (layout-element-size area) *fill-grow*)))))
             (:length
              (solver-add-constraint
               solver (layout-has-int-size segment (second constraint) *length-size-eq*)))
             (:percentage
              (let ((size (linear/ (linear* (layout-element-size area) (second constraint)) 100d0)))
                (solver-add-constraint solver (layout-has-size segment size *percentage-size-eq*))))
             (:ratio
              ;; A zero denominator counts as 1.
              (let ((size (linear/ (linear* (layout-element-size area) (second constraint))
                                   (max (third constraint) 1))))
                (solver-add-constraint solver (layout-has-size segment size *ratio-size-eq*))))
             (:fill
              (solver-add-constraint solver (layout-has-size segment (layout-element-size area) *fill-grow*))))))

(defun configure-flex-constraints (solver area spacers flex spacing)
  (let* ((count (length spacers))
         (middle (if (>= count 2) (subseq spacers 1 (1- count)) '()))
         (first (first spacers))
         (last (car (last spacers)))
         (spacing-cells (solver-cells spacing)))
    (flet ((pin-middle ()
             (dolist (spacer middle)
               (solver-add-constraint solver (layout-has-size spacer spacing-cells *spacer-size-eq*))))
           (grow-spacers (spacers)
             (dolist (spacer spacers)
               (solver-add-constraint solver (layout-has-min-size spacer spacing *spacer-size-eq*))
               (solver-add-constraint solver (layout-has-size spacer (layout-element-size area) *space-grow*))))
           (equal-sizes (spacers)
             (loop for (left right) in (ordered-pairs spacers)
                   do (solver-add-constraint solver (layout-has-size left right *spacer-size-eq*)))))
      (ecase flex
        (:legacy
         (pin-middle)
         (when first
           (solver-add-constraint solver (layout-is-empty first))
           (solver-add-constraint solver (layout-is-empty last))))
        (:space-around
         (if (<= count 2)
             (progn (equal-sizes spacers)
                    (grow-spacers spacers))
             (let ((middle (subseq spacers 1 (1- count))))
               ;; Middle spacers are equal and twice as big as the first and the last.
               (equal-sizes middle)
               (solver-add-constraint
                solver (layout-has-double-size (first middle) first *spacer-size-eq*))
               (solver-add-constraint
                solver (layout-has-double-size (first middle) last *spacer-size-eq*))
               (grow-spacers spacers))))
        (:space-evenly
         (equal-sizes spacers)
         (grow-spacers spacers))
        (:space-between
         (equal-sizes middle)
         (grow-spacers middle)
         (when first
           (solver-add-constraint solver (layout-is-empty first))
           (solver-add-constraint solver (layout-is-empty last))))
        (:start
         (pin-middle)
         (when first
           (solver-add-constraint solver (layout-is-empty first))
           (solver-add-constraint solver (layout-has-size last (layout-element-size area) *grow*))))
        (:center
         (pin-middle)
         (when first
           (solver-add-constraint solver (layout-has-size first (layout-element-size area) *grow*))
           (solver-add-constraint solver (layout-has-size last (layout-element-size area) *grow*))
           (solver-add-constraint solver (layout-has-size first last *spacer-size-eq*))))
        (:end
         (pin-middle)
         (when first
           (solver-add-constraint solver (layout-is-empty last))
           (solver-add-constraint solver (layout-has-size first (layout-element-size area) *grow*))))))))

(defun configure-fill-constraints (solver segments constraints flex)
  (let ((flexible (loop for constraint in constraints
                        for segment in segments
                        when (or (eq (constraint-kind constraint) :fill)
                                 (and (not (eq flex :legacy))
                                      (eq (constraint-kind constraint) :min)))
                          collect (cons constraint segment))))
    (flet ((scaling-factor (constraint)
             (if (eq (constraint-kind constraint) :fill)
                 (max (float (second constraint) 1d0) 1d-6)
                 1d0)))
      (loop for ((left-constraint . left-segment) (right-constraint . right-segment))
              in (ordered-pairs flexible)
            do (let ((left-factor (scaling-factor left-constraint))
                     (right-factor (scaling-factor right-constraint)))
                 (solver-add-constraint
                  solver
                  (constrain (linear* (layout-element-size left-segment) right-factor)
                             :eq
                             (linear* (layout-element-size right-segment) left-factor)
                             *grow*)))))))

(defun rust-round (value)
  "Round the double VALUE to the nearest integer, halves away from zero, as f64::round does."
  (multiple-value-bind (whole fraction) (truncate value)
    (cond ((>= fraction 0.5d0) (1+ whole))
          ((<= fraction -0.5d0) (1- whole))
          (t whole))))

(defun changes-to-rects (changes elements area direction)
  (flet ((coordinate (variable)
           (let ((value (rust-round (/ (float (rust-round (gethash variable changes 0d0)) 1d0)
                                       +float-precision+))))
             (clamp-u16 value))))
    (loop for element in elements
          collect (let* ((start (coordinate (layout-element-start element)))
                         (end (coordinate (layout-element-end element)))
                         (size (sat- end start)))
                    (if (eq direction :horizontal)
                        (%rect start (rect-y area) size (rect-height area))
                        (%rect (rect-x area) start (rect-width area) size))))))

(defun solve-layout (layout area)
  "Solve LAYOUT for AREA without the cache. Returns the segments and the spacers."
  (let* ((solver (make-solver))
         (direction (layout-direction layout))
         (inner (rect-inner area (layout-margin layout)))
         (area-start (solver-cells (if (eq direction :horizontal) (rect-x inner) (rect-y inner))))
         (area-end (solver-cells (if (eq direction :horizontal) (rect-right inner) (rect-bottom inner))))
         (constraints (layout-constraints layout))
         (variables (loop repeat (+ (* 2 (length constraints)) 2)
                          collect (make-solver-variable)))
         (spacers (loop for (a b) on variables by #'cddr
                        collect (make-layout-element a b)))
         (segments (loop for (a b) on (rest variables) by #'cddr
                         while b
                         collect (make-layout-element a b)))
         (flex (layout-flex layout))
         (spacing (destructuring-bind (kind n) (layout-spacing layout)
                    ;; Rust converts the u16 to i16, which wraps above 32767.
                    (let ((n (if (> n 32767) (- n 65536) n)))
                      (if (eq kind :space) n (- n)))))
         (area-element (make-layout-element (first variables) (car (last variables)))))
    (configure-area solver area-element area-start area-end)
    (configure-variable-in-area-constraints solver variables area-element)
    (configure-variable-constraints solver variables)
    (configure-flex-constraints solver area-element spacers flex spacing)
    (configure-constraints solver area-element segments constraints flex)
    (configure-fill-constraints solver segments constraints flex)
    (unless (eq flex :legacy)
      (loop for (left right) on segments
            while right
            do (solver-add-constraint solver (layout-has-size left right *all-segment-grow*))))
    (let ((changes (make-hash-table :test 'eq)))
      (dolist (change (solver-fetch-changes solver))
        (setf (gethash (car change) changes) (cdr change)))
      (values (changes-to-rects changes segments inner direction)
              (changes-to-rects changes spacers inner direction)))))

;;; Cache of layout results: a least-recently-used cache of bounded size

(defstruct (lru-node (:copier nil))
  key value prev next)

(defstruct (lru (:constructor make-lru (capacity)) (:copier nil))
  (capacity 0 :type fixnum)
  (table (make-hash-table :test 'equal) :type hash-table)
  (newest nil)
  (oldest nil))

(defun lru-unlink (lru node)
  (if (lru-node-prev node)
      (setf (lru-node-next (lru-node-prev node)) (lru-node-next node))
      (setf (lru-newest lru) (lru-node-next node)))
  (if (lru-node-next node)
      (setf (lru-node-prev (lru-node-next node)) (lru-node-prev node))
      (setf (lru-oldest lru) (lru-node-prev node)))
  (setf (lru-node-prev node) nil
        (lru-node-next node) nil))

(defun lru-push-newest (lru node)
  (setf (lru-node-next node) (lru-newest lru))
  (if (lru-newest lru)
      (setf (lru-node-prev (lru-newest lru)) node)
      (setf (lru-oldest lru) node))
  (setf (lru-newest lru) node))

(defun lru-get (lru key)
  "The value stored for KEY, marking it as the most recently used. The second value is true if
KEY was found."
  (let ((node (gethash key (lru-table lru))))
    (if node
        (progn (lru-unlink lru node)
               (lru-push-newest lru node)
               (values (lru-node-value node) t))
        (values nil nil))))

(defun lru-evict (lru)
  (let ((node (lru-oldest lru)))
    (when node
      (lru-unlink lru node)
      (remhash (lru-node-key node) (lru-table lru)))))

(defun lru-put (lru key value)
  (when (> (lru-capacity lru) 0)
    (let ((node (gethash key (lru-table lru))))
      (if node
          (progn (setf (lru-node-value node) value)
                 (lru-unlink lru node)
                 (lru-push-newest lru node))
          (progn
            (loop while (>= (hash-table-count (lru-table lru)) (lru-capacity lru))
                  do (lru-evict lru))
            (let ((node (make-lru-node :key key :value value)))
              (setf (gethash key (lru-table lru)) node)
              (lru-push-newest lru node)))))
    value))

(defun lru-clear (lru)
  (clrhash (lru-table lru))
  (setf (lru-newest lru) nil
        (lru-oldest lru) nil))

(defun lru-resize (lru capacity)
  (setf (lru-capacity lru) capacity)
  (loop while (> (hash-table-count (lru-table lru)) capacity)
        do (lru-evict lru)))

(defvar *layout-cache* (make-lru +default-layout-cache-size+))

(defun layout-cache-size ()
  "The number of results the layout cache keeps. Zero means the cache is off."
  (lru-capacity *layout-cache*))

(defun (setf layout-cache-size) (size)
  "Resize the layout cache, dropping the least recently used results if it shrinks. Zero turns
the cache off."
  (check-type size (integer 0))
  (lru-resize *layout-cache* size)
  size)

(defun clear-layout-cache ()
  "Forget every cached layout result."
  (lru-clear *layout-cache*)
  nil)

(defun layout-cache-key (layout area)
  (let ((margin (layout-margin layout)))
    (list* (rect-x area) (rect-y area) (rect-width area) (rect-height area)
           (layout-direction layout) (margin-horizontal margin) (margin-vertical margin)
           (layout-flex layout) (layout-spacing layout)
           (layout-constraints layout))))

;;; Splitting

(defun split-with-spacers (layout area)
  "Split AREA as LAYOUT says. Returns two lists of rects: the segments, one per constraint,
and the spacers, one more than the segments, that sit before, between and after them."
  (if (zerop (layout-cache-size))
      (solve-layout layout area)
      (let ((key (layout-cache-key layout area)))
        (multiple-value-bind (cached found) (lru-get *layout-cache* key)
          (unless found
            (setf cached (multiple-value-list (solve-layout layout area)))
            (lru-put *layout-cache* key cached))
          (values (copy-list (first cached)) (copy-list (second cached)))))))

(defun split (layout area)
  "Split AREA as LAYOUT says. Returns the list of segments, one per constraint."
  (values (split-with-spacers layout area)))

(defun check-rect-count (rects count)
  (when (and count (/= count (length rects)))
    (error "invalid number of rects: expected ~D, found ~D" count (length rects)))
  rects)

(defun layout-areas (layout area &optional count)
  "Like SPLIT, meant for DESTRUCTURING-BIND. If COUNT is given and the layout does not have
that many segments, signals an error."
  (check-rect-count (split layout area) count))

(defun layout-spacers (layout area &optional count)
  "The spacers of splitting AREA with LAYOUT. If COUNT is given and it is not the number of
spacers, signals an error."
  (check-rect-count (nth-value 1 (split-with-spacers layout area)) count))

(defun layout-try-areas (layout area count)
  "Like LAYOUT-AREAS with COUNT, but returns NIL instead of signalling an error when the
layout does not have COUNT segments."
  (let ((areas (split layout area)))
    (and (= count (length areas)) areas)))

;;; Rect methods that use layouts

(defun rect-layout (rect layout &optional count)
  "Split RECT with LAYOUT. Returns the list of segments; if COUNT is given and the layout does
not have that many, signals an error. Plays the role of Rect::layout and Rect::layout_vec."
  (layout-areas layout rect count))

(defun rect-try-layout (rect layout count)
  "Like RECT-LAYOUT with COUNT, but returns NIL if the layout does not have COUNT segments."
  (layout-try-areas layout rect count))

(defun rect-centered-horizontally (rect constraint)
  "A rect inside RECT that is as wide as CONSTRAINT says, centered horizontally."
  (first (split (layout :horizontal (list constraint) :flex :center) rect)))

(defun rect-centered-vertically (rect constraint)
  "A rect inside RECT that is as high as CONSTRAINT says, centered vertically."
  (first (split (layout :vertical (list constraint) :flex :center) rect)))

(defun rect-centered (rect horizontal-constraint vertical-constraint)
  "A rect inside RECT centered in both directions, with the width and height the constraints
say."
  (rect-centered-vertically (rect-centered-horizontally rect horizontal-constraint)
                            vertical-constraint))
