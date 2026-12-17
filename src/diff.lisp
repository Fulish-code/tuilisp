;;;; src/diff.lisp
;;;;
;;;; The cells that change between two buffers.
;;;; Port of ratatui-core/src/buffer/diff.rs and Buffer::diff.

(in-package #:tuilisp)

(defparameter *modifiers-visible-on-blank*
  (modifier :reversed :underlined :slow-blink :rapid-blink :crossed-out)
  "Modifiers that can be seen on a blank cell.")

(declaim (inline cell-skipped-p))
(defun cell-skipped-p (cell)
  "True if CELL is never drawn: its diff option is :SKIP, or it has the older SKIP flag and no
other diff option."
  (let ((option (cell-diff-option cell)))
    (or (eq option :skip)
        (and (cell-skip cell) (eq option :none)))))

(defun cell-contains-vs16-p (cell)
  (find (code-char #xFE0F) (cell-symbol cell)))

(defun buffer-diff (prev next)
  "The cells of the buffer NEXT that must be drawn to turn the screen showing the buffer PREV
into NEXT, as a list of (X Y CELL) lists in drawing order. Both buffers must have the same
x, y and width; if their heights differ, the rows they share are compared. Ratatui's
Buffer::diff.

Buffers are expected to be well formed: no wide cell is followed by a cell with content. Cells
covered by a wide character are not listed, except when the terminal could be showing something
on them that has to be erased: when a wide character that had a background or a modifier visible
on blanks is replaced by narrower content, and for the second column of an emoji with a variation
selector when its symbol changes. Cells with the :SKIP diff option are never listed, those with
:ALWAYS-UPDATE always, and a forced width makes the cell cover that many columns."
  (let ((prev-area (buffer-area prev))
        (next-area (buffer-area next)))
    (unless (and (= (rect-x prev-area) (rect-x next-area))
                 (= (rect-y prev-area) (rect-y next-area))
                 (= (rect-width prev-area) (rect-width next-area)))
      (error "buffer areas must have the same x, y, and width: prev=~A, next=~A"
             prev-area next-area)))
  (let* ((prev-cells (buffer-content prev))
         (next-cells (buffer-content next))
         (area (buffer-area prev))
         (width (rect-width area))
         (len (min (length prev-cells) (length next-cells)))
         (pos 0)
         (changes '()))
    (declare (type simple-vector prev-cells next-cells)
             (type (integer 0 65535) width)
             (type fixnum len pos)
             (optimize (speed 1) (safety 1)))
    (flet ((emit (index)
             (declare (type fixnum index))
             (multiple-value-bind (row column) (floor index width)
               (push (list (+ column (rect-x area)) (+ row (rect-y area)) (svref next-cells index))
                     changes)))
           (trailing (index end force)
             ;; Emit the cells of NEXT from INDEX up to END that the main loop must not look at.
             ;; Returns where the main loop resumes.
             (declare (type fixnum index end))
             (loop while (< index end)
                   do (let* ((j index)
                             (cell (svref next-cells j)))
                        (incf index (max 1 (cell-width cell)))
                        (setf end (min len (max end index)))
                        (when (and (not (cell-skipped-p cell))
                                   (or force
                                       (not (symbols= (cell-symbol (svref prev-cells j))
                                                      (cell-symbol cell)))))
                          (multiple-value-bind (row column) (floor j width)
                            (push (list (+ column (rect-x area)) (+ row (rect-y area)) cell)
                                  changes)))))
             end))
      (loop while (< pos len)
            do (let* ((i pos)
                      (current (svref next-cells i))
                      (previous (svref prev-cells i))
                      (option (cell-diff-option current)))
                 (declare (type fixnum i) (type cell current previous))
                 (incf pos)
                 (cond
                   ((eq option :none)
                    ;; the common case: draw the cell if it changed, unless it is skipped
                    (unless (cell-skip current)
                      (let ((cell-width (cell-width current)))
                        (declare (type fixnum cell-width))
                        (if (cell= current previous)
                            ;; equal cells still have to account for the columns they cover
                            (when (> cell-width 1)
                              (incf pos (1- cell-width)))
                            (let ((previous-width (cell-width previous))
                                  (trailing-end nil)
                                  (force nil))
                              (declare (type fixnum previous-width))
                              (cond
                                ((and (> cell-width 1) (cell-contains-vs16-p current))
                                 ;; some terminals do not clear the second column of an emoji
                                 ;; presentation sequence
                                 (setf trailing-end (min (+ i cell-width) len)))
                                ((> cell-width 1)
                                 (incf pos (1- cell-width)))
                                ((and (> previous-width cell-width)
                                      (or (not (eq (cell-bg previous) :reset))
                                          (logtest (cell-modifier previous)
                                                   *modifiers-visible-on-blank*)))
                                 ;; the style of the wide character it replaces was drawn on
                                 ;; its trailing columns
                                 (setf trailing-end (min (+ i previous-width) len)
                                       force t)))
                              (emit i)
                              (when trailing-end
                                (setf pos (trailing (1+ i) trailing-end force))))))))
                   ((eq option :skip))
                   ((consp option)
                    (incf pos (1- (the fixnum (second option))))
                    (unless (cell= current previous)
                      (emit i)))
                   (t
                    ;; :ALWAYS-UPDATE
                    (let ((cell-width (cell-width current))
                          (previous-width (cell-width previous))
                          (trailing-end nil)
                          (force nil))
                      (declare (type fixnum cell-width previous-width))
                      (cond
                        ((and (> cell-width 1) (cell-contains-vs16-p current))
                         (setf trailing-end (min (+ i cell-width) len)))
                        ((> cell-width 1)
                         (incf pos (1- cell-width)))
                        ((and (> previous-width cell-width)
                              (or (not (eq (cell-bg previous) :reset))
                                  (logtest (cell-modifier previous)
                                           *modifiers-visible-on-blank*)))
                         (setf trailing-end (min (+ i previous-width) len)
                               force t)))
                      (emit i)
                      (when trailing-end
                        (setf pos (trailing (1+ i) trailing-end force)))))))))
    (nreverse changes)))
