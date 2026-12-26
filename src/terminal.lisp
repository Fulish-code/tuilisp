;;;; src/terminal.lisp
;;;;
;;;; The terminal: two buffers, the diff between them, the cursor and the viewport.
;;;; Port of ratatui-core/src/terminal/. Inline viewports use the variant of insert_before that
;;;; scrolls with APPEND-LINES, as Ratatui does without its scrolling-regions feature.

(in-package #:tuilisp)

;;; Frame

(defstruct (frame (:constructor %frame (buffer area count))
                  (:copier nil)
                  (:predicate frame-p))
  "What a draw callback receives: the buffer to draw into, the area of the viewport, the number
of frames drawn before this one and the cursor position requested for it, or NIL."
  (buffer nil :type buffer :read-only t)
  (area nil :type rect :read-only t)
  (count 0 :type integer :read-only t)
  (cursor-position nil :type (or null pos)))

(defun render-widget (frame widget area)
  "Draw WIDGET into AREA of FRAME. While *RENDER-GUARD* is true, an error in the widget is a
WIDGET-RENDER-ERROR with restarts: see RENDER-GUARDED."
  (if *render-guard*
      (render-guarded widget area (frame-buffer frame))
      (render widget area (frame-buffer frame))))

(defun render-stateful-widget (frame widget area state)
  "Draw WIDGET into AREA of FRAME with STATE. Guarded like RENDER-WIDGET."
  (if *render-guard*
      (render-guarded widget area (frame-buffer frame) state)
      (render-stateful widget area (frame-buffer frame) state)))

(defmethod set-cursor-position ((frame frame) x &optional y)
  "Show the cursor at this position after the frame is drawn; without this call it is hidden."
  (multiple-value-bind (x y) (position-arguments x y)
    (setf (frame-cursor-position frame) (pos x y))))

(defstruct (completed-frame (:constructor %completed-frame (buffer area count))
                            (:copier nil))
  "What DRAW returns: the buffer that was drawn, the screen area and the frame number."
  buffer area count)

;;; Terminal

(defstruct (terminal (:constructor %make-terminal)
                     (:copier nil)
                     (:predicate terminal-p))
  "A double-buffered terminal over a backend."
  (backend nil :read-only t)
  (buffers (vector nil nil) :type simple-vector :read-only t)
  (current 0 :type (integer 0 1))
  (hidden-cursor nil)
  (viewport :fullscreen)
  (viewport-area (rect-zero) :type rect)
  (last-known-area (rect-zero) :type rect)
  (last-known-cursor-pos (pos 0 0) :type pos)
  (frame-count 0 :type integer))

(defun viewport-kind (viewport)
  (if (consp viewport) (first viewport) viewport))

(defun compute-inline-size (backend height size offset-in-previous-viewport)
  "The area of an inline viewport of HEIGHT rows on a screen of SIZE, and the cursor position it
was computed from."
  (let* ((pos (cursor-position backend))
         (row (pos-y pos))
         (max-height (min (size-height size) height))
         (lines-after-cursor (sat- (sat- height offset-in-previous-viewport) 1)))
    (append-lines backend lines-after-cursor)
    (let* ((available-lines (sat- (sat- (size-height size) row) 1))
           (missing-lines (sat- lines-after-cursor available-lines)))
      (when (plusp missing-lines)
        (setf row (sat- row missing-lines)))
      (setf row (sat- row offset-in-previous-viewport))
      (values (rect 0 row (size-width size) max-height) pos))))

(defun make-terminal (backend &key (viewport :fullscreen))
  "A terminal that draws to BACKEND. VIEWPORT is :FULLSCREEN, (:INLINE height), which uses that
many rows from the cursor down, or (:FIXED rect)."
  (let* ((kind (viewport-kind viewport))
         (area (ecase kind
                 ((:fullscreen :inline) (rect-from-size (backend-size backend)))
                 (:fixed (second viewport)))))
    (multiple-value-bind (viewport-area cursor-pos)
        (ecase kind
          (:fullscreen (values area (pos 0 0)))
          (:inline (compute-inline-size backend (second viewport) (rect-size area) 0))
          (:fixed (values area (rect-pos area))))
      (%make-terminal :backend backend
                      :buffers (vector (buffer viewport-area) (buffer viewport-area))
                      :viewport viewport
                      :viewport-area viewport-area
                      :last-known-area area
                      :last-known-cursor-pos cursor-pos))))

(defun terminal-current-buffer (terminal)
  "The buffer that the next DRAW call renders into."
  (svref (terminal-buffers terminal) (terminal-current terminal)))

(defun terminal-previous-buffer (terminal)
  "The buffer of the previous frame, which the current one is compared with to find what to send
  to the backend."
  (svref (terminal-buffers terminal) (- 1 (terminal-current terminal))))

(defun terminal-size (terminal)
  "The size of the screen, as the backend reports it."
  (backend-size (terminal-backend terminal)))

(defun set-viewport-area (terminal area)
  (buffer-resize (terminal-current-buffer terminal) area)
  (buffer-resize (terminal-previous-buffer terminal) area)
  (setf (terminal-viewport-area terminal) area))

;;; Cursor

(defmethod hide-cursor ((terminal terminal))
  (hide-cursor (terminal-backend terminal))
  (setf (terminal-hidden-cursor terminal) t))

(defmethod show-cursor ((terminal terminal))
  (show-cursor (terminal-backend terminal))
  (setf (terminal-hidden-cursor terminal) nil))

(defmethod cursor-position ((terminal terminal))
  (cursor-position (terminal-backend terminal)))

(defmethod set-cursor-position ((terminal terminal) x &optional y)
  (multiple-value-bind (x y) (position-arguments x y)
    (set-cursor-position (terminal-backend terminal) x y)
    (setf (terminal-last-known-cursor-pos terminal) (pos x y))))

;;; Clearing and resizing

(defun clear-fixed-viewport (terminal area)
  (unless (rect-empty-p area)
    (let* ((backend (terminal-backend terminal))
           (size (backend-size backend))
           (full-width (and (zerop (rect-x area)) (= (rect-width area) (size-width size)))))
      (cond ((and full-width (= (rect-bottom area) (size-height size)))
             (set-cursor-position backend (rect-pos area))
             (clear-region backend :after-cursor))
            (full-width
             (loop for y from (rect-top area) below (rect-bottom area)
                   do (set-cursor-position backend 0 y)
                      (clear-region backend :current-line)))
            (t
             (let ((blank (cell))
                   (updates '()))
               (loop for y from (rect-top area) below (rect-bottom area)
                     do (loop for x from (rect-left area) below (rect-right area)
                              do (push (list x y blank) updates)))
               (backend-draw backend (nreverse updates))))))))

(defun clear-viewport (terminal)
  (let ((backend (terminal-backend terminal))
        (viewport (terminal-viewport terminal)))
    (ecase (viewport-kind viewport)
      (:fullscreen (clear-region backend :all))
      (:inline (set-cursor-position backend (rect-pos (terminal-viewport-area terminal)))
       (clear-region backend :after-cursor))
      (:fixed (clear-fixed-viewport terminal (terminal-viewport-area terminal))))
    (buffer-reset (terminal-previous-buffer terminal))))

(defmethod clear ((terminal terminal))
  (let* ((backend (terminal-backend terminal))
         (original (cursor-position backend)))
    (clear-viewport terminal)
    (set-cursor-position backend original)))

(defun terminal-resize (terminal area)
  "Resize the buffers of TERMINAL for a screen of AREA, clearing the viewport."
  (let ((backend (terminal-backend terminal))
        (next-area area)
        (cursor-to-restore nil))
    (when (eq (viewport-kind (terminal-viewport terminal)) :inline)
      (let ((offset (sat- (pos-y (terminal-last-known-cursor-pos terminal))
                          (rect-top (terminal-viewport-area terminal)))))
        (multiple-value-bind (inline-area cursor)
            (compute-inline-size backend (second (terminal-viewport terminal))
                                 (rect-size area) offset)
          (setf next-area inline-area
                cursor-to-restore cursor))))
    (when (< (rect-width next-area) (rect-width (terminal-viewport-area terminal)))
      (setf next-area (rect (rect-x next-area) 0 (rect-width next-area) (rect-height next-area)))
      (clear-region backend :all))
    (set-viewport-area terminal next-area)
    (clear-viewport terminal)
    (when cursor-to-restore
      (set-cursor-position backend cursor-to-restore))
    (setf (terminal-last-known-area terminal) area)))

(defun terminal-autoresize (terminal)
  "Resize TERMINAL if the backend size no longer matches its buffers. Fixed viewports never
resize."
  (unless (eq (viewport-kind (terminal-viewport terminal)) :fixed)
    (let ((area (rect-from-size (terminal-size terminal))))
      (unless (equalp area (terminal-last-known-area terminal))
        (terminal-resize terminal area)))))

;;; Drawing

(defun terminal-flush (terminal)
  "Send the cells that differ between the two buffers to the backend."
  (let ((updates (buffer-diff (terminal-previous-buffer terminal)
                              (terminal-current-buffer terminal))))
    (backend-draw (terminal-backend terminal) updates)
    (when updates
      (destructuring-bind (x y cell) (car (last updates))
        (declare (ignore cell))
        (setf (terminal-last-known-cursor-pos terminal) (pos x y))))))

(defun swap-buffers (terminal)
  (buffer-reset (terminal-previous-buffer terminal))
  (setf (terminal-current terminal) (- 1 (terminal-current terminal))))

(defun apply-buffer (terminal &optional cursor-position)
  "Draw the current buffer, put the cursor at CURSOR-POSITION (hide it if NIL) and swap buffers.
Returns the COMPLETED-FRAME."
  (terminal-flush terminal)
  (if cursor-position
      (progn (show-cursor terminal)
             (set-cursor-position terminal cursor-position))
      (hide-cursor terminal))
  (swap-buffers terminal)
  (flush (terminal-backend terminal))
  (prog1 (%completed-frame (terminal-previous-buffer terminal)
                           (terminal-last-known-area terminal)
                           (terminal-frame-count terminal))
    (incf (terminal-frame-count terminal))))

(defun draw (terminal function)
  "Call FUNCTION with a FRAME, then draw what it rendered. Returns a COMPLETED-FRAME."
  (terminal-autoresize terminal)
  (let ((frame (%frame (terminal-current-buffer terminal)
                       (terminal-viewport-area terminal)
                       (terminal-frame-count terminal)))
        (done nil))
    (unwind-protect
         (progn
           (funcall function frame)
           (multiple-value-prog1 (apply-buffer terminal (frame-cursor-position frame))
             (setf done t)))
      ;; what a failed frame left behind must not show up in the next one
      (unless done
        (buffer-reset (terminal-current-buffer terminal))))))

;;; Inserting above an inline viewport

(defun draw-lines (terminal y-offset lines cells start)
  "Draw LINES rows of the vector CELLS from START at row Y-OFFSET. Returns where the rest starts."
  (let* ((width (rect-width (terminal-last-known-area terminal)))
         (end (+ start (* width lines))))
    (when (plusp lines)
      (backend-draw (terminal-backend terminal)
                    (loop for i from 0 below (* width lines)
                          collect (list (mod i width) (+ y-offset (floor i width))
                                        (svref cells (+ start i)))))
      (flush (terminal-backend terminal)))
    end))

(defun scroll-up (terminal lines)
  (when (plusp lines)
    (set-cursor-position terminal 0 (sat- (rect-height (terminal-last-known-area terminal)) 1))
    (append-lines (terminal-backend terminal) lines)))

(defun insert-before (terminal height function)
  "Insert HEIGHT rows above an inline viewport, which move the viewport down and, once it
reaches the bottom of the screen, scroll the screen up. FUNCTION receives the buffer to draw
them into. Does nothing for other viewports."
  (when (eq (viewport-kind (terminal-viewport terminal)) :inline)
    (let* ((viewport-area (terminal-viewport-area terminal))
           (buffer (buffer (rect 0 0 (rect-width viewport-area) height))))
      (funcall function buffer)
      (let* ((cells (buffer-content buffer))
             (start 0)
             (drawn-height (rect-top viewport-area))
             (buffer-height height)
             (viewport-height (rect-height viewport-area))
             (screen-height (rect-height (terminal-last-known-area terminal))))
        (loop while (> (+ buffer-height viewport-height) screen-height)
              do (let* ((to-draw (min buffer-height screen-height))
                        (scroll (max 0 (- (+ drawn-height to-draw) screen-height))))
                   (scroll-up terminal scroll)
                   (setf start (draw-lines terminal (- drawn-height scroll) to-draw cells start))
                   (incf drawn-height (- to-draw scroll))
                   (decf buffer-height to-draw)))
        (let ((scroll (max 0 (- (+ drawn-height buffer-height viewport-height) screen-height))))
          (scroll-up terminal scroll)
          (draw-lines terminal (- drawn-height scroll) buffer-height cells start)
          (incf drawn-height (- buffer-height scroll)))
        (set-viewport-area terminal (rect (rect-x viewport-area) drawn-height
                                          (rect-width viewport-area) (rect-height viewport-area)))
        (clear terminal)))))

;;; Leaving

(defun leave-terminal (terminal)
  "Show the cursor if TERMINAL hid it and call RESTORE-TERMINAL on its backend. An error while
showing the cursor does not stop the backend from being restored."
  (unwind-protect
       (when (terminal-hidden-cursor terminal)
         (ignore-errors (show-cursor terminal)))
    (restore-terminal (terminal-backend terminal))))

(defmacro with-terminal ((var backend &rest options) &body body)
  "Run BODY with VAR bound to a terminal over BACKEND (OPTIONS are those of MAKE-TERMINAL) and
always leave it afterwards, also after an error or a non-local exit: see LEAVE-TERMINAL."
  `(let ((,var (make-terminal ,backend ,@options)))
     (unwind-protect (progn ,@body)
       (leave-terminal ,var))))
