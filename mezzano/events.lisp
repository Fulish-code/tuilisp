;;;; mezzano/events.lisp
;;;;
;;;; The event source: it reads the window's mailbox, lets the window frame and the backend
;;;; react (move and resize the window, redraw the title bar) and turns what is left into
;;;; TUILISP events.

(in-package #:tuilisp-mezzano)

(defstruct (mezzano-event-source (:constructor make-mezzano-event-source (backend))
                                 (:copier nil)
                                 (:predicate nil))
  "Delivers the events of the window of a MEZZANO-BACKEND. Closing the window, with its close
button or Alt+F4, makes POLL-EVENT signal EVENT-SOURCE-CLOSED once the events before it are
read."
  (backend nil)
  (pending '()))

(defun current-modifier-names ()
  "The modifiers held down right now. The compositor does not put them in mouse events."
  (let ((symbol (find-symbol "*KEYBOARD-MODIFIER-STATE*" "MEZZANO.GUI.COMPOSITOR")))
    (and symbol (boundp symbol) (symbol-value symbol))))

(defgeneric window-event (backend event)
  (:documentation "React to the compositor EVENT for BACKEND and return the TUILISP events it
makes, as a list.")
  (:method (backend event)
    (declare (ignore backend event))
    '()))

(defmethod window-event ((backend mezzano-backend) (event mezzano.gui.compositor:key-event))
  (let ((char (mezzano.gui.compositor:key-key event))
        (identity (or (mezzano.gui.compositor:key-scancode event)
                      (mezzano.gui.compositor:key-key event))))
    (when char
      (multiple-value-bind (code modifiers)
          (translate-key char (mezzano.gui.compositor:key-modifier-state event))
        (when code
          (let ((kind (cond ((mezzano.gui.compositor:key-releasep event)
                             (setf (mezzano-backend-down-keys backend)
                                   (remove identity (mezzano-backend-down-keys backend)))
                             :release)
                            ((member identity (mezzano-backend-down-keys backend)) :repeat)
                            (t (push identity (mezzano-backend-down-keys backend))
                               :press))))
            (list (key-event code :modifiers modifiers :kind kind))))))))

(defmethod window-event ((backend mezzano-backend) (event mezzano.gui.compositor:mouse-event))
  (handler-case
      (mezzano.gui.widgets:frame-mouse-event (mezzano-backend-frame backend) event)
    (mezzano.gui.widgets:close-button-clicked ()
      (setf (mezzano-backend-closed backend) t)))
  (let ((state (mezzano.gui.compositor:mouse-button-state event))
        (modifiers (translate-key-modifiers (current-modifier-names))))
    (multiple-value-bind (column in-x)
        (pixel-to-cell (mezzano.gui.compositor:mouse-x-position event)
                       (mezzano-backend-left backend) (mezzano-backend-cell-width backend)
                       (mezzano-backend-columns backend))
      (multiple-value-bind (row in-y)
          (pixel-to-cell (mezzano.gui.compositor:mouse-y-position event)
                         (mezzano-backend-top backend) (mezzano-backend-cell-height backend)
                         (mezzano-backend-rows backend))
        (let ((inside (and in-x in-y
                           ;; the grab zone of the window border reaches into the grid
                           (not (mezzano.gui.widgets:in-frame-border-p
                                 (mezzano-backend-frame backend)
                                 (mezzano.gui.compositor:mouse-x-position event)
                                 (mezzano.gui.compositor:mouse-y-position event)))))
              (events '()))
          ;; A drag that began in the grid keeps reporting when the pointer leaves it; one that
          ;; began on the frame is the window manager's.
          (dolist (entry (translate-mouse-buttons
                          state (mezzano.gui.compositor:mouse-button-change event)))
            (destructuring-bind (kind button) entry
              (when (case kind
                      (:down (when inside (setf (mezzano-backend-grabbed backend) t)))
                      ((:up :drag) (mezzano-backend-grabbed backend))
                      (t inside))
                (push (mouse-event kind button column row :modifiers modifiers) events))))
          (when (zerop (logand state #b111))
            (setf (mezzano-backend-grabbed backend) nil))
          (nreverse events))))))

(defmethod window-event ((backend mezzano-backend)
                         (event mezzano.gui.compositor:window-activation-event))
  (let ((gained (and (mezzano.gui.compositor:state event) t)))
    (setf (mezzano.gui.widgets:activep (mezzano-backend-frame backend)) gained)
    (mezzano.gui.widgets:draw-frame (mezzano-backend-frame backend))
    (unless gained
      (setf (mezzano-backend-down-keys backend) '()))
    (unless (eq gained (mezzano-backend-focused backend))
      (setf (mezzano-backend-focused backend) gained)
      (list (focus-event gained)))))

(defmethod window-event ((backend mezzano-backend)
                         (event mezzano.gui.compositor:window-close-event))
  ;; the compositor has the window closed already
  (setf (mezzano-backend-closed backend) t
        (mezzano-backend-released backend) t)
  '())

(defmethod window-event ((backend mezzano-backend) (event mezzano.gui.compositor:quit-event))
  (setf (mezzano-backend-closed backend) t)
  '())

(defmethod window-event ((backend mezzano-backend)
                         (event mezzano.gui.compositor:resize-request-event))
  ;; The compositor asks, the application decides: make the surface of the new size and hand
  ;; it over. The RESIZE-EVENT that comes back says when it is in use.
  (let* ((window (mezzano-backend-window backend))
         (frame (mezzano-backend-frame backend))
         (width (max (mezzano.gui.compositor:width event)
                     (+ (mezzano-backend-left backend) 1
                        (* 10 (mezzano-backend-cell-width backend)))))
         (height (max (mezzano.gui.compositor:height event)
                      (+ (mezzano-backend-top backend) 1
                         (* 3 (mezzano-backend-cell-height backend))))))
    (unless (and (= width (mezzano.gui.compositor:width window))
                 (= height (mezzano.gui.compositor:height window)))
      (let ((surface (mezzano.gui:make-surface width height)))
        (mezzano.gui.widgets:resize-frame frame surface)
        (fill-client backend surface)
        (mezzano.gui.compositor:resize-window
         window surface :origin (mezzano.gui.compositor:resize-origin event)))))
  '())

(defmethod window-event ((backend mezzano-backend) (event mezzano.gui.compositor:resize-event))
  (adopt-surface backend)
  (list (resize-event (mezzano-backend-columns backend) (mezzano-backend-rows backend))))

(defun source-wait (source timeout)
  "Move the next window event, waiting up to TIMEOUT seconds (NIL: for as long as it takes),
into the pending events of SOURCE. Returns false if none came."
  (let* ((backend (mezzano-event-source-backend source))
         (fifo (mezzano-backend-fifo backend)))
    (flet ((take ()
             (multiple-value-bind (event found) (mezzano.sync:mailbox-receive fifo :wait-p nil)
               (when found
                 (setf (mezzano-event-source-pending source)
                       (append (mezzano-event-source-pending source)
                               (window-event backend event)))
                 t))))
      (or (take)
          (and (not (and timeout (zerop timeout)))
               (progn (mezzano.sync:wait-for-objects-with-timeout timeout fifo)
                      (take)))))))

(defmethod poll-event ((source mezzano-event-source) &optional (timeout 0))
  (let ((deadline (and timeout
                       (+ (get-internal-real-time)
                          (round (* timeout internal-time-units-per-second))))))
    (loop
      (when (mezzano-event-source-pending source)
        (return (pop (mezzano-event-source-pending source))))
      (when (mezzano-backend-closed (mezzano-event-source-backend source))
        (error 'event-source-closed :source source))
      (let ((remaining (and deadline
                            (/ (max 0 (- deadline (get-internal-real-time)))
                               (float internal-time-units-per-second)))))
        (unless (source-wait source remaining)
          (when (and remaining (zerop remaining))
            (return nil)))))))
