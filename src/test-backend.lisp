;;;; src/test-backend.lisp
;;;;
;;;; A backend that draws into a buffer in memory, for tests.
;;;; Port of ratatui-core/src/backend/test.rs.

(in-package #:tuilisp)

(defstruct (test-backend (:constructor %make-test-backend (buffer))
                         (:copier nil)
                         (:predicate test-backend-p))
  "An in-memory screen: a buffer, a cursor and the lines that scrolled off the top."
  (buffer nil :type buffer)
  (cursor-visible t)
  (pos (pos 0 0) :type pos)
  (scrollback '()))

(defun make-test-backend (width height)
  "A test backend WIDTH columns by HEIGHT rows."
  (%make-test-backend (buffer (rect 0 0 width height))))

(defun test-backend-from-lines (lines)
  "A test backend showing LINES, a list of strings."
  (%make-test-backend (buffer-from-lines lines)))

(defun buffer-row-strings (buffer)
  "The text of each row of BUFFER, without the cells hidden by wide characters."
  (let* ((area (buffer-area buffer))
         (width (rect-width area)))
    (loop for y from 0 below (rect-height area)
          collect (with-output-to-string (out)
                    (let ((skip 0))
                      (dotimes (x width)
                        (let ((cell (svref (buffer-content buffer) (+ (* y width) x))))
                          (when (zerop skip)
                            (write-string (cell-symbol cell) out))
                          (setf skip (max 0 (1- (max skip (cell-width cell))))))))))))

(defun test-backend-lines (backend)
  "The text on the screen of BACKEND, one string per row."
  (buffer-row-strings (test-backend-buffer backend)))

(defun test-backend-scrollback-lines (backend)
  "The rows that scrolled off the top of BACKEND, oldest first."
  (reverse (test-backend-scrollback backend)))

(defun test-backend-resize (backend width height)
  "Change the size of the screen of BACKEND."
  (buffer-resize (test-backend-buffer backend) (rect 0 0 width height))
  backend)

(define-condition test-backend-assertion-error (error)
  ((message :initarg :message :reader test-backend-assertion-error-message))
  (:report (lambda (condition stream)
             (write-string (test-backend-assertion-error-message condition) stream)))
  (:documentation "Signalled by the TEST-BACKEND-ASSERT functions when the screen is not what was expected."))

(defun assertion-failure (control &rest arguments)
  (error 'test-backend-assertion-error :message (apply #'format nil control arguments)))

(defun test-backend-assert-lines (backend lines)
  "Signal TEST-BACKEND-ASSERTION-ERROR unless the text on the screen of BACKEND is LINES."
  (let ((actual (test-backend-lines backend)))
    (unless (equal actual lines)
      (assertion-failure "screen lines not equal~%expected: ~S~%actual:   ~S" lines actual))))

(defun test-backend-assert-buffer (backend buffer)
  "Signal TEST-BACKEND-ASSERTION-ERROR unless the screen of BACKEND equals BUFFER, styles included."
  (unless (buffer= buffer (test-backend-buffer backend))
    (assertion-failure "screen buffer not equal~%expected: ~A~%actual:   ~A"
                       (buffer-debug-string buffer)
                       (buffer-debug-string (test-backend-buffer backend)))))

(defun test-backend-assert-scrollback-lines (backend lines)
  "Signal TEST-BACKEND-ASSERTION-ERROR unless the scrollback of BACKEND is LINES."
  (let ((actual (test-backend-scrollback-lines backend)))
    (unless (equal actual lines)
      (assertion-failure "scrollback not equal~%expected: ~S~%actual:   ~S" lines actual))))

(defun test-backend-assert-cursor-position (backend pos)
  "Signal TEST-BACKEND-ASSERTION-ERROR unless the cursor of BACKEND is at POS."
  (unless (equalp pos (test-backend-pos backend))
    (assertion-failure "cursor position not equal~%expected: ~A~%actual:   ~A"
                       pos (test-backend-pos backend))))

(defmethod backend-draw ((backend test-backend) updates)
  (let ((buffer (test-backend-buffer backend)))
    (loop for (x y cell) in updates
          do (setf (svref (buffer-content buffer) (buffer-index-of buffer x y))
                   (copy-cell cell)))))

(defmethod hide-cursor ((backend test-backend))
  (setf (test-backend-cursor-visible backend) nil))

(defmethod show-cursor ((backend test-backend))
  (setf (test-backend-cursor-visible backend) t))

(defmethod cursor-position ((backend test-backend))
  (test-backend-pos backend))

(defmethod set-cursor-position ((backend test-backend) x &optional y)
  (multiple-value-bind (x y) (position-arguments x y)
    (setf (test-backend-pos backend) (pos x y))))

(defmethod clear ((backend test-backend))
  (buffer-reset (test-backend-buffer backend)))

(defmethod clear-region ((backend test-backend) clear-type)
  (check-type clear-type clear-type)
  (if (eq clear-type :all)
      (clear backend)
      (let* ((buffer (test-backend-buffer backend))
             (width (rect-width (buffer-area buffer)))
             (pos (test-backend-pos backend))
             (here (buffer-index-of buffer (pos-x pos) (pos-y pos)))
             (line-start (buffer-index-of buffer 0 (pos-y pos)))
             (line-end (+ line-start width)))
        (multiple-value-bind (start end)
            (ecase clear-type
              (:after-cursor (values here (length (buffer-content buffer))))
              (:before-cursor (values 0 (1+ here)))
              (:current-line (values line-start line-end))
              (:until-new-line (values here line-end)))
          (loop for i from start below end
                do (cell-reset (svref (buffer-content buffer) i)))))))

(defmethod backend-size ((backend test-backend))
  (rect-size (buffer-area (test-backend-buffer backend))))

(defmethod window-size ((backend test-backend))
  (values (backend-size backend) (size 640 480)))

(defmethod flush ((backend test-backend))
  nil)

(defmethod append-lines ((backend test-backend) count)
  (let* ((buffer (test-backend-buffer backend))
         (area (buffer-area buffer))
         (width (rect-width area))
         (content (buffer-content buffer))
         (pos (test-backend-pos backend))
         (max-y (sat- (rect-height area) 1))
         (lines-after-cursor (sat- max-y (pos-y pos))))
    (when (> count lines-after-cursor)
      (let* ((scroll-by (- count lines-after-cursor))
             (rows (buffer-row-strings buffer))
             (moved (min (length content) (* width scroll-by))))
        (dotimes (i scroll-by)
          (push (if (< i (length rows)) (nth i rows) (make-string width :initial-element #\Space))
                (test-backend-scrollback backend)))
        (replace content content :start2 moved)
        (loop for i from (- (length content) moved) below (length content)
              do (setf (svref content i) (cell)))))
    (setf (test-backend-pos backend)
          (pos (min (1+ (pos-x pos)) (sat- width 1))
               (min (+ (pos-y pos) count) max-y)))))
