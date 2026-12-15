;;;; tests/conditions.lisp
;;;;
;;;; Tests for the conditions and restarts of src/conditions.lisp.

(in-package #:tuilisp/tests)

(def-suite conditions-tests :in tuilisp)
(in-suite conditions-tests)

(defstruct failing-widget
  (message "boom")
  (failures 0))

(defmethod render ((widget failing-widget) area buffer)
  (declare (ignore area buffer))
  (error "~A" (failing-widget-message widget)))

(defstruct nesting-widget child)

(defmethod render ((widget nesting-widget) area buffer)
  (render-guarded (nesting-widget-child widget) area buffer))

(defstruct flaky-widget
  (remaining 1)
  (renders 0))

(defmethod render ((widget flaky-widget) area buffer)
  (incf (flaky-widget-renders widget))
  (when (plusp (flaky-widget-remaining widget))
    (decf (flaky-widget-remaining widget))
    (error "flaky"))
  (buffer-set-string buffer (rect-x area) (rect-y area) "ok" (style)))

(defun lines-of (backend)
  (mapcar (lambda (line) (string-right-trim " " line)) (test-backend-lines backend)))

(defun draw-with-guard (backend function)
  (let ((terminal (make-terminal backend)))
    (let ((*render-guard* t))
      (draw terminal function))))

(test require-minimum-size-big-enough
  (let ((area (rect 2 3 40 10)))
    (is (eq area (require-minimum-size area 40 10)))
    (is (eq area (require-minimum-size area 10 2)))))

(test require-minimum-size-signals-with-sizes
  (let ((seen nil))
    (handler-bind ((terminal-too-small
                     (lambda (condition)
                       (setf seen condition)
                       (invoke-restart 'wait-for-resize))))
      (is (null (require-minimum-size (rect 0 0 20 5) 40 10))))
    (is (equalp (size 40 10) (terminal-too-small-required seen)))
    (is (equalp (size 20 5) (terminal-too-small-actual seen)))
    (is (search "20x5" (princ-to-string seen)))
    (is (search "40x10" (princ-to-string seen)))))

(test require-minimum-size-use-minimum-size-restart
  (handler-bind ((terminal-too-small (lambda (c) (declare (ignore c))
                                       (invoke-restart 'use-minimum-size))))
    (is (equalp (rect 1 2 40 10) (require-minimum-size (rect 1 2 20 5) 40 10)))
    ;; only the dimension that is too small grows
    (is (equalp (rect 0 0 50 10) (require-minimum-size (rect 0 0 50 3) 40 10)))))

(test require-minimum-size-has-both-restarts
  (let ((names '()))
    (handler-bind ((terminal-too-small
                     (lambda (c) (declare (ignore c))
                       (setf names (mapcar #'restart-name (compute-restarts)))
                       (invoke-restart 'wait-for-resize))))
      (require-minimum-size (rect 0 0 1 1) 2 2))
    (is (member 'use-minimum-size names))
    (is (member 'wait-for-resize names))))

(test too-small-message-is-clipped
  (let ((buffer (buffer (rect 0 0 12 2)))
        (condition (make-condition 'terminal-too-small :required (size 40 10)
                                                       :actual (size 12 2))))
    (render-too-small-message buffer (buffer-area buffer) condition)
    (is (equal '("Terminal too" "now  12x2   ") (buffer-row-strings buffer)))))

(test unguarded-render-widget-propagates-errors
  (let ((backend (make-test-backend 10 3)))
    (signals error
      (draw (make-terminal backend)
            (lambda (frame)
              (render-widget frame (make-failing-widget) (frame-area frame)))))))

(test guarded-error-is-a-widget-render-error
  (let ((backend (make-test-backend 10 3))
        (seen nil))
    (handler-bind ((widget-render-error
                     (lambda (condition)
                       (setf seen condition)
                       (invoke-restart 'skip-widget))))
      (draw-with-guard backend
                       (lambda (frame)
                         (render-widget frame (make-failing-widget :message "bad") (frame-area frame)))))
    (is (typep seen 'widget-render-error))
    (is (failing-widget-p (widget-render-error-widget seen)))
    (is (search "bad" (princ-to-string (widget-render-error-cause seen))))
    (is (search "bad" (princ-to-string seen)))
    (is (equal '("" "" "") (lines-of backend)))))

(test guarded-error-offers-three-restarts
  (let ((names '()))
    (handler-bind ((widget-render-error
                     (lambda (condition) (declare (ignore condition))
                       (setf names (mapcar #'restart-name (compute-restarts)))
                       (invoke-restart 'skip-widget))))
      (render-guarded (make-failing-widget) (rect 0 0 5 1) (buffer (rect 0 0 5 1))))
    (dolist (name '(retry skip-widget render-placeholder))
      (is (member name names)))))

(test render-placeholder-restart-draws-a-box
  (let ((backend (make-test-backend 20 3)))
    (handler-bind ((widget-render-error (lambda (c) (declare (ignore c))
                                          (invoke-restart 'render-placeholder))))
      (draw-with-guard backend
                       (lambda (frame)
                         (render-widget frame (make-failing-widget :message "kaput")
                                        (frame-area frame)))))
    (let ((lines (lines-of backend)))
      (is (search "error" (first lines)))
      (is (search "kaput" (second lines))))))

(test render-placeholder-in-a-tiny-area
  (let ((buffer (buffer (rect 0 0 4 1))))
    (render-error-placeholder (rect 0 0 4 1) buffer (make-condition 'simple-error))
    (is (equal "!   " (first (buffer-row-strings buffer))))))

(test retry-restart-renders-again
  (let ((widget (make-flaky-widget))
        (backend (make-test-backend 10 1)))
    (handler-bind ((widget-render-error (lambda (c) (declare (ignore c))
                                          (invoke-restart 'retry))))
      (draw-with-guard backend
                       (lambda (frame)
                         (render-widget frame widget (frame-area frame)))))
    (is (= 2 (flaky-widget-renders widget)))
    (is (equal '("ok") (list (string-right-trim " " (first (lines-of backend))))))))

(test guarded-stateful-widgets
  (let ((backend (make-test-backend 10 3)))
    ;; a stateful widget without a method fails with an error, which is guarded
    (let ((seen nil))
      (handler-bind ((widget-render-error (lambda (c) (setf seen c)
                                            (invoke-restart 'skip-widget))))
        (draw-with-guard backend
                         (lambda (frame)
                           (render-stateful-widget frame (make-failing-widget)
                                                   (frame-area frame) nil))))
      (is (typep seen 'widget-render-error)))))

(test nested-guard-blames-the-innermost-widget
  (let ((outer-seen nil))
    (handler-bind ((widget-render-error
                     (lambda (condition)
                       (push (widget-render-error-widget condition) outer-seen)
                       (invoke-restart 'skip-widget))))
      (let ((inner (make-failing-widget)))
        (render-guarded (make-nesting-widget :child inner) (rect 0 0 5 1)
                        (buffer (rect 0 0 5 1)))
        (is (equal (list inner) outer-seen))))))

(test error-panel-shows-message-and-hint
  (let ((buffer (buffer (rect 0 0 30 6))))
    (render-error-panel buffer (buffer-area buffer) (make-condition 'simple-error
                                                                    :format-control "it broke")
                        :title "View error" :hint "Fix it and press r")
    (let ((rows (buffer-row-strings buffer)))
      (is (search "View error" (first rows)))
      (is (search "it broke" (second rows)))
      (is (search "Fix it" (fourth rows))))))
