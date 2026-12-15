;;;; tests/app-errors.lisp
;;;;
;;;; Errors in applications: the loop stays alive, the terminal is not left in raw mode, and the
;;;; errors can be inspected.

(in-package #:tuilisp-app/tests)

(def-suite error-tests :in tuilisp-app)
(in-suite error-tests)

(defvar *explode* nil)

(define-app fragile
    ((count 0))
  (:update (state message)
    (key-case message
      (#\+ (incf count))
      (#\! (error "update exploded on purpose"))
      (#\q :quit)))
  (:view (state frame)
    (when (eq *explode* :view)
      (error "view exploded on purpose"))
    (render-widget frame (format nil "ok ~D" count) (frame-area frame))))

(test an-error-in-the-view-shows-a-panel-and-keeps-the-loop-alive
  (progn
    (setf *explode* nil)
    (with-test-app (app 'fragile)
      (is (wait-for-line app 0 "ok 0"))
      (setf *explode* :view)
      (is (wait-for (lambda () (search "Error in the view" (screen-line app 0)))))
      (is (search "view exploded on purpose" (screen-line app 1)))
      (is (app-running-p app))
      (is (eq :running (app-status app)))
      ;; the error was recorded, once, with a count
      (let ((failure (app-last-error app)))
        (is (eq :view (app-failure-kind failure)))
        (is (search "exploded" (app-failure-message failure)))
        (is (typep (app-failure-condition failure) 'simple-error)))
      (is (wait-for (lambda () (> (app-failure-count (app-last-error app)) 1))))
      (is (= 1 (length (app-errors app))))
      ;; fixing it brings the interface back without restarting anything
      (setf *explode* nil)
      (is (equal "ok 0" (wait-for-line app 0 "ok 0")))
      (is (app-running-p app)))))

(test the-frame-counter-keeps-counting-during-an-error
  (setf *explode* :view)
  (unwind-protect
       (with-test-app (app 'fragile)
         (let ((frames (app-frame-count app)))
           (is (app-wait-for-frame app))
           (is (app-wait-for-frame app))
           (is (> (app-frame-count app) frames))))
    (setf *explode* nil)))

(test an-error-in-the-view-does-not-restore-the-terminal-early
  (setf *explode* :view)
  (let* ((backend (make-recording-backend 30 4))
         (app (start-app 'fragile :backend backend :refresh 0.02 :poll 0.01)))
    (unwind-protect
         (progn (sleep 0.1)
                (is (zerop (recording-backend-restored backend))))
      (setf *explode* nil)
      (stop-app app))
    (is (= 1 (recording-backend-restored backend)))))

(test an-error-in-update-drops-the-message-and-goes-on
  (progn
    (with-test-app (app 'fragile)
      (app-send app (key #\+))
      (app-send app (key #\!))
      (app-send app (key #\+) :wait t)
      (is (= 2 (fragile-count (app-state app))))
      (is (app-running-p app))
      (let ((failure (app-last-error app)))
        (is (eq :update (app-failure-kind failure)))
        (is (search "update exploded" (app-failure-message failure)))
        ;; the message that caused it is kept
        (is (key-event-p (app-failure-description failure))))
      (app-clear-errors app)
      (is (null (app-errors app))))))

;;; A widget that fails in the middle of a frame

(defstruct broken-widget)

(defmethod render ((widget broken-widget) area buffer)
  (declare (ignore area buffer))
  (error "broken widget"))

(define-app with-broken-widget ()
  (:view (state frame)
    (with-layout (:vertical 1 (:fill 1) :in frame) (top rest)
      (render-widget frame "before" top)
      (render-widget frame (make-broken-widget) rest))))

(test a-widget-error-draws-a-placeholder-and-the-rest-of-the-view
  (with-test-app (app 'with-broken-widget :width 30 :height 5)
    (is (equal "before" (wait-for-line app 0 "before")))
    (is (search "error" (screen-line app 1)))
    (is (search "broken widget" (screen-line app 2)))
    (is (eq :widget (app-failure-kind (app-last-error app))))
    (is (eq 'broken-widget (app-failure-description (app-last-error app))))))

(test widget-errors-can-be-skipped
  (with-test-app (app 'with-broken-widget :width 30 :height 5 :widget-errors :skip)
    (is (equal "before" (wait-for-line app 0 "before")))
    (is (equal "" (screen-line app 1)))))

(test widget-error-policy-can-be-a-function
  (let ((seen nil))
    (with-test-app (app 'with-broken-widget :width 30 :height 5
                        :widget-errors (lambda (condition)
                                         (setf seen condition)
                                         (invoke-restart 'skip-widget)))
      (wait-for-line app 0 "before")
      (is (wait-for (lambda () seen)))
      (is (typep seen 'widget-render-error)))))

;;; Terminal too small

(define-app needs-room ()
  (:minimum-size 20 4)
  (:view (state frame)
    (render-widget frame "the interface" (frame-area frame))))

(test a-terminal-that-is-too-small-shows-a-message
  (with-test-app (app 'needs-room :width 12 :height 3)
    (is (equal "Terminal too" (wait-for-line app 0 "Terminal")))
    (is (equal "now  12x3" (screen-line app 1)))
    (is (equal "need 20x4" (screen-line app 2)))
    (is (app-running-p app))))

(test growing-the-terminal-brings-the-interface-back
  (let ((backend (make-recording-backend 12 3)))
    (let ((app (start-app 'needs-room :backend backend :refresh 0.02 :poll 0.01)))
      (unwind-protect
           (progn
             (wait-for-line app 0 "Terminal")
             (with-app-state ((state app))
               (test-backend-resize backend 30 6))
             (is (equal "the interface" (wait-for-line app 0 "the interface")))
             (with-app-state ((state app))
               (test-backend-resize backend 10 2))
             (is (equal "Terminal t" (wait-for-line app 0 "Terminal" ))))
        (stop-app app)))))

(test use-minimum-policy-draws-clipped
  (with-test-app (app 'needs-room :width 12 :height 3 :too-small :use-minimum)
    (is (equal "the interfac" (wait-for-line app 0 "the inter")))))

(test too-small-policy-can-be-a-function
  (let ((seen nil))
    (with-test-app (app 'needs-room :width 12 :height 3
                        :too-small (lambda (condition)
                                     (setf seen condition)
                                     (invoke-restart 'use-minimum-size)))
      (is (wait-for-line app 0 "the inter"))
      (is (typep seen 'terminal-too-small))
      (is (equalp (size 20 4) (terminal-too-small-required seen))))))

(test the-startup-error-is-signalled-in-the-caller
  ;; an event source that is not one makes the first poll fail
  (signals error (start-app 'needs-room :backend (make-recording-backend 20 4) :events 42
                                        :refresh 0.02 :poll 0.01 :timeout 3)))

;;; Restarts

(test the-loop-offers-restore-terminal-and-skip-message
  (let ((restarts nil))
    (flet ((update (state message)
             (declare (ignore state))
             (when (eq message :look)
               (setf restarts (mapcar #'restart-name (compute-restarts))))))
      (with-test-app (app 'fragile :update #'update)
        (app-send app :look :wait t)
        (is (member 'restore-terminal restarts))
        (is (member 'skip-message restarts))))))

(test invoking-restore-terminal-leaves-the-application
  (let* ((backend (make-recording-backend 20 3))
         (app (start-app 'fragile :backend backend :refresh 0.02 :poll 0.01
                                  :update (lambda (state message)
                                            (declare (ignore state message))
                                            (invoke-restart 'restore-terminal)))))
    (app-send app :go)
    (is (wait-for (lambda () (not (app-running-p app)))))
    (is (eq :stopped (app-status app)))
    (is (= 1 (recording-backend-restored backend)))))

(test with-the-debugger-policy-errors-are-not-recorded-and-restarts-are-there
  (let ((restarts nil))
    (flet ((update (state message)
             (declare (ignore state message))
             (handler-bind ((error (lambda (condition)
                                     (declare (ignore condition))
                                     (setf restarts (mapcar #'restart-name (compute-restarts)))
                                     (invoke-restart 'skip-message))))
               (error "for the debugger"))))
      (with-test-app (app 'fragile :update #'update :errors :debugger)
        (app-send app :go :wait t)
        (is (member 'skip-message restarts))
        (is (member 'restore-terminal restarts))
        (is (null (app-errors app)))
        (is (app-running-p app))))))

(test with-the-debugger-policy-a-view-error-offers-the-panel-restart
  (let ((restarts nil)
        (calls 0))
    (flet ((view (state frame)
             (declare (ignore state))
             (incf calls)
             (render-widget frame "fine" (frame-area frame))
             (handler-bind ((error (lambda (condition)
                                     (declare (ignore condition))
                                     (setf restarts (mapcar #'restart-name (compute-restarts)))
                                     (invoke-restart 'show-error-panel
                                                     (make-condition 'simple-error
                                                                     :format-control "chosen from the debugger")))))
               (error "in the view"))))
      (with-test-app (app 'fragile :view #'view :errors :debugger)
        (is (wait-for-line app 0 "Error in the view"))
        (is (member 'show-error-panel restarts))
        (is (search "chosen from the debugger" (screen-line app 1)))
        (is (null (app-errors app)))))))
