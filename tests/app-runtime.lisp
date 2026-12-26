;;;; tests/app-runtime.lisp
;;;;
;;;; Starting, stopping, messages, timers and inspection of applications on the test backend.

(in-package #:tuilisp-app/tests)

(def-suite runtime-tests :in tuilisp-app)
(in-suite runtime-tests)

(define-app rt-counter
    ((count 0)
     (ticks 0)
     (init-ran nil))
  (:init (state) (setf init-ran t))
  (:update (state message)
    (typecase message
      (symbol (case message
                (:tick (incf ticks))
                (:quit-now :quit)
                (t (setf count -1))))
      (integer (incf count message))
      (t (key-case message
           (#\q :quit)
           ((:up #\+) (incf count))
           (:down (decf count))))))
  (:view (state frame)
    (render-widget frame (format nil "Count ~D ticks ~D" count ticks) (frame-area frame)))
  (:subscriptions (state)
    (when (eq (rt-counter-init-ran state) :ticking)
      '((0.02 :tick)))))

(test start-app-returns-a-running-app
  (with-test-app (app 'rt-counter)
    (is (app-p app))
    (is (eq :running (app-status app)))
    (is (app-running-p app))
    (is (eq 'rt-counter (app-name app)))
    (is (typep (app-state app) 'rt-counter))
    (is (rt-counter-init-ran (app-state app)))
    (is (equal "Count 0 ticks 0" (wait-for-line app 0 "Count 0")))
    (is (member app (list-apps)))
    (is (eq app (find-app 'rt-counter)))
    (is (eq app (find-app "RT-COUNTER")))
    (is (eq app *current-app*))
    (is (search "RT-COUNTER" (prin1-to-string app)))))

(test stop-app-ends-the-thread-and-restores-the-terminal
  (let* ((backend (make-recording-backend 20 3))
         (app (start-app 'rt-counter :backend backend :refresh 0.02)))
    (is (app-running-p app))
    (is (eq app (stop-app app)))
    (is (not (app-running-p app)))
    (is (eq :stopped (app-status app)))
    (is (= 1 (recording-backend-restored backend)))
    (is (not (member app (list-apps))))
    (is (null (app-terminal app)))))

(test messages-are-handled-in-order
  (with-test-app (app 'rt-counter)
    (app-send app 5)
    (app-send app 10)
    (app-send app (key :up) :wait t)
    (is (= 16 (rt-counter-count (app-state app))))
    (is (equal "Count 16 ticks 0" (screen-line app 0)))))

(test app-send-wait-returns-after-a-frame
  (with-test-app (app 'rt-counter :refresh nil)
    (is (app-send app 3 :wait t))
    (is (equal "Count 3 ticks 0" (screen-line app 0)))))

(test key-events-are-messages
  (with-test-app (app 'rt-counter)
    (app-send app (key #\+))
    (app-send app (key #\+))
    (app-send app (key #\- :control))
    (app-send app (key-event :down :kind :release))
    (app-send app (key :down) :wait t)
    (is (= 1 (rt-counter-count (app-state app))))))

(test events-from-the-source-are-handled
  (let ((events (make-queue-event-source)))
    (with-test-app (app 'rt-counter :events events)
      (queue-event-source-push events (key #\+))
      (queue-event-source-push events (key #\+))
      (is (wait-for (lambda () (= 2 (rt-counter-count (app-state app)))))))))

(test update-can-quit
  (let ((app (start-app 'rt-counter :backend (make-recording-backend 20 3))))
    (app-send app :quit-now)
    (is (wait-for (lambda () (not (app-running-p app)))))
    (is (eq :stopped (app-status app)))))

(test ctrl-c-quits-unless-disabled
  (let ((app (start-app 'rt-counter :backend (make-recording-backend 20 3))))
    (app-send app (key #\c :control))
    (is (wait-for (lambda () (not (app-running-p app))))))
  (with-test-app (app 'rt-counter :ctrl-c-quits nil)
    (app-send app (key #\c :control) :wait t)
    (is (app-running-p app))))

(test with-app-state-changes-state-safely
  (with-test-app (app 'rt-counter :refresh nil)
    (with-app-state ((state app))
      (setf (rt-counter-count state) 41))
    (app-wait-for-frame app)
    (is (equal "Count 41 ticks 0" (screen-line app 0)))
    (app-send app (key :up) :wait t)
    (is (= 42 (rt-counter-count (app-state app))))))

(test setting-the-state-replaces-it
  (with-test-app (app 'rt-counter)
    (setf (app-state app) (make-rt-counter :count 100))
    (is (equal "Count 100 ticks 0" (wait-for-line app 0 "Count 100" )))
    (reset-app app)
    (is (equal "Count 0 ticks 0" (wait-for-line app 0 "Count 0")))
    (is (rt-counter-init-ran (app-state app)))))

(test subscriptions-send-messages-on-a-timer
  (with-test-app (app 'rt-counter)
    (is (zerop (rt-counter-ticks (app-state app))))
    (with-app-state ((state app))
      (setf (rt-counter-init-ran state) :ticking))
    (is (wait-for (lambda () (>= (rt-counter-ticks (app-state app)) 3))))
    (with-app-state ((state app))
      (setf (rt-counter-init-ran state) t))
    (sleep 0.1)
    (let ((ticks (rt-counter-ticks (app-state app))))
      (sleep 0.1)
      (is (= ticks (rt-counter-ticks (app-state app)))))))

(test app-redraw-draws-a-frame
  (with-test-app (app 'rt-counter :refresh nil)
    (let ((frames (app-frame-count app)))
      (is (app-redraw app :wait t))
      (is (> (app-frame-count app) frames)))))

(test without-refresh-nothing-is-drawn-until-asked
  (with-test-app (app 'rt-counter :refresh nil)
    (app-redraw app :wait t)
    (let ((frames (app-frame-count app)))
      (sleep 0.15)
      (is (= frames (app-frame-count app))))))

(test run-app-runs-in-the-current-thread
  (let* ((events (make-queue-event-source (list (key #\+) (key #\+) (key #\q))))
         (app (run-app 'rt-counter :backend (make-recording-backend 20 3) :events events
                                   :refresh nil)))
    (is (eq :stopped (app-status app)))
    (is (= 2 (rt-counter-count (app-state app))))
    (is (not (member app (list-apps))))))

(test a-burst-of-events-is-drawn-once
  (let* ((events (make-queue-event-source
                  (append (loop repeat 100 collect (key #\+)) (list (key #\q)))))
         (app (run-app 'rt-counter :backend (make-recording-backend 20 3) :events events
                                   :refresh nil)))
    (is (= 100 (rt-counter-count (app-state app))))
    (is (< (app-frame-count app) 10))))

(test view-and-update-functions-can-be-given
  (let ((calls '()))
    (flet ((view (state frame)
             (declare (ignore state))
             (render-widget frame "custom view" (frame-area frame)))
           (update (state message)
             (declare (ignore state))
             (push message calls)))
      (with-test-app (app 'rt-counter :view #'view :update #'update)
        (is (equal "custom view" (wait-for-line app 0 "custom view")))
        (app-send app :hello :wait t)
        (is (equal '(:hello) calls))))))

(test current-app-follows-the-registry
  (let ((first (start-app 'rt-counter :backend (make-recording-backend 20 3)))
        (second nil))
    (unwind-protect
         (progn
           (setf second (start-app 'rt-counter :backend (make-recording-backend 20 3)))
           (is (eq second *current-app*))
           (stop-app second)
           (is (eq first *current-app*)))
      (stop-all-apps))
    (is (null (list-apps)))))
