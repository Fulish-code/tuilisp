;;;; app/loop.lisp
;;;;
;;;; The application loop and RUN-APP, START-APP and STOP-APP.
;;;;
;;;; One turn of the loop does, in order: hand the queued messages to APP-UPDATE; start the timers
;;;; that APP-SUBSCRIPTIONS asks for; draw a frame if something changed or the refresh interval has
;;;; passed; wait for an input event for a short time and hand it to APP-UPDATE. Drawing again
;;;; every refresh interval even when nothing changed is what makes hot reloading immediate: a
;;;; redefined view shows up on the next refresh without a key press. The terminal only receives
;;;; the cells that differ, so a refresh of an unchanged screen writes nothing.
;;;;
;;;; The view and update functions are called through their generic functions (or symbols) on every
;;;; call; nothing captures a closure over them.

(in-package #:tuilisp-app)

(defun now-seconds ()
  (/ (float (get-internal-real-time) 1d0) internal-time-units-per-second))

;;; Messages

(defun request-stop (app)
  (setf (app-stop-requested app) t))

(defun call-update (app message)
  "Call the update of APP with MESSAGE under the lock. An error is recorded and the message is
dropped (restart SKIP-MESSAGE), unless the error policy is :DEBUGGER. Returns what update returned."
  (restart-case
      (bt:with-recursive-lock-held ((app-lock app))
        (handler-bind ((error (lambda (condition)
                                (when (eq (app-error-policy app) :panel)
                                  (record-failure app :update condition message)
                                  (invoke-restart 'skip-message)))))
          (let ((state (%app-state app))
                (function (app-update-function app)))
            (if function
                (funcall function state message)
                (app-update state message)))))
    (skip-message ()
      :report "Ignore this message and go on."
      nil)))

(defun dispatch-message (app message)
  "Handle one event or message: key releases are ignored, Ctrl+C quits if the application lets
it, everything else goes to the update function. The screen is redrawn after it."
  (cond ((and (key-event-p message) (eq (key-event-kind message) :release)) nil)
        ((and (app-ctrl-c-quits app) (key-event-matches-p message #\c :control))
         (request-stop app))
        (t (when (eq (call-update app message) :quit)
             (request-stop app))))
  (setf (app-redraw-requested app) t))

(defun process-queue (app)
  (dolist (message (take-messages app))
    (dispatch-message app message)
    (incf (app-processed app))))

;;; Timers

(defun current-subscriptions (app)
  (handler-case (bt:with-recursive-lock-held ((app-lock app))
                  (app-subscriptions (%app-state app)))
    (error (condition)
      (record-failure app :subscriptions condition nil)
      '())))

(defun run-timers (app)
  "Keep the timers of APP as APP-SUBSCRIPTIONS says and send the messages of the ones that are due."
  (let ((now (now-seconds))
        (old (app-timers app)))
    (setf (app-timers app)
          (loop for (seconds message) in (current-subscriptions app)
                for key = (cons seconds message)
                for entry = (assoc key old :test #'equal)
                collect (cons key (if entry (cdr entry) (+ now seconds)))))
    (dolist (entry (app-timers app))
      (when (>= now (cdr entry))
        (setf (cdr entry) (+ now (car (car entry))))
        (dispatch-message app (cdr (car entry)))))))

;;; Frames

(defun apply-policy (policy condition default-restart)
  "Apply POLICY to CONDITION: a function is called with it and may invoke a restart; if it returns,
or POLICY is another keyword, DEFAULT-RESTART is invoked."
  (when (functionp policy)
    (funcall policy condition))
  (invoke-restart default-restart))

(defun view-handler (app too-small)
  "The handler for errors in the view: a function of one condition. TOO-SMALL is a cell that
receives the TERMINAL-TOO-SMALL condition when there is one."
  (lambda (condition)
    (typecase condition
      (terminal-too-small
       (let ((policy (app-too-small-policy app)))
         (setf (car too-small) condition)
         (case policy
           (:use-minimum (invoke-restart 'use-minimum-size))
           (:signal nil)
           (t (apply-policy policy condition 'wait-for-resize)))))
      (widget-render-error
       (let ((policy (app-widget-error-policy app)))
         (unless (eq policy :signal)
           (record-failure app :widget (widget-render-error-cause condition)
                           (type-of (widget-render-error-widget condition)))
           (case policy
             (:skip (invoke-restart 'skip-widget))
             (t (apply-policy policy condition 'render-placeholder))))))
      (t
       (when (eq (app-error-policy app) :panel)
         (record-failure app :view condition nil)
         (invoke-restart 'show-error-panel condition))))))

(defun call-view (app frame)
  (let ((state (%app-state app))
        (function (app-view-function app))
        (*render-guard* t))
    (if function
        (funcall function state frame)
        (app-view state frame))))

(defun render-state (app frame)
  "Draw the state of APP into FRAME: the view if the terminal is big enough, a message if it is
not, a panel with the error if the view fails."
  (let ((too-small (list nil))
        (buffer (frame-buffer frame))
        (area (frame-area frame)))
    (restart-case
        (handler-bind ((error (view-handler app too-small)))
          (let* ((minimum (app-minimum-size (%app-state app)))
                 (usable (if minimum
                             (require-minimum-size area (first minimum) (second minimum))
                             area)))
            (if usable
                (call-view app frame)
                (render-too-small-message buffer area (car too-small)))))
      (show-error-panel (condition)
        :report "Draw the error in place of the interface and go on."
        (render-error-panel buffer area condition :title "Error in the view"
                            :hint "Redefine the view and this panel goes away by itself. (app-errors) has the condition.")))))

(defun draw-frame (app)
  "Draw one frame of APP. Failures of the terminal itself are recorded and counted."
  (bt:with-recursive-lock-held ((app-lock app))
    (setf (app-redraw-requested app) nil)
    (draw (app-terminal app) (lambda (frame) (render-state app frame)))
    (incf (app-frame-count app))))

;;; The loop

(defun poll-timeout (app last-frame)
  "How long to wait for input: until the next timer or refresh, but at most the poll interval so
that messages from the REPL are not kept waiting."
  (let ((now (now-seconds))
        (timeout (app-poll-interval app)))
    (when (app-refresh-interval app)
      (setf timeout (min timeout (- (+ last-frame (app-refresh-interval app)) now))))
    (dolist (entry (app-timers app))
      (setf timeout (min timeout (- (cdr entry) now))))
    (max timeout 0.001d0)))

(defconstant +event-batch+ 256
  "The most events that are handled between two frames.")

(defun drain-events (app events)
  "Handle the events that are already waiting, so that a burst of them (a paste, a held key, the
mouse being dragged) costs one frame instead of one frame each. Stops after +EVENT-BATCH+ events or
a twentieth of a second, to keep the screen moving when the input never ends."
  (let ((deadline (+ (now-seconds) 0.05d0)))
    (loop repeat +event-batch+
          until (or (app-stop-requested app) (>= (now-seconds) deadline))
          ;; a closed source is left for the next turn of the loop to report
          for event = (handler-case (poll-event events 0)
                        (event-source-closed () nil))
          while event
          do (dispatch-message app event))))

(defun app-loop (app terminal events)
  (declare (ignore terminal))
  (let ((last-frame 0d0)
        (frame-failures 0))
    (loop
      (process-queue app)
      (run-timers app)
      (when (app-stop-requested app)
        (return))
      (when (or (app-redraw-requested app)
                (and (app-refresh-interval app)
                     (>= (- (now-seconds) last-frame) (app-refresh-interval app))))
        (handler-case (progn (draw-frame app)
                             (setf frame-failures 0))
          (error (condition)
            (when (eq (app-error-policy app) :debugger) (error condition))
            (record-failure app :frame condition nil)
            (when (> (incf frame-failures) 50)
              (error "The terminal failed to draw 50 frames in a row: ~A" condition))))
        (setf last-frame (now-seconds)))
      (let* ((timeout (poll-timeout app last-frame))
             (started (now-seconds))
             (event (poll-event events timeout)))
        (cond (event (dispatch-message app event)
                     (drain-events app events))
              ;; A source that does not wait (a queue in a test) returns at once.
              (t (let ((left (- timeout (- (now-seconds) started))))
                   (when (> left 0.001d0)
                     (sleep left)))))))))

(defun call-with-app-terminal (app function)
  "Call FUNCTION with a terminal and an event source for APP: over the backend that was given or on
the real console."
  (let ((backend (app-backend app))
        (options (app-terminal-options app))
        (viewport (app-viewport app)))
    (if backend
        (with-terminal (terminal backend :viewport viewport)
          (funcall function terminal (or (app-events app) (make-queue-event-source))))
        (tuilisp-ansi:with-ansi-terminal (terminal :events events :viewport viewport
                                                   :mouse (getf options :mouse)
                                                   :paste (getf options :paste)
                                                   :focus (getf options :focus))
          (funcall function terminal events)))))

(defun run-loop (app)
  "Run APP in the current thread until it stops. Used by RUN-APP and START-APP."
  (setf (app-thread app) (bt:current-thread)
        (app-status app) :starting
        (app-stop-requested app) nil)
  (register-app app)
  (let ((failed nil))
    (unwind-protect
         (handler-case
             (call-with-app-terminal
              app
              (lambda (terminal events)
                (setf (app-terminal app) terminal)
                (restart-case
                    (progn
                      (restart-case
                          (bt:with-recursive-lock-held ((app-lock app))
                            (handler-bind ((error (lambda (condition)
                                                    (when (eq (app-error-policy app) :panel)
                                                      (record-failure app :init condition nil)
                                                      (invoke-restart 'skip-message)))))
                              (app-init (%app-state app))))
                        (skip-message () :report "Go on without finishing the initialisation." nil))
                      (setf (app-status app) :running)
                      (app-loop app terminal events))
                  (restore-terminal ()
                    :report "Leave the application and restore the terminal."
                    nil))))
           (event-source-closed () nil)
           (error (condition)
             (when (eq (app-error-policy app) :debugger) (error condition))
             (setf failed t
                   (app-start-error app) condition)
             (record-failure app :loop condition nil)))
      (setf (app-status app) (if failed :failed :stopped)
            (app-terminal app) nil)
      (unregister-app app)))
  app)

(defun make-app-object (state keys)
  (destructuring-bind (&key name backend events viewport view update refresh poll too-small
                         widget-errors errors (ctrl-c-quits t) mouse paste focus
                       &allow-other-keys)
      keys
    (let ((state (if (symbolp state) (make-instance state) state)))
      (make-instance 'app
                     :name (or name (class-name (class-of state)))
                     :state state :backend backend :events events
                     :viewport (or viewport :fullscreen)
                     :view view :update update
                     :refresh (if (member :refresh keys) refresh 0.1)
                     :poll (or poll 0.05)
                     :too-small (or too-small :wait)
                     :widget-errors (or widget-errors :placeholder)
                     :errors (or errors :panel)
                     :ctrl-c-quits ctrl-c-quits
                     :terminal-options (list :mouse mouse :paste paste :focus focus)))))

(defun run-app (state &rest keys &key name backend events viewport view update refresh poll
                                      too-small widget-errors errors (ctrl-c-quits t) mouse paste
                                      focus)
  "Run an application in the current thread, until it quits, and return the APP object. STATE is
the state, an object of a class made by DEFINE-APP, or the name of that class. By default the
application takes the terminal; BACKEND (a backend such as a test backend) and EVENTS (an event
source) replace that.

The keywords:
  :NAME           the name in LIST-APPS (the name of the state class)
  :VIEW, :UPDATE  a function or a symbol called with (STATE FRAME) or (STATE MESSAGE) instead of the
                  generic functions APP-VIEW and APP-UPDATE; a symbol is looked up at every call
  :REFRESH        seconds between frames when nothing happens, 0.1; NIL draws only when something
                  changed or APP-REDRAW is called
  :POLL           the longest wait for an event, 0.05; messages from APP-SEND wait at most that long
  :TOO-SMALL      what to do when the terminal is smaller than APP-MINIMUM-SIZE: :WAIT (show a
                  message; the default), :USE-MINIMUM (draw clipped), :SIGNAL (let the handlers
                  of the program decide) or a function of the condition
  :WIDGET-ERRORS  for a WIDGET-RENDER-ERROR: :PLACEHOLDER (a red box; default), :SKIP, :SIGNAL or a
                  function of the condition
  :ERRORS         for other errors: :PANEL (record, show a panel, go on; default) or :DEBUGGER
                  (signal them, with the restarts SKIP-MESSAGE, SHOW-ERROR-PANEL and
                  RESTORE-TERMINAL)
  :CTRL-C-QUITS   true by default
  :MOUSE :PASTE :FOCUS   ask the real terminal to report those events
  :VIEWPORT       as for MAKE-TERMINAL"
  (declare (ignore name backend events viewport view update refresh poll too-small widget-errors
                   errors ctrl-c-quits mouse paste focus))
  (run-loop (make-app-object state keys)))

(defun start-app (state &rest keys &key (timeout 10) &allow-other-keys)
  "Like RUN-APP, but the loop runs in a new thread, and this returns the APP object as soon as the
terminal is ready (or signals the error that stopped it from starting). The REPL is free, so the
application can be inspected and changed while it runs: see APP-STATE, APP-SEND, INSPECT-APP."
  (let* ((app (make-app-object state keys))
         (thread (bt:make-thread
                  (lambda ()
                    (handler-case (run-loop app)
                      (error (condition)
                        (setf (app-start-error app) condition
                              (app-status app) :failed))))
                  :name (format nil "TUILISP ~A" (app-name app)))))
    (setf (app-thread app) thread)
    (unless (wait-until (lambda () (member (app-status app) '(:running :stopped :failed)))
                        timeout)
      (error "The application ~A did not start in ~A seconds." (app-name app) timeout))
    (when (and (eq (app-status app) :failed) (app-start-error app))
      (error (app-start-error app)))
    app))

(defun stop-app (app &key (timeout 5) force)
  "Ask APP to stop, wait for its loop to end (at most TIMEOUT seconds) and return it. The terminal is
restored by the loop as it ends. With FORCE, a loop that is still alive after the wait, stuck in a
view or an update that never returns, has its thread destroyed, which is a last resort."
  (let ((app (current-app app)))
    (request-stop app)
    (unless (eq (app-thread app) (bt:current-thread))
      (unless (wait-until (lambda () (not (app-thread-alive-p app))) timeout)
        (when force
          (bt:destroy-thread (app-thread app))
          (wait-until (lambda () (not (app-thread-alive-p app))) 1))))
    app))

(defun stop-all-apps ()
  "Stop every application that runs."
  (mapc #'stop-app (list-apps))
  nil)
