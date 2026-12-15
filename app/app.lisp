;;;; app/app.lisp
;;;;
;;;; The running application: its state, the message queue, the lock, the errors and the registry
;;;; of the applications that run.
;;;;
;;;; Threads and locks. The application loop runs in one thread (the thread of RUN-APP, or a new
;;;; one for START-APP). It holds the application lock while it updates the state and while it draws
;;;; a frame; everything else it does, waiting for input included, is outside the lock. Code at
;;;; the REPL has two safe ways to change the state:
;;;;
;;;;   (app-send app message)                      queue a message; the loop calls APP-UPDATE
;;;;   (with-app-state ((state app)) ...)          run code with the lock held
;;;;
;;;; Changing the state without either is allowed, since it is only an object, but a frame that
;;;; is being drawn can then see it half changed.

(in-package #:tuilisp-app)

(defvar *apps* '()
  "The applications that have been started and not stopped, newest first.")

(defvar *apps-lock* (bt:make-lock "tuilisp apps"))

(defvar *current-app* nil
  "The application that was started last and still runs: the one the REPL functions use when they
are not given another. You can set it.")

(defstruct (app-failure (:constructor make-app-failure (kind condition description time))
                        (:copier nil))
  "An error the application loop caught instead of dying: KIND is :UPDATE, :VIEW, :WIDGET,
:SUBSCRIPTIONS, :FRAME or :LOOP, CONDITION the error, DESCRIPTION what was being done (the message
for :UPDATE) and COUNT how many times in a row the same thing failed."
  kind condition description time (count 1))

(defun app-failure-message (failure)
  "The report of the error of FAILURE as a string."
  (condition-message (app-failure-condition failure)))

(defmethod print-object ((failure app-failure) stream)
  (print-unreadable-object (failure stream :type t)
    (format stream "~S ~S~@[ x~D~]" (app-failure-kind failure)
            (let ((*print-length* 3)) (app-failure-message failure))
            (and (> (app-failure-count failure) 1) (app-failure-count failure)))))

(defclass app ()
  ((name :initarg :name :accessor app-name)
   (state :initarg :state :accessor %app-state)
   (lock :initform (bt:make-recursive-lock "tuilisp app") :reader app-lock)
   (queue-lock :initform (bt:make-lock "tuilisp app queue") :reader app-queue-lock)
   (queue :initform '() :accessor app-queue)
   (sent :initform 0 :accessor app-sent)
   (processed :initform 0 :accessor app-processed)
   (thread :initform nil :accessor app-thread)
   (status :initform :created :accessor app-status
           :documentation ":CREATED, :STARTING, :RUNNING, :STOPPING, :STOPPED or :FAILED.")
   (stop-requested :initform nil :accessor app-stop-requested)
   (redraw-requested :initform t :accessor app-redraw-requested)
   (frame-count :initform 0 :accessor app-frame-count)
   (terminal :initform nil :accessor app-terminal)
   (backend :initarg :backend :initform nil :accessor app-backend)
   (events :initarg :events :initform nil :accessor app-events)
   (viewport :initarg :viewport :initform :fullscreen :accessor app-viewport)
   (terminal-options :initarg :terminal-options :initform '() :accessor app-terminal-options)
   (view-function :initarg :view :initform nil :accessor app-view-function)
   (update-function :initarg :update :initform nil :accessor app-update-function)
   (refresh-interval :initarg :refresh :initform 0.1 :accessor app-refresh-interval)
   (poll-interval :initarg :poll :initform 0.05 :accessor app-poll-interval)
   (too-small-policy :initarg :too-small :initform :wait :accessor app-too-small-policy)
   (widget-error-policy :initarg :widget-errors :initform :placeholder
                        :accessor app-widget-error-policy)
   (error-policy :initarg :errors :initform :panel :accessor app-error-policy)
   (ctrl-c-quits :initarg :ctrl-c-quits :initform t :accessor app-ctrl-c-quits)
   (errors :initform '() :accessor %app-errors)
   (start-error :initform nil :accessor app-start-error)
   (timers :initform '() :accessor app-timers
           :documentation "An alist of ((SECONDS . MESSAGE) . next due time)."))
  (:documentation "A TUILISP application that runs in a loop. Make one with START-APP or RUN-APP.
Its state, an object of the class defined with DEFINE-APP, is APP-STATE."))

(defmethod print-object ((app app) stream)
  (print-unreadable-object (app stream :type t)
    (format stream "~A ~(~S~) frames=~D~@[ errors=~D~]" (app-name app) (app-status app)
            (app-frame-count app)
            (let ((count (length (%app-errors app)))) (and (plusp count) count)))))

(defun app-p (object)
  (typep object 'app))

(defun app-running-p (app)
  "True if the loop of APP is running."
  (and (member (app-status app) '(:starting :running :stopping))
       (app-thread-alive-p app)))

(defun app-thread-alive-p (app)
  (let ((thread (app-thread app)))
    (if thread (bt:thread-alive-p thread) (member (app-status app) '(:starting :running)))))

(defun app-state (app)
  "The state of APP: the object of the class defined with DEFINE-APP, which is what the update and
view methods receive. Reading it is always safe; see WITH-APP-STATE to change it."
  (%app-state app))

(defun (setf app-state) (state app)
  "Replace the state of APP by STATE, which should be of the class that its methods are for, and
redraw. This takes the lock of the application, so it waits for a frame that is being drawn."
  (bt:with-recursive-lock-held ((app-lock app))
    (setf (%app-state app) state
          (app-redraw-requested app) t))
  state)

(defmacro with-app-state (((variable app)) &body body)
  "Run BODY with the application lock held and VARIABLE bound to the state of APP, then ask for a
redraw. The loop waits meanwhile: do not do anything slow in BODY."
  (let ((object (gensym "APP")))
    `(let ((,object ,app))
       (bt:with-recursive-lock-held ((app-lock ,object))
         (let ((,variable (%app-state ,object)))
           (declare (ignorable ,variable))
           (multiple-value-prog1 (progn ,@body)
             (setf (app-redraw-requested ,object) t)))))))

;;; Registry

(defun list-apps ()
  "The applications that are registered: started with START-APP or RUN-APP and not yet finished,
newest first."
  (bt:with-lock-held (*apps-lock*)
    (copy-list *apps*)))

(defun register-app (app)
  (bt:with-lock-held (*apps-lock*)
    (pushnew app *apps*)
    (setf *current-app* app)))

(defun unregister-app (app)
  (bt:with-lock-held (*apps-lock*)
    (setf *apps* (remove app *apps*))
    (when (eq *current-app* app)
      (setf *current-app* (first *apps*)))))

(defun find-app (name)
  "The registered application called NAME (a symbol or a string), or NIL. An application is
named after its state class unless START-APP got another :NAME."
  (find name (list-apps)
        :test (lambda (name app)
                (or (eq name (app-name app))
                    (and (stringp name) (string-equal name (string (app-name app))))))))

(defun current-app (&optional app)
  (or app *current-app* (error "There is no running application: start one with START-APP.")))

;;; Messages

(defun app-send (app message &key wait (timeout 5))
  "Queue MESSAGE for the loop of APP, which hands it to APP-UPDATE on its next turn, and return
immediately. A message can be an event, for example (KEY-EVENT #\\+) to type a key, or any object.
With WAIT, return only when the message has been processed and a frame has been drawn after it, or
TIMEOUT seconds have passed (then the value is NIL)."
  (let ((app (current-app app))
        (sequence 0))
    (bt:with-lock-held ((app-queue-lock app))
      (setf sequence (incf (app-sent app)))
      (setf (app-queue app) (nconc (app-queue app) (list message))))
    (if wait
        (and (wait-until (lambda () (or (>= (app-processed app) sequence)
                                        (not (app-running-p app))))
                         timeout)
             (app-wait-for-frame app :timeout timeout :request t))
        t)))

(defun take-messages (app)
  "Remove and return the queued messages of APP, oldest first."
  (bt:with-lock-held ((app-queue-lock app))
    (prog1 (app-queue app)
      (setf (app-queue app) '()))))

(defun wait-until (predicate timeout &optional (interval 0.005))
  "Call PREDICATE until it is true or TIMEOUT seconds have passed. Returns whether it was true."
  (let ((deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
    (loop
      (when (funcall predicate) (return t))
      (when (>= (get-internal-real-time) deadline) (return nil))
      (sleep interval))))

(defun app-redraw (app &key wait (timeout 5))
  "Ask the loop of APP to draw a frame now, instead of at its next refresh. With WAIT, return when
that frame is on the screen."
  (let ((app (current-app app)))
    (setf (app-redraw-requested app) t)
    (if wait (app-wait-for-frame app :timeout timeout) t)))

(defun app-wait-for-frame (app &key (timeout 5) request)
  "Wait until APP has drawn one more frame than when this was called, for at most TIMEOUT seconds.
With REQUEST, ask for that frame first. Returns whether it came."
  (let* ((app (current-app app))
         (count (app-frame-count app)))
    (when request (setf (app-redraw-requested app) t))
    (wait-until (lambda () (or (> (app-frame-count app) count)
                               (not (app-running-p app))))
                timeout)))

(defun reset-app (&optional app state)
  "Give APP a new state, STATE or a fresh instance of the class of the old one, call APP-INIT on
it and redraw. This is how to start over without restarting the program."
  (let* ((app (current-app app))
         (new (or state (make-instance (class-of (app-state app))))))
    (bt:with-recursive-lock-held ((app-lock app))
      (app-init new)
      (setf (%app-state app) new
            (app-redraw-requested app) t))
    app))

;;; The screen

(defun app-screen (&optional app)
  "The text on the screen of APP as a list of strings, one per row, as it was last drawn. It
works with any backend, which is handy where the application runs in another terminal."
  (let ((app (current-app app)))
    (bt:with-recursive-lock-held ((app-lock app))
      (let ((terminal (app-terminal app)))
        (and terminal
             (> (app-frame-count app) 0)
             (buffer-row-strings (terminal-previous-buffer terminal)))))))

(defun app-screen-string (&optional app)
  "The screen of APP as one string, with a newline after each row."
  (format nil "~{~A~%~}" (mapcar (lambda (line) (string-right-trim " " line)) (app-screen app))))

;;; Errors

(defconstant +app-error-limit+ 20
  "How many errors an application keeps for inspection.")

(defun record-failure (app kind condition description)
  "Remember that the loop of APP caught CONDITION while doing DESCRIPTION. The same failure in a row
is counted instead of listed again."
  (bt:with-lock-held ((app-queue-lock app))
    (let ((previous (first (%app-errors app))))
      (if (and previous
               (eq kind (app-failure-kind previous))
               (equal description (app-failure-description previous))
               (equal (condition-message condition) (app-failure-message previous)))
          (progn (incf (app-failure-count previous))
                 (setf (app-failure-condition previous) condition
                       (app-failure-time previous) (get-universal-time)))
          (progn (push (make-app-failure kind condition description (get-universal-time))
                       (%app-errors app))
                 (when (> (length (%app-errors app)) +app-error-limit+)
                   (setf (%app-errors app) (subseq (%app-errors app) 0 +app-error-limit+))))))))

(defun app-errors (&optional app)
  "The errors the loop of APP caught, newest first, as APP-FAILURE objects. The condition objects
are kept, so you can inspect them."
  (copy-list (%app-errors (current-app app))))

(defun app-last-error (&optional app)
  "The newest error of APP, an APP-FAILURE, or NIL."
  (first (%app-errors (current-app app))))

(defun app-clear-errors (&optional app)
  "Forget the errors of APP."
  (setf (%app-errors (current-app app)) '())
  nil)
