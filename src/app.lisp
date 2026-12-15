;;;; src/app.lisp
;;;;
;;;; The application pattern: state, update and view, after The Elm Architecture. It is a set of
;;;; generic functions and one macro, so that it needs no loop and no threads and stays in the
;;;; portable core. The loop that runs it, with a thread, a message queue and hot reloading, is the
;;;; system tuilisp-app.
;;;;
;;;;   (define-app counter
;;;;       ((count 0))
;;;;     (:update (state message)
;;;;       (key-case message
;;;;         (#\q :quit)
;;;;         ((:up #\+) (incf count))))
;;;;     (:view (state frame)
;;;;       (render-widget frame (format nil "Count: ~D" count) (frame-area frame))))
;;;;
;;;; The state is an instance of the class that DEFINE-APP defines. UPDATE receives it and a
;;;; message (an input event, or anything sent to the application) and changes it; if it returns
;;;; :QUIT the application ends. VIEW draws a frame from the state and must not change it. Both
;;;; are methods of generic functions, so redefining them takes effect on the next call.

(in-package #:tuilisp)

(defclass model (described-object)
  ()
  (:documentation "The base class of the state classes made by DEFINE-APP."))

(defgeneric app-init (state)
  (:documentation "Called once with the state of an application before the first frame, to set
it up. The value is ignored.")
  (:method (state)
    (declare (ignore state))
    nil))

(defgeneric app-update (state message)
  (:documentation "Change STATE as MESSAGE says. MESSAGE is an event (a key, mouse, resize, paste
or focus event) or any object sent to the application. Return :QUIT to end the application; any
other value is ignored.")
  (:method (state message)
    (declare (ignore state message))
    nil))

(defgeneric app-view (state frame)
  (:documentation "Draw STATE into FRAME. It is called for every frame and has to leave STATE as it
is.")
  (:method (state frame)
    (declare (ignore frame))
    (error "There is no view for ~S: define one with (:VIEW (STATE FRAME) ...) in DEFINE-APP, or a method of APP-VIEW."
           state)))

(defgeneric app-minimum-size (state)
  (:documentation "The smallest terminal the view of STATE can be drawn in, as (WIDTH HEIGHT), or
NIL if there is none. A smaller terminal signals TERMINAL-TOO-SMALL, see REQUIRE-MINIMUM-SIZE.")
  (:method (state)
    (declare (ignore state))
    nil))

(defgeneric app-subscriptions (state)
  (:documentation "The timers that STATE wants, as a list of (SECONDS MESSAGE): the message is sent
to the application every SECONDS. It is asked again after every message, so it can depend on the
state.")
  (:method (state)
    (declare (ignore state))
    '()))

(defmacro define-app (name slots &body options)
  "Define the state class NAME with SLOTS (as in DEFINE-WIDGET: SLOT or (SLOT DEFAULT :DOC string
:TYPE type)), a constructor MAKE-NAME and the methods of the application protocol. OPTIONS are

  (:INIT (STATE) form...)              the method of APP-INIT
  (:UPDATE (STATE MESSAGE) form...)    the method of APP-UPDATE
  (:VIEW (STATE FRAME) form...)        the method of APP-VIEW
  (:MINIMUM-SIZE WIDTH HEIGHT)         the minimum size of the terminal, two numbers or
                                       variables; or write (:MINIMUM-SIZE (STATE) form...) for a
                                       method of APP-MINIMUM-SIZE that returns a list
  (:SUBSCRIPTIONS (STATE) form...)     the method of APP-SUBSCRIPTIONS
  (:INCLUDE class...) and (:DOCUMENTATION \"...\").

The slots are variables inside the forms, as in DEFINE-WIDGET. Evaluating the form again redefines
the class and the methods and updates the state of a running application; a method that an older
definition had and the new one lacks stays defined."
  (let* ((slot-names (mapcar #'slot-spec-name slots))
         (includes (or (loop for option in options when (eq (first option) :include) append (rest option))
                       '(model)))
         (documentation (second (assoc :documentation options)))
         (constructor (intern (format nil "MAKE-~A" (symbol-name name))
                              (or (symbol-package name) *package*))))
    (dolist (option options)
      (unless (member (first option) '(:init :update :view :minimum-size :subscriptions :include
                                       :documentation))
        (error "Unknown DEFINE-APP option ~S." (first option))))
    (flet ((method-form (generic parameters body)
             (let ((state (first parameters)))
               `(defmethod ,generic ((,state ,name) ,@(rest parameters))
                  (declare (ignorable ,state ,@(rest parameters)))
                  (with-slots ,slot-names ,state
                    ,@body)))))
      `(progn
         (defclass ,name ,includes
           ,(mapcar (lambda (spec) (slot-definition-form name spec)) slots)
           ,@(when documentation `((:documentation ,documentation))))
         (defmethod declared-slot-names append ((object ,name))
           ',slot-names)
         (defun ,constructor (&rest initargs &key &allow-other-keys)
           ,(format nil "Make the state of a ~(~A~) application. The keywords are its slots: ~{~(~A~)~^ ~}."
                    name slot-names)
           (apply #'make-instance ',name initargs))
         ,@(loop for option in options
                 for (key . rest) = option
                 append (ecase key
                          ((:include :documentation) '())
                          (:init (list (method-form 'app-init (first rest) (rest rest))))
                          (:update (list (method-form 'app-update (first rest) (rest rest))))
                          (:view (list (method-form 'app-view (first rest) (rest rest))))
                          (:subscriptions
                           (list (method-form 'app-subscriptions (first rest) (rest rest))))
                          (:minimum-size
                           (if (listp (first rest))
                               (list (method-form 'app-minimum-size (first rest) (rest rest)))
                               (list (method-form 'app-minimum-size (list (gensym "STATE"))
                                                  (list `(list ,@rest))))))))
         ',name))))

;;; Keys

(defun key-event-matches-p (event code &rest modifiers)
  "True if EVENT is a key press or repeat of CODE with exactly these MODIFIERS held, apart from
shift, which only matters if it is one of them (a capital letter arrives as the character with or
without it, depending on the terminal)."
  (and (key-event-p event)
       (not (eq (key-event-kind event) :release))
       (eql (key-event-code event) code)
       (let ((wanted (ensure-key-modifiers modifiers))
             (shift (ensure-key-modifiers :shift)))
         (and (= (logandc2 wanted shift) (logandc2 (key-event-modifiers event) shift))
              (or (not (logtest wanted shift))
                  (logtest (key-event-modifiers event) shift))))))

(defparameter *key-case-modifiers*
  '(:shift :alt :control :ctrl :super :hyper :meta)
  "The keywords that start a modified key in KEY-CASE.")

(defun key-case-test (variable key)
  "The form that tests whether the key event in VARIABLE is KEY, a code or (MODIFIER... CODE)."
  (if (and (consp key) (member (first key) *key-case-modifiers*))
      (let ((modifiers (mapcar (lambda (m) (if (eq m :ctrl) :control m)) (butlast key))))
        `(key-event-matches-p ,variable ,(car (last key)) ,@modifiers))
      `(key-event-matches-p ,variable ,key)))

(defmacro key-case (event &body clauses)
  "Run the first clause whose keys match EVENT, a key press. A clause is (KEYS form...), where KEYS
is a key or a list of keys, a key being a key code (a character or a keyword such as :UP) or a
list of modifiers and a code, (:CONTROL #\\c) or (:ALT :SHIFT :LEFT). The clause with T or
OTHERWISE as keys runs for any event that no clause matched, including events that are not keys.
Without it, the value is NIL then.

  (key-case message
    ((#\\q (:control #\\c)) :quit)
    ((:up #\\+) (incf count))
    (:down (decf count)))"
  (let ((variable (gensym "EVENT")))
    `(let ((,variable ,event))
       (cond ,@(loop for (keys . body) in clauses
                     collect (if (member keys '(t otherwise))
                                 `(t ,@body)
                                 `((or ,@(mapcar (lambda (key) (key-case-test variable key))
                                                 (if (and (consp keys)
                                                          (not (member (first keys) *key-case-modifiers*)))
                                                     keys
                                                     (list keys))))
                                   ,@body)))))))
