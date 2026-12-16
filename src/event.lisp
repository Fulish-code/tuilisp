;;;; src/event.lisp
;;;;
;;;; Input events and the event source protocol. Every backend turns what its platform reports
;;;; (bytes from a terminal, records from a console, messages from a window system) into the
;;;; values defined here. Ratatui leaves this to crossterm; the shapes follow crossterm's events.
;;;;
;;;; Key codes are a character, one of :ENTER :TAB :BACKTAB :BACKSPACE :ESCAPE :LEFT :RIGHT :UP
;;;; :DOWN :HOME :END :PAGE-UP :PAGE-DOWN :INSERT :DELETE, or (:F n) for a function key.

(in-package #:tuilisp)

;;; Key modifiers

(defparameter *key-modifier-bits*
  '((:shift . #b000001)
    (:alt . #b000010)
    (:control . #b000100)
    (:super . #b001000)
    (:hyper . #b010000)
    (:meta . #b100000))
  "Key modifier names and their bits; the same bits as the kitty keyboard protocol.")

(defconstant +all-key-modifiers+ #b111111
  "The bit mask with the bits of every key modifier set.")

(defun ensure-key-modifiers (designator)
  "Turn a key modifier designator into a bit mask: an integer, a modifier keyword or a list of
them."
  (etypecase designator
    (null 0)
    (integer (logand designator +all-key-modifiers+))
    (keyword (or (cdr (assoc designator *key-modifier-bits*))
                 (error "Unknown key modifier ~S. Known modifiers: ~{~S~^ ~}."
                        designator (mapcar #'car *key-modifier-bits*))))
    (list (reduce #'logior designator :key #'ensure-key-modifiers :initial-value 0))))

(defun key-modifiers (&rest designators)
  "The mask of the key modifiers in DESIGNATORS: (KEY-MODIFIERS :CONTROL :ALT)."
  (ensure-key-modifiers designators))

(defun key-modifier-names (mask)
  "The list of modifier keywords set in MASK."
  (loop for (name . bit) in *key-modifier-bits*
        when (logtest bit mask) collect name))

(defun has-key-modifier-p (mask designator)
  "True if every modifier in DESIGNATOR is set in MASK."
  (let ((wanted (ensure-key-modifiers designator)))
    (= wanted (logand wanted mask))))

;;; Events

(deftype key-code ()
  "A character, a keyword for a named key, or (:F n) for a function key."
  '(or character keyword (cons (eql :f) (cons (integer 1) null))))

(deftype key-kind ()
  "What happened to a key: :PRESS, :REPEAT or :RELEASE."
  '(member :press :repeat :release))

(deftype mouse-kind ()
  "What a mouse event is: :DOWN, :UP, :DRAG, :MOVED, :SCROLL-UP, :SCROLL-DOWN, :SCROLL-LEFT or
  :SCROLL-RIGHT."
  '(member :down :up :drag :moved :scroll-up :scroll-down :scroll-left :scroll-right))

(defstruct (key-event (:constructor %key-event (code modifiers kind))
                      (:copier nil)
                      (:predicate key-event-p))
  "A key press, repeat or release."
  (code nil :type key-code :read-only t)
  (modifiers 0 :type (unsigned-byte 8) :read-only t)
  (kind :press :type key-kind :read-only t))

(defun key-event (code &key (modifiers 0) (kind :press))
  "A key event. MODIFIERS is a key modifier designator (see KEY-MODIFIERS); KIND is :PRESS,
:REPEAT or :RELEASE."
  (%key-event code (ensure-key-modifiers modifiers) kind))

(defstruct (mouse-event (:constructor %mouse-event (kind button column row modifiers))
                        (:copier nil)
                        (:predicate mouse-event-p))
  "A mouse event at a 0-based cell. KIND is one of :DOWN :UP :DRAG :MOVED :SCROLL-UP :SCROLL-DOWN
:SCROLL-LEFT :SCROLL-RIGHT; BUTTON is :LEFT, :MIDDLE, :RIGHT or another keyword for the buttons
that go with :DOWN, :UP and :DRAG, and NIL for the other kinds."
  (kind :down :type mouse-kind :read-only t)
  (button nil :type (or null keyword) :read-only t)
  (column 0 :type (integer 0) :read-only t)
  (row 0 :type (integer 0) :read-only t)
  (modifiers 0 :type (unsigned-byte 8) :read-only t))

(defun mouse-event (kind button column row &key (modifiers 0))
  "A mouse event; see MOUSE-EVENT for the arguments."
  (%mouse-event kind button column row (ensure-key-modifiers modifiers)))

(defstruct (resize-event (:constructor resize-event (columns rows))
                         (:copier nil)
                         (:predicate resize-event-p))
  "The screen is now COLUMNS by ROWS cells."
  (columns 0 :type (integer 0) :read-only t)
  (rows 0 :type (integer 0) :read-only t))

(defstruct (paste-event (:constructor paste-event (text))
                        (:copier nil)
                        (:predicate paste-event-p))
  "Text pasted by the user, delivered as one piece."
  (text "" :type string :read-only t))

(defstruct (focus-event (:constructor focus-event (gained-p))
                        (:copier nil)
                        (:predicate focus-event-p))
  "The terminal window gained (GAINED-P true) or lost focus."
  (gained-p nil :read-only t))

(deftype event ()
  "An event that an event source delivers: a KEY-EVENT, MOUSE-EVENT, RESIZE-EVENT, PASTE-EVENT or
  FOCUS-EVENT."
  '(or key-event mouse-event resize-event paste-event focus-event))

(defun event-p (object)
  "True if OBJECT is an event: a key, mouse, resize, paste or focus event."
  (typep object 'event))

(defun event= (a b)
  "True if the events A and B are of the same type and hold the same values. Unlike EQUALP,
it tells #\\a from #\\A."
  (typecase a
    (key-event (and (key-event-p b)
                    (equal (key-event-code a) (key-event-code b))
                    (= (key-event-modifiers a) (key-event-modifiers b))
                    (eq (key-event-kind a) (key-event-kind b))))
    (mouse-event (and (mouse-event-p b)
                      (eq (mouse-event-kind a) (mouse-event-kind b))
                      (eq (mouse-event-button a) (mouse-event-button b))
                      (= (mouse-event-column a) (mouse-event-column b))
                      (= (mouse-event-row a) (mouse-event-row b))
                      (= (mouse-event-modifiers a) (mouse-event-modifiers b))))
    (resize-event (and (resize-event-p b)
                       (= (resize-event-columns a) (resize-event-columns b))
                       (= (resize-event-rows a) (resize-event-rows b))))
    (paste-event (and (paste-event-p b)
                      (string= (paste-event-text a) (paste-event-text b))))
    (focus-event (and (focus-event-p b)
                      (eq (and (focus-event-gained-p a) t) (and (focus-event-gained-p b) t))))
    (t nil)))

(defmethod print-object ((event key-event) stream)
  (with-debug-output (event stream)
    (format stream "~S ~S ~S" (key-event-code event)
            (key-modifier-names (key-event-modifiers event)) (key-event-kind event))))

(defmethod print-object ((event mouse-event) stream)
  (with-debug-output (event stream)
    (format stream "~S ~S ~D ~D ~S" (mouse-event-kind event) (mouse-event-button event)
            (mouse-event-column event) (mouse-event-row event)
            (key-modifier-names (mouse-event-modifiers event)))))

(defmethod print-object ((event resize-event) stream)
  (with-debug-output (event stream)
    (format stream "~Dx~D" (resize-event-columns event) (resize-event-rows event))))

(defmethod print-object ((event paste-event) stream)
  (with-debug-output (event stream)
    (format stream "~S" (paste-event-text event))))

(defmethod print-object ((event focus-event) stream)
  (with-debug-output (event stream)
    (write-string (if (focus-event-gained-p event) ":GAINED" ":LOST") stream)))

;;; Event sources

(define-condition event-source-closed (error)
  ((source :initarg :source :reader event-source-closed-source))
  (:report (lambda (condition stream)
             (format stream "The event source ~S has no more input."
                     (event-source-closed-source condition))))
  (:documentation "Signalled when an event source can never deliver another event, for example
because standard input was closed."))

(defgeneric poll-event (source &optional timeout)
  (:documentation "The next event from SOURCE, or NIL if none arrives in time. TIMEOUT is in
seconds: 0 returns at once and NIL waits for as long as it takes."))

(defgeneric read-event (source)
  (:documentation "The next event from SOURCE, waiting for it if necessary.")
  (:method (source)
    (loop for event = (poll-event source nil)
          when event return event)))

(defstruct (queue-event-source (:constructor %make-queue-event-source (events))
                               (:copier nil)
                               (:predicate queue-event-source-p))
  "An event source that delivers a list of events given in advance, for tests and scripted
input. Polling an empty queue with no timeout would wait forever, so it signals
EVENT-SOURCE-CLOSED instead."
  (events '()))

(defun make-queue-event-source (&optional events)
  "A queue event source holding EVENTS."
  (%make-queue-event-source (copy-list events)))

(defun queue-event-source-push (source event)
  "Add EVENT at the end of the queue of SOURCE."
  (setf (queue-event-source-events source)
        (append (queue-event-source-events source) (list event)))
  event)

(defmethod poll-event ((source queue-event-source) &optional (timeout 0))
  (cond ((queue-event-source-events source) (pop (queue-event-source-events source)))
        ((null timeout) (error 'event-source-closed :source source))
        (t nil)))
