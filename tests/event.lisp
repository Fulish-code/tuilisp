;;;; tests/event.lisp
;;;;
;;;; Event structures, key modifiers, printing and the event source protocol.

(in-package #:tuilisp/tests)

(def-suite event-tests :in tuilisp)
(in-suite event-tests)

(defun events= (expected actual)
  "True if the lists EXPECTED and ACTUAL hold events that are EVENT= one by one."
  (and (= (length expected) (length actual))
       (every #'event= expected actual)))

(test key-modifiers-build-masks
  (is (= 0 (key-modifiers)))
  (is (= 1 (key-modifiers :shift)))
  (is (= 2 (key-modifiers :alt)))
  (is (= 4 (key-modifiers :control)))
  (is (= 8 (key-modifiers :super)))
  (is (= 16 (key-modifiers :hyper)))
  (is (= 32 (key-modifiers :meta)))
  (is (= 6 (key-modifiers :alt :control)))
  (is (= 6 (key-modifiers '(:alt :control))))
  (is (= 63 (key-modifiers :shift :alt :control :super :hyper :meta)))
  (is (= 63 +all-key-modifiers+))
  (is (= 5 (key-modifiers 4 :shift))))

(test key-modifiers-reject-unknown-names
  (signals error (key-modifiers :bold))
  (signals error (key-modifiers "shift")))

(test key-modifier-names-list-set-bits
  (is (equal '() (key-modifier-names 0)))
  (is (equal '(:shift :control) (key-modifier-names 5)))
  (is (equal '(:shift :alt :control :super :hyper :meta) (key-modifier-names 63)))
  (do-cases ((names) ('(:shift)) ('(:alt :super)) ('(:control :hyper :meta)))
    (is (equal names (key-modifier-names (apply #'key-modifiers names))))))

(test has-key-modifier-tests-every-modifier
  (is (has-key-modifier-p 6 :alt))
  (is (has-key-modifier-p 6 :control))
  (is (has-key-modifier-p 6 '(:alt :control)))
  (is (not (has-key-modifier-p 6 '(:alt :shift))))
  (is (not (has-key-modifier-p 0 :shift)))
  (is (has-key-modifier-p 0 '())))

(test key-event-defaults-and-accessors
  (let ((event (key-event #\a)))
    (is (key-event-p event))
    (is (eql #\a (key-event-code event)))
    (is (= 0 (key-event-modifiers event)))
    (is (eq :press (key-event-kind event))))
  (let ((event (key-event :up :modifiers '(:control :shift) :kind :release)))
    (is (eq :up (key-event-code event)))
    (is (= 5 (key-event-modifiers event)))
    (is (eq :release (key-event-kind event))))
  (is (equal '(:f 5) (key-event-code (key-event '(:f 5)))))
  (is (= 2 (key-event-modifiers (key-event #\x :modifiers 2)))))

(test key-event-checks-its-arguments
  (signals type-error (key-event "a"))
  (signals type-error (key-event '(:f 0)))
  (signals type-error (key-event #\a :kind :tap))
  (signals error (key-event #\a :modifiers :bold)))

(test mouse-event-accessors
  (let ((event (mouse-event :down :left 3 4 :modifiers :alt)))
    (is (mouse-event-p event))
    (is (eq :down (mouse-event-kind event)))
    (is (eq :left (mouse-event-button event)))
    (is (= 3 (mouse-event-column event)))
    (is (= 4 (mouse-event-row event)))
    (is (= 2 (mouse-event-modifiers event))))
  (is (null (mouse-event-button (mouse-event :scroll-up nil 0 0))))
  (signals type-error (mouse-event :click :left 0 0))
  (signals type-error (mouse-event :down :left -1 0)))

(test resize-paste-and-focus-events
  (let ((resize (resize-event 80 24)))
    (is (resize-event-p resize))
    (is (= 80 (resize-event-columns resize)))
    (is (= 24 (resize-event-rows resize))))
  (let ((paste (paste-event (format nil "one~%two"))))
    (is (paste-event-p paste))
    (is (string= (format nil "one~%two") (paste-event-text paste))))
  (is (focus-event-gained-p (focus-event t)))
  (is (not (focus-event-gained-p (focus-event nil))))
  (signals type-error (funcall (quote paste-event) 5)))

(test event-predicates-tell-types-apart
  (let ((events (list (key-event #\a) (mouse-event :moved nil 0 0) (resize-event 1 1)
                      (paste-event "") (focus-event t))))
    (is (every #'event-p events))
    (is (not (event-p 5)))
    (is (not (event-p nil)))
    (is (equal '(t nil nil nil nil) (mapcar #'key-event-p events)))
    (is (equal '(nil t nil nil nil) (mapcar #'mouse-event-p events)))
    (is (equal '(nil nil t nil nil) (mapcar #'resize-event-p events)))
    (is (equal '(nil nil nil t nil) (mapcar #'paste-event-p events)))
    (is (equal '(nil nil nil nil t) (mapcar #'focus-event-p events)))))

(test event=-compares-values
  (is (event= (key-event #\a) (key-event #\a)))
  (is (not (event= (key-event #\a) (key-event #\A))))
  (is (not (event= (key-event #\a) (key-event #\a :modifiers :alt))))
  (is (not (event= (key-event #\a) (key-event #\a :kind :release))))
  (is (event= (key-event '(:f 3)) (key-event (list :f 3))))
  (is (not (event= (key-event '(:f 3)) (key-event '(:f 4)))))
  (is (event= (mouse-event :down :left 1 2) (mouse-event :down :left 1 2)))
  (is (not (event= (mouse-event :down :left 1 2) (mouse-event :down :right 1 2))))
  (is (not (event= (mouse-event :down :left 1 2) (mouse-event :down :left 1 3))))
  (is (not (event= (mouse-event :down :left 1 2) (mouse-event :up :left 1 2))))
  (is (not (event= (mouse-event :down :left 1 2) (mouse-event :down :left 1 2 :modifiers :alt))))
  (is (event= (resize-event 3 4) (resize-event 3 4)))
  (is (not (event= (resize-event 3 4) (resize-event 4 3))))
  (is (event= (paste-event "x") (paste-event "x")))
  (is (not (event= (paste-event "x") (paste-event "X"))))
  (is (event= (focus-event t) (focus-event 5)))
  (is (not (event= (focus-event t) (focus-event nil))))
  (is (not (event= (key-event #\a) (paste-event "a"))))
  (is (not (event= 1 (key-event #\a)))))

(test events-print-the-same-everywhere
  (do-cases ((event text)
             ((key-event #\a) "#<KEY-EVENT #\\a NIL :PRESS>")
             ((key-event :up :modifiers '(:alt :control) :kind :repeat)
              "#<KEY-EVENT :UP (:ALT :CONTROL) :REPEAT>")
             ((key-event '(:f 12)) "#<KEY-EVENT (:F 12) NIL :PRESS>")
             ((mouse-event :drag :right 5 6 :modifiers :shift)
              "#<MOUSE-EVENT :DRAG :RIGHT 5 6 (:SHIFT)>")
             ((mouse-event :scroll-down nil 0 1) "#<MOUSE-EVENT :SCROLL-DOWN NIL 0 1 NIL>")
             ((resize-event 80 24) "#<RESIZE-EVENT 80x24>")
             ((paste-event "hi \"you\"") "#<PASTE-EVENT \"hi \\\"you\\\"\">")
             ((focus-event t) "#<FOCUS-EVENT :GAINED>")
             ((focus-event nil) "#<FOCUS-EVENT :LOST>"))
    (is (string= text (prin1-to-string event)))
    (let ((*print-case* :downcase) (*package* (find-package "KEYWORD")))
      (is (string= text (prin1-to-string event))))))

(test queue-event-source-delivers-in-order
  (let ((source (make-queue-event-source (list (key-event #\a) (key-event #\b)))))
    (is (queue-event-source-p source))
    (is (event= (key-event #\a) (poll-event source 0)))
    (is (event= (key-event #\b) (read-event source)))
    (is (null (poll-event source 0)))
    (is (null (poll-event source 1)))
    (queue-event-source-push source (resize-event 5 6))
    (is (event= (resize-event 5 6) (poll-event source)))
    (signals event-source-closed (poll-event source nil))
    (signals event-source-closed (read-event source))))

(test queue-event-source-does-not-share-its-list
  (let* ((events (list (key-event #\a)))
         (source (make-queue-event-source events)))
    (queue-event-source-push source (key-event #\b))
    (is (= 1 (length events)))))

(defclass slow-source ()
  ((script :initarg :script :accessor script)))

(defmethod poll-event ((source slow-source) &optional timeout)
  (declare (ignore timeout))
  (pop (script source)))

(test read-event-polls-until-an-event-comes
  (let ((source (make-instance 'slow-source
                               :script (list nil nil (key-event :enter)))))
    (is (event= (key-event :enter) (read-event source)))
    (is (null (script source)))))
