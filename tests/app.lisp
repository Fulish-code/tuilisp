;;;; tests/app.lisp
;;;;
;;;; Tests for the application protocol, DEFINE-APP and KEY-CASE.

(in-package #:tuilisp/tests)

(def-suite app-tests :in tuilisp)
(in-suite app-tests)

(define-app test-counter
    ((count 0 :type integer :doc "The counter.")
     (log '()))
  (:documentation "A counter for the tests.")
  (:init (state)
    (push :init log))
  (:update (state message)
    (key-case message
      ((#\q (:control #\c)) :quit)
      ((:up #\+) (incf count))
      (:down (decf count))
      (t (push message log))))
  (:view (state frame)
    (render-widget frame (format nil "Count: ~D" count) (frame-area frame)))
  (:minimum-size 20 3)
  (:subscriptions (state)
    (when (plusp count) '((1 :tick)))))

(defstruct bare-state)

(defun key (code &rest modifiers)
  (key-event code :modifiers modifiers))

(test define-app-makes-the-state-class
  (let ((state (make-test-counter :count 5)))
    (is (typep state 'model))
    (is (= 5 (test-counter-count state)))
    (is (equal '() (test-counter-log state)))
    (is (search "count=5" (prin1-to-string state)))
    (is (equal '(count log) (mapcar #'identity (declared-slot-names state))))
    (is (search "A counter" (documentation 'test-counter 'type)))))

(test define-app-protocol-methods
  (let ((state (make-test-counter)))
    (app-init state)
    (is (equal '(:init) (test-counter-log state)))
    (app-update state (key #\+))
    (app-update state (key :up))
    (is (= 2 (test-counter-count state)))
    (app-update state (key :down))
    (is (= 1 (test-counter-count state)))
    (is (eq :quit (app-update state (key #\q))))
    (is (eq :quit (app-update state (key #\c :control))))
    (is (equal '(20 3) (app-minimum-size state)))
    (is (equal '((1 :tick)) (app-subscriptions state)))
    (is (null (app-subscriptions (make-test-counter))))))

(test define-app-view-draws
  (let ((backend (make-test-backend 20 3)))
    (draw (make-terminal backend)
          (lambda (frame) (app-view (make-test-counter :count 7) frame)))
    (is (equal "Count: 7" (string-right-trim " " (first (test-backend-lines backend)))))))

(test app-defaults
  (is (null (app-init (make-bare-state))))
  (is (null (app-update (make-bare-state) :anything)))
  (is (null (app-minimum-size (make-bare-state))))
  (is (null (app-subscriptions (make-bare-state))))
  (signals error (app-view (make-bare-state) nil)))

(test key-case-unmatched-and-other-events
  (let ((state (make-test-counter)))
    (app-update state (key #\x))
    (app-update state (resize-event 10 10))
    (is (= 2 (length (test-counter-log state))))
    (is (= 0 (test-counter-count state))))
  (is (null (key-case (key #\x) (#\a 1))))
  (is (null (key-case (resize-event 1 1) (#\a 1)))))

(test key-event-matches-modifiers
  (is (key-event-matches-p (key #\a) #\a))
  (is (not (key-event-matches-p (key #\a :control) #\a)))
  (is (key-event-matches-p (key #\a :control) #\a :control))
  (is (key-event-matches-p (key #\A :shift) #\A))
  (is (key-event-matches-p (key #\A) #\A))
  (is (not (key-event-matches-p (key :left) :left :shift)))
  (is (key-event-matches-p (key :left :shift) :left :shift))
  (is (key-event-matches-p (key :left :shift :alt) :left :shift :alt))
  (is (not (key-event-matches-p (key :left :alt) :left)))
  (is (not (key-event-matches-p (key-event #\a :kind :release) #\a)))
  (is (not (key-event-matches-p (mouse-event :down :left 1 1) #\a))))

(test key-case-modifier-specs
  (flet ((classify (event)
           (key-case event
             ((:ctrl #\s) :save)
             ((:alt :shift :left) :alt-shift-left)
             ((:left :right) :arrow)
             (otherwise :other))))
    (is (eq :save (classify (key #\s :control))))
    (is (eq :alt-shift-left (classify (key :left :alt :shift))))
    (is (eq :arrow (classify (key :right))))
    (is (eq :other (classify (key #\s))))
    (is (eq :other (classify (focus-event t))))))

(test define-app-option-errors
  (signals error (macroexpand '(define-app bad () (:frobnicate 1)))))

(test define-app-redefinition-updates-the-state
  (let ((state (make-test-counter :count 3)))
    (handler-bind ((warning #'muffle-warning))
      (eval '(define-app test-counter
              ((count 0 :type integer)
               (log '())
               (increment 10 :doc "Added later."))
              (:init (state) (push :init log))
              (:update (state message)
                (key-case message
                  (#\+ (incf count increment))
                  (#\q :quit)))
              (:view (state frame)
                (render-widget frame (format nil "N=~D" count) (frame-area frame)))
              (:minimum-size 20 3)
              (:subscriptions (state) (when (plusp count) '((1 :tick)))))))
    (unwind-protect
         (progn
           (is (= 3 (test-counter-count state)))
           (is (= 10 (slot-value state (quote increment))))
           (app-update state (key #\+))
           (is (= 13 (test-counter-count state))))
      (handler-bind ((warning #'muffle-warning))
        (eval '(define-app test-counter
                ((count 0 :type integer :doc "The counter.")
                 (log '()))
                (:documentation "A counter for the tests.")
                (:init (state) (push :init log))
                (:update (state message)
                  (key-case message
                    ((#\q (:control #\c)) :quit)
                    ((:up #\+) (incf count))
                    (:down (decf count))
                    (t (push message log))))
                (:view (state frame)
                  (render-widget frame (format nil "Count: ~D" count) (frame-area frame)))
                (:minimum-size 20 3)
                (:subscriptions (state) (when (plusp count) '((1 :tick))))))))))
