;;;; src/notices.lisp
;;;;
;;;; Short messages that go away by themselves. The application says how much time passed, so
;;;; that nothing here reads a clock.

(in-package #:tuilisp)

(defstruct (notice (:constructor %make-notice (text kind left)) (:copier nil))
  "A message and the seconds it has left."
  (text "")
  (kind :info)
  (left 3))

(defstruct (notices (:constructor make-notices ()) (:copier nil))
  "The messages that have not expired, oldest first."
  (list '()))

(defun notices-push (notices text &key (kind :info) (seconds 3))
  "Add the message TEXT, of KIND :INFO, :WARNING or :ERROR, to be shown for SECONDS."
  (check-type kind (member :info :warning :error))
  (setf (notices-list notices)
        (append (notices-list notices) (list (%make-notice text kind seconds))))
  notices)

(defun notices-tick (notices seconds)
  "Take SECONDS from every message and drop those with no time left. True if any was dropped."
  (let ((before (length (notices-list notices))))
    (dolist (notice (notices-list notices))
      (decf (notice-left notice) seconds))
    (setf (notices-list notices)
          (remove-if-not #'plusp (notices-list notices) :key #'notice-left))
    (< (length (notices-list notices)) before)))

(setf (documentation 'make-notices 'function) "A new, empty queue of NOTICES."
      (documentation 'notices-p 'function) "True if OBJECT is a queue of NOTICES."
      (documentation 'notices-list 'function) "The messages of a queue, oldest first."
      (documentation 'notice-p 'function) "True if OBJECT is a message of a queue."
      (documentation 'notice-text 'function) "The text of a message."
      (documentation 'notice-kind 'function) "The kind of a message: :INFO, :WARNING or :ERROR."
      (documentation 'notice-left 'function) "The seconds a message has left.")
