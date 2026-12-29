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
(define-widget notices-view
    ((width 32 :doc "The widest a message box gets, in columns."))
  (:documentation "The messages of a NOTICES queue, boxed one under the other in the top right
corner, the newest last. Draw it over the rest.")
  (:render-stateful (area buffer state)
    (let ((y (rect-y area))
          (bottom (+ (rect-y area) (rect-height area))))
      (dolist (notice (notices-list state))
        (let* ((columns (min (rect-width area) width (+ 2 (string-width (notice-text notice)))))
               (place (rect (- (+ (rect-x area) (rect-width area)) columns) y columns 3))
               (color (ecase (notice-kind notice)
                        (:info :cyan)
                        (:warning :yellow)
                        (:error :red))))
          (when (and (> columns 2) (<= (+ y 3) bottom))
            (render (make-clear) place buffer)
            (render (paragraph (notice-text notice)
                               :block (bordered-block :border-type :rounded
                                                      :border-style (style :fg color)))
                    place buffer)
            (incf y 3)))))))

(setf (documentation 'notices-view-width 'function) "The widest a message box gets.")
