;;;; src/focus.lisp
;;;;
;;;; Which field of a form has the keys: Tab goes to the next one and Shift+Tab to the one before.

(in-package #:tuilisp)

(defun focus-handle-event (focused fields event)
  "The field that EVENT moves the focus to from FOCUSED, one of the list FIELDS: the next one for
Tab, the one before for Shift+Tab, going round at the ends. NIL if EVENT does not move the focus."
  (when (and fields (key-event-p event) (not (eq (key-event-kind event) :release)))
    (let ((step (cond ((or (key-event-matches-p event :backtab)
                           (key-event-matches-p event :backtab :shift)
                           (key-event-matches-p event :tab :shift))
                       -1)
                      ((key-event-matches-p event :tab) 1))))
      (when step
        (nth (mod (+ (or (position focused fields) 0) step) (length fields)) fields)))))
