;;;; src/confirm.lisp
;;;;
;;;; A question with two answers, for before something that cannot be undone. The answer chosen at
;;;; first is No.

(in-package #:tuilisp)

(defstruct (confirm-state (:constructor %make-confirm-state ()) (:copier nil))
  "Which answer of a CONFIRM is chosen."
  (choice :no)
  (places '()))                         ; where each answer was last drawn

(defun make-confirm-state ()
  "A new CONFIRM-STATE, with No chosen."
  (%make-confirm-state))

(defun confirm-handle-event (state event)
  "Move the choice or answer, as EVENT says. Returns :YES or :NO when the question is answered, by a key
or a click,
T if the choice moved and NIL if EVENT was not used. Y and N answer at once, Esc is No and Enter
takes the choice."
  (cond ((mouse-event-p event)
         (when (and (eq (mouse-event-kind event) :down) (eq (mouse-event-button event) :left))
           (let ((at (pos (mouse-event-column event) (mouse-event-row event))))
             (car (find-if (lambda (place) (rect-contains-p (cdr place) at))
                           (confirm-state-places state))))))
        ((or (not (key-event-p event)) (eq (key-event-kind event) :release)) nil)
        (t (key-case event
             ((:left :right :tab :backtab (:shift :backtab))
              (setf (confirm-state-choice state)
                    (if (eq (confirm-state-choice state) :yes) :no :yes))
              t)
             (:enter (confirm-state-choice state))
             ((#\y #\Y) :yes)
             ((#\n #\N :escape) :no)))))

(define-widget confirm
    ((question "" :doc "What is asked.")
     (yes "Yes" :doc "The text of the yes answer.")
     (no "No" :doc "The text of the no answer.")
     (title "Confirm" :doc "The title on the border.")
     (chosen-style (style :add-modifier :reversed) :doc "The style of the chosen answer."))
  (:documentation "A centered window with a question and two answers, drawn over a CONFIRM-STATE.")
  (:render-stateful (area buffer state)
    (let* ((width (min (rect-width area)
                       (max 24 (min 60 (+ 4 (string-width question))) (+ 4 (string-width title)))))
           (text (paragraph question :wrap :no-trim))
           ;; the lines of the question, as many as leave room for the blank and the answers
           (lines (max 1 (min (paragraph-line-count text (max 1 (- width 2)))
                              (- (rect-height area) 4))))
           (place (rect-centered area (list :length width) (list :length (+ lines 4)))))
      (setf (confirm-state-places state) '())
      (unless (rect-empty-p place)
        (render (make-clear) place buffer)
        (let ((frame (bordered-block :titles (list title) :border-type :rounded)))
          (render frame place buffer)
          (let* ((inner (block-inner frame place))
                 (yes-text (format nil " ~A " yes))
                 (no-text (format nil " ~A " no))
                 (total (+ (string-width yes-text) 2 (string-width no-text)))
                 (x (+ (rect-x inner) (max 0 (floor (- (rect-width inner) total) 2))))
                 (end (+ (rect-x inner) (rect-width inner)))
                 (y (+ (rect-y inner) lines 1)))
            (unless (rect-empty-p inner)
              (render text (rect (rect-x inner) (rect-y inner) (rect-width inner)
                                 (min lines (rect-height inner)))
                      buffer))
            (when (< y (+ (rect-y inner) (rect-height inner)))
              (loop for (answer text) in (list (list :yes yes-text) (list :no no-text))
                    while (< x end)
                    do (push (cons answer (rect x y (min (string-width text) (- end x)) 1))
                             (confirm-state-places state))
                       (buffer-set-stringn buffer x y text (- end x)
                                           (if (eq (confirm-state-choice state) answer)
                                               chosen-style
                                               (style)))
                       (incf x (+ 2 (string-width text)))))))))))

(setf (documentation 'confirm-state-p 'function) "True if OBJECT is a CONFIRM-STATE."
      (documentation 'confirm-state-choice 'function) "The chosen answer, :YES or :NO."
      (documentation 'confirm-question 'function) "What a CONFIRM asks."
      (documentation 'confirm-yes 'function) "The yes answer of a CONFIRM."
      (documentation 'confirm-no 'function) "The no answer of a CONFIRM."
      (documentation 'confirm-title 'function) "The title of a CONFIRM."
      (documentation 'confirm-chosen-style 'function) "The style of the chosen answer.")
