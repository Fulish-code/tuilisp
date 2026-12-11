;;;; examples/counter-app.lisp
;;;;
;;;; The counter itself, shared by the examples that run it on a real terminal (counter.lisp) and
;;;; in a Mezzano window (counter-mezzano.lisp). Up/+ and down/- change it, r resets it, a mouse
;;;; click shows where it happened, resizing redraws, q or Ctrl+C quits.

(defpackage #:tuilisp-counter
  (:use #:cl #:tuilisp)
  (:export #:run))

(in-package #:tuilisp-counter)

(defstruct app
  (count 0)
  (click nil)
  (quit nil))

(defun put-centered (buffer area y text style)
  (let ((x (+ (rect-x area) (max 0 (floor (- (rect-width area) (length text)) 2)))))
    (buffer-set-string buffer x y text style)))

(defun render-app (frame app)
  (let* ((buffer (frame-buffer frame))
         (area (frame-area frame))
         (middle (+ (rect-y area) (floor (rect-height area) 2))))
    (put-centered buffer area (- middle 1) (format nil "Counter: ~D" (app-count app))
                  (style :fg :yellow :add-modifier :bold))
    (put-centered buffer area (1+ middle)
                  (if (app-click app)
                      (format nil "Last click at column ~D, row ~D" (first (app-click app))
                              (second (app-click app)))
                      "Click anywhere")
                  (style :fg :cyan))
    (put-centered buffer area (1+ (rect-y area)) (format nil "~D x ~D" (rect-width area)
                                                         (rect-height area))
                  (style :fg :dark-gray))
    (when (plusp (rect-height area))
      (buffer-set-string buffer (rect-x area) (+ (rect-y area) (rect-height area) -1)
                         "up/+ down/- r reset q quit" (style :fg :dark-gray)))))

(defun handle-key (app event)
  (let ((code (key-event-code event))
        (control (has-key-modifier-p (key-event-modifiers event) :control)))
    (cond ((and control (eql code #\c)) (setf (app-quit app) t))
          (control nil)
          ((member code '(:up #\+ #\=)) (incf (app-count app)))
          ((member code '(:down #\- #\_)) (decf (app-count app)))
          ((eql code #\r) (setf (app-count app) 0))
          ((eql code #\q) (setf (app-quit app) t)))))

(defun handle-event (app event)
  (typecase event
    ;; Windows also reports releases; only the first press of a key counts there.
    (key-event (unless (eq (key-event-kind event) :release)
                 (handle-key app event)))
    (mouse-event (when (eq (mouse-event-kind event) :down)
                   (setf (app-click app) (list (mouse-event-column event)
                                               (mouse-event-row event)))))
    ;; DRAW reads the size again, so a resize only needs a new frame.
    (resize-event nil)))

(defun run (terminal events)
  "Run the counter on TERMINAL, reading from the event source EVENTS, until the user quits or
the event source is closed (the window was closed)."
  (let ((app (make-app)))
    (handler-case
        (loop until (app-quit app)
              do (draw terminal (lambda (frame) (render-app frame app)))
                 (handle-event app (read-event events)))
      (event-source-closed () nil))))
