;;;; examples/panels.lisp
;;;;
;;;; Two bordered panels: a list of the keys on the left and a long text on the right that
;;;; scrolls and can switch between wrapping and cutting its lines. Up/down scroll, left/right
;;;; scroll sideways (without wrapping), w toggles wrapping, q or Ctrl+C quits.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-ansi")' --load examples/panels.lisp --eval '(quit)'

(defpackage #:tuilisp-panels
  (:use #:cl #:tuilisp)
  (:import-from #:tuilisp-ansi #:with-ansi-terminal))

(in-package #:tuilisp-panels)

(defparameter *story*
  (loop for i from 1 to 30
        collect (format nil "~D. The quick brown fox jumps over the lazy dog, and then keeps running through the long grass until the line is much too long for the panel." i)))

(defstruct app
  (scroll-y 0)
  (scroll-x 0)
  (wrap t)
  (quit nil))

(defun render-app (frame app)
  (let* ((buffer (frame-buffer frame))
         (area (frame-area frame))
         (left (rect (rect-x area) (rect-y area) (min 24 (rect-width area)) (rect-height area)))
         (right (rect (+ (rect-x area) (rect-width left)) (rect-y area)
                      (- (rect-width area) (rect-width left)) (rect-height area))))
    (render (paragraph (list "up / down  scroll" "left / right  sideways" "w  toggle wrap"
                             "q  quit")
                       :block (bordered-block :titles '("Keys") :border-type :rounded)
                       :style (style :fg :cyan))
            left buffer)
    (render (paragraph *story*
                       :block (bordered-block :titles (list (if (app-wrap app) "Story (wrapped)" "Story (cut)")))
                       :wrap (and (app-wrap app) :trim)
                       :scroll (list (app-scroll-y app) (if (app-wrap app) 0 (app-scroll-x app))))
            right buffer)))

(defun handle-key (app event)
  (let ((code (key-event-code event))
        (control (has-key-modifier-p (key-event-modifiers event) :control)))
    (cond ((and control (eql code #\c)) (setf (app-quit app) t))
          (control nil)
          ((eql code :down) (incf (app-scroll-y app)))
          ((eql code :up) (setf (app-scroll-y app) (max 0 (1- (app-scroll-y app)))))
          ((eql code :right) (incf (app-scroll-x app)))
          ((eql code :left) (setf (app-scroll-x app) (max 0 (1- (app-scroll-x app)))))
          ((eql code #\w) (setf (app-wrap app) (not (app-wrap app))))
          ((eql code #\q) (setf (app-quit app) t)))))

(defun main ()
  (with-ansi-terminal (terminal :events events)
    (let ((app (make-app)))
      (handler-case
          (loop until (app-quit app)
                do (draw terminal (lambda (frame) (render-app frame app)))
                   (let ((event (read-event events)))
                     (when (and (typep event 'key-event)
                                (not (eq (key-event-kind event) :release)))
                       (handle-key app event))))
        (event-source-closed () nil)))))

(main)
