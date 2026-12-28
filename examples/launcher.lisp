;;;; examples/launcher.lisp
;;;;
;;;; A command palette: Ctrl+P opens it, typing narrows the commands, Enter runs one. q quits.
;;;; Needs tuilisp-app:
;;;;
;;;;   (ql:quickload "tuilisp-app")
;;;;   (load "examples/launcher.lisp")
;;;;   (tuilisp-launcher:main)

(defpackage #:tuilisp-launcher
  (:use #:cl #:tuilisp)
  (:export #:main #:launcher))

(in-package #:tuilisp-launcher)

(defparameter *commands*
  '(("Count one up" . :up)
    ("Count one down" . :down)
    ("Reset the count" . :reset)
    ("Quit" . :quit))
  "What the palette offers: a name and what it does.")

(define-app launcher
    ((count 0)
     (palette nil))                     ; a PALETTE-STATE while the palette is open
  (:minimum-size 30 8)
  (:update (state message)
    (cond (palette
           (multiple-value-bind (result command) (palette-handle-event palette message)
             (case result
               (:cancel (setf palette nil))
               (:choose
                (setf palette nil)
                (case (cdr command)
                  (:up (incf count))
                  (:down (decf count))
                  (:reset (setf count 0))
                  (:quit :quit))))))
          (t (key-case message
               (#\q :quit)
               ((:control #\p) (setf palette (make-palette-state *commands* :key #'car)))))))
  (:view (state frame)
    (with-layout (:vertical (:fill 1) 1 :in frame) (content help)
      (render-widget frame
                     (paragraph (format nil "Count: ~D" count) :block (bordered-block))
                     content)
      (render-widget frame (make-key-hints :hints '(("Ctrl+P" "commands") ("q" "quit"))) help)
      (when palette
        (render-stateful-widget frame (make-command-palette) (frame-area frame) palette)))))

(defun main ()
  "Run the launcher on the terminal."
  (tuilisp-app:run-app 'launcher))
