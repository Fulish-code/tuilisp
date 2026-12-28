;;;; examples/sign-up.lisp
;;;;
;;;; A form: a name, a password that is hidden and a question before leaving. Tab changes the
;;;; field, Enter accepts and Esc asks whether to quit. Needs tuilisp-app:
;;;;
;;;;   (ql:quickload "tuilisp-app")
;;;;   (load "examples/sign-up.lisp")
;;;;   (tuilisp-sign-up:main)

(defpackage #:tuilisp-sign-up
  (:use #:cl #:tuilisp)
  (:export #:main #:sign-up))

(in-package #:tuilisp-sign-up)

(define-app sign-up
    ((name (make-input-state :max-length 20))
     (password (make-input-state :max-length 40))
     (field :name)
     (leaving nil)                      ; a CONFIRM-STATE while the question is shown
     (done nil))
  (:minimum-size 30 10)
  (:update (state message)
    (cond (leaving
           (case (confirm-handle-event leaving message)
             (:yes :quit)
             (:no (setf leaving nil))))
          (t (key-case message
               (:escape (setf leaving (make-confirm-state)))
               ((:tab :back-tab) (setf field (if (eq field :name) :password :name)))
               (:enter (setf done (and (plusp (length (input-state-text name)))
                                       (input-state-text name))))
               (t (input-handle-event (if (eq field :name) name password) message))))))
  (:view (state frame)
    (with-layout (:vertical 3 3 1 (:fill 1) 1 :in frame) (name-area password-area said rest help)
      (declare (ignore rest))
      (loop for (title input area kind mask)
              in (list (list "Name" name name-area :name nil)
                       (list "Password" password password-area :password #\*))
            do (let* ((box (bordered-block
                            :titles (list title)
                            :border-style (if (eq field kind) (style :fg :cyan) (style))))
                      (inner (block-inner box area)))
                 (render-widget frame box area)
                 (render-widget frame (make-text-input :state input :mask mask) inner)
                 (when (and (eq field kind) (not leaving) (not (rect-empty-p inner)))
                   (set-cursor-position frame
                                        (+ (rect-x inner) (input-cursor-column input mask))
                                        (rect-y inner)))))
      (when done
        (render-widget frame (line (format nil "Welcome, ~A" done)) said))
      (render-widget frame (make-key-hints :hints '(("Tab" "next field") ("Enter" "accept")
                                                    ("Esc" "quit")))
                     help)
      (when leaving
        (render-stateful-widget frame (make-confirm :question "Leave the form?")
                                (frame-area frame) leaving)))))

(defun main ()
  "Run the form on the terminal."
  (tuilisp-app:run-app 'sign-up))
