;;;; tests/app-hot-reload.lisp
;;;;
;;;; Hot reloading, headless: an application runs in its thread on the test backend, the test plays
;;;; the part of the REPL, redefines things and looks at the next frame.

(in-package #:tuilisp-app/tests)

(def-suite hot-reload-tests :in tuilisp-app)
(in-suite hot-reload-tests)

(defun hot-form (version &key (step 1))
  "A DEFINE-APP form for HOT, with VERSION in the view and STEP as what a + key adds."
  `(define-app hot
       ((count 0)
        ,@(when (> step 1) '((added "no")))
        (name "hot"))
     (:update (state message)
       (key-case message
         (#\+ (incf count ,step))
         (#\q :quit)))
     (:view (state frame)
       (render-widget frame (format nil "~A ~D ~A" ,version count name) (frame-area frame)))))

(eval (hot-form "v1"))

(test redefining-the-view-shows-on-the-next-frame
  (with-test-app (app 'hot)
    (is (equal "v1 0 hot" (wait-for-line app 0 "v1 0")))
    (app-send app (key #\+) :wait t)
    (is (equal "v1 1 hot" (screen-line app 0)))
    (redefine (hot-form "v2"))
    (is (equal "v2 1 hot" (wait-for-line app 0 "v2")))
    ;; the state survived and the thread is the same one
    (is (= 1 (hot-count (app-state app))))
    (is (app-running-p app))
    (redefine (hot-form "v1"))))

(test redefining-the-update-changes-behaviour
  (with-test-app (app 'hot)
    (app-send app (key #\+) :wait t)
    (redefine (hot-form "v1" :step 10))
    (app-send app (key #\+) :wait t)
    (is (= 11 (hot-count (app-state app))))
    (is (equal "v1 11 hot" (screen-line app 0)))
    (redefine (hot-form "v1"))))

(test redefining-the-class-updates-the-running-state
  (with-test-app (app 'hot)
    (app-send app (key #\+) :wait t)
    (let ((state (app-state app)))
      (redefine (hot-form "v3" :step 5))
      ;; the same object has the new slot with its default
      (is (eq state (app-state app)))
      (is (equal "no" (slot-value state 'added)))
      (is (= 1 (hot-count state)))
      (is (equal "v3 1 hot" (wait-for-line app 0 "v3")))
      (app-send app (key #\+) :wait t)
      (is (= 6 (hot-count state))))
    (redefine (hot-form "v1"))))

(test defmethod-of-the-view-takes-effect
  (with-test-app (app 'hot)
    (is (wait-for-line app 0 "v1"))
    (redefine '(defmethod app-view ((state hot) frame)
                (render-widget frame (format nil "method ~D" (hot-count state)) (frame-area frame))))
    (is (equal "method 0" (wait-for-line app 0 "method")))
    ;; and a method on a more specific class is picked up as well
    (redefine (hot-form "v1"))
    (is (equal "v1 0 hot" (wait-for-line app 0 "v1")))))

(test redefining-a-function-given-by-symbol
  (redefine '(defun hot-view-function (state frame)
              (render-widget frame (format nil "fn1 ~D" (hot-count state)) (frame-area frame))))
  (with-test-app (app 'hot :view 'hot-view-function)
    (is (equal "fn1 0" (wait-for-line app 0 "fn1")))
    (redefine '(defun hot-view-function (state frame)
                (render-widget frame (format nil "fn2 ~D" (hot-count state)) (frame-area frame))))
    (is (equal "fn2 0" (wait-for-line app 0 "fn2")))))

(test redefining-a-widget-used-by-the-view
  (redefine '(define-widget hot-badge ((text "x"))
              (:render (area buffer)
                (buffer-set-string buffer (rect-x area) (rect-y area) (format nil "[~A]" text) (style)))))
  (redefine '(defmethod app-view ((state hot) frame)
              (render-widget frame (make-hot-badge :text "w") (frame-area frame))))
  (with-test-app (app 'hot)
    (is (equal "[w]" (wait-for-line app 0 "[w]")))
    (redefine '(define-widget hot-badge ((text "x"))
                (:render (area buffer)
                  (buffer-set-string buffer (rect-x area) (rect-y area) (format nil "<<~A>>" text)
                                     (style)))))
    (is (equal "<<w>>" (wait-for-line app 0 "<<w")))
    (redefine (hot-form "v1"))))

(test redefining-a-style-changes-the-colors
  (redefine '(define-style *hot-style* :red))
  (redefine '(defmethod app-view ((state hot) frame)
              (render-widget frame (paragraph (span "styled" *hot-style*)) (frame-area frame))))
  (let ((backend (make-recording-backend 20 3)))
    (let ((app (start-app 'hot :backend backend :refresh 0.02 :poll 0.01)))
      (unwind-protect
           (flet ((fg-of-first-cell ()
                    (with-app-state ((state app))
                      (style-fg (cell-style (buffer-ref (test-backend-buffer backend) 0 0))))))
             (wait-for-line app 0 "styled")
             (is (equal (ensure-color :red) (fg-of-first-cell)))
             (redefine '(define-style *hot-style* :green))
             (is (wait-for (lambda () (equal (ensure-color :green) (fg-of-first-cell))))))
        (stop-app app)
        (redefine (hot-form "v1"))))))

(test the-terminal-is-the-same-after-reloads
  (let ((backend (make-recording-backend 30 3)))
    (let ((app (start-app 'hot :backend backend :refresh 0.02 :poll 0.01))
          (thread nil) (terminal nil))
      (unwind-protect
           (progn
             (wait-for-line app 0 "v1")
             (setf thread (app-thread app) terminal (app-terminal app))
             (redefine (hot-form "v9"))
             (wait-for-line app 0 "v9")
             (is (eq thread (app-thread app)))
             (is (eq terminal (app-terminal app)))
             (is (zerop (recording-backend-restored backend))))
        (stop-app app)
        (redefine (hot-form "v1"))))))
