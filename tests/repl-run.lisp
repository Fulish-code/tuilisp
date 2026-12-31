;;;; tests/repl-run.lisp
;;;;
;;;; The REPL with its evaluation thread, and the whole application on a test backend.

(in-package #:tuilisp-repl/tests)

(in-suite tuilisp-repl)

(defun wait-idle (worker &optional (seconds 5))
  (loop repeat (* seconds 100)
        do (tuilisp-repl::drain-worker worker)
        while (repl-busy-p (tuilisp-repl::worker-repl worker))
        do (sleep 0.01))
  (not (repl-busy-p (tuilisp-repl::worker-repl worker))))

(defmacro with-worker ((repl worker) &body body)
  `(let* ((,repl (new-repl))
          (,worker (tuilisp-repl::start-worker ,repl)))
     (unwind-protect (progn ,@body)
       (tuilisp-repl::stop-worker ,worker))))

(test evaluation-in-a-thread-keeps-the-order-of-output
  (with-worker (repl worker)
    (type-in repl (format nil "(progn (write-line \"a\") 1)~%(+ 1 1)~%"))
    (is-true (wait-idle worker))
    (is (equal '((:output "a") (:value "1") (:value "2")) (output repl)))))

(test ctrl-c-interrupts-an-endless-loop
  (with-worker (repl worker)
    (type-in repl (format nil "(loop (sleep 0.01))~%"))
    (sleep 0.1)
    (is-true (repl-busy-p repl))
    (press repl #\c :control)
    (is-true (wait-idle worker))
    (is (equal '((:note "; Interrupted")) (output repl)))
    (repl-evaluate repl "5")
    (is-true (wait-idle worker))
    (is (equal "5" (second (car (last (output repl))))))))

(test endless-output-stays-bounded-and-can-be-stopped
  (with-worker (repl worker)
    (repl-evaluate repl "(loop (write-line \"spam\"))")
    (sleep 0.3)
    (tuilisp-repl::drain-worker worker)
    (press repl #\c :control)
    (is-true (wait-idle worker))
    (is (<= (length (repl-transcript repl)) 5600))))

(test break-does-not-hang-the-repl
  #+sbcl (with-worker (repl worker)
           (repl-evaluate repl "(progn (break) 1)")
           (is-true (wait-idle worker))
           (is (eq :error (first (first (output repl))))))
  #-sbcl (pass))

(test the-application-runs-on-the-test-backend-and-quits
  (let* ((backend (make-test-backend 40 8))
         (events (make-queue-event-source
                  (append (loop for char across "(+ 2 3)" collect (key-event char))
                          (list (key-event :enter))
                          (loop for char across ":quit" collect (key-event char))
                          (list (key-event :enter)))))
         (repl (repl :history-file nil :backend backend :events events)))
    (is (null (repl-busy-p repl)))
    (is (equal '("(+ 2 3)") (repl-history repl)))))

(test the-live-example-follows-what-is-typed-at-its-prompt
  (load (asdf:system-relative-pathname "tuilisp-repl" "examples/live.lisp"))
  (let* ((backend (make-test-backend 100 22))
         (app (tuilisp-app:start-app (intern "LIVE" "TUILISP-LIVE") :backend backend :refresh nil)))
    (unwind-protect
         (flet ((enter (text)
                  (loop for char across text
                        do (tuilisp-app:app-send app (key-event char) :wait t))
                  (tuilisp-app:app-send app (key-event :enter) :wait t))
                (shows (text)
                  (search text (tuilisp-app:app-screen-string app))))
           (is (shows "30%"))
           (enter "(setf *value* 80)")
           (is (shows "80%"))
           (enter "(defun panel (frame area) (error \"broken\"))")
           (is (shows "broken"))
           (is (null (tuilisp-app:app-errors app))))
      (tuilisp-app:stop-app app :force t))))

(test the-new-year-example-is-reprogrammed-at-its-prompt
  (load (asdf:system-relative-pathname "tuilisp-repl" "examples/new-year.lisp"))
  (let* ((backend (make-test-backend 124 34))
         (app (tuilisp-app:start-app (intern "NEW-YEAR" "NEW-YEAR")
                                     :backend backend :refresh nil)))
    (unwind-protect
         (flet ((enter (text)
                  (loop for char across text
                        do (tuilisp-app:app-send app (key-event char) :wait t))
                  (tuilisp-app:app-send app (key-event :enter) :wait t))
                (tick (count)
                  (loop repeat count do (tuilisp-app:app-send app :tick :wait t)))
                (shows (text)
                  (search text (tuilisp-app:app-screen-string app))))
           (enter "(setf *sign* (format nil \"~@R\" 2027))")
           (is (shows "MMXXVII"))
           (enter "(defun shape (a) (car a))")
           (tick 24)
           (is (shows "the program lives"))
           (enter "(defun shape (a) (values (cos a) (sin a)))")
           (tick 24)
           (is (not (shows "the program lives")))
           (is (null (tuilisp-app:app-errors app))))
      (tuilisp-app:stop-app app :force t))))

(test the-new-year-example-asks-for-room-and-is-left-with-quit
  (load (asdf:system-relative-pathname "tuilisp-repl" "examples/new-year.lisp"))
  (let ((app (tuilisp-app:start-app (intern "NEW-YEAR" "NEW-YEAR")
                                    :backend (make-test-backend 60 12) :refresh nil)))
    (unwind-protect
         (progn
           (tuilisp-app:app-redraw app :wait t)
           (is (search "110" (tuilisp-app:app-screen-string app)))
           (loop for char across ":quit"
                 do (tuilisp-app:app-send app (key-event char) :wait t))
           (tuilisp-app:app-send app (key-event :enter) :wait t)
           (is (loop repeat 100
                     thereis (not (tuilisp-app:app-running-p app))
                     do (sleep 0.02))))
      (tuilisp-app:stop-app app :force t))))
