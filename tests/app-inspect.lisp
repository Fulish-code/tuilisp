;;;; tests/app-inspect.lisp
;;;;
;;;; Inspecting a running application from the REPL.

(in-package #:tuilisp-app/tests)

(def-suite inspect-tests :in tuilisp-app)
(in-suite inspect-tests)

(define-app inspectable
    ((count 0)
     (names (list "a" "b")))
  (:update (state message)
    (typecase message
      (integer (incf count message))
      (t (key-case message (#\! (error "update exploded on purpose"))))))
  (:view (state frame)
    (render-widget frame (format nil "Count ~D" count) (frame-area frame))))

(test inspect-app-reports-state-and-screen
  (with-test-app (app 'inspectable)
    (app-send app 7 :wait t)
    (let ((report (with-output-to-string (stream) (is (eq app (inspect-app app stream))))))
      (is (search "INSPECTABLE: running" report))
      (is (search "count = 7" report))
      (is (search "names = (\"a\" \"b\")" report))
      (is (search "Count 7" report))
      (is (search "no errors" report)))
    (is (search "Count 7" (app-screen-string app)))))

(test inspect-app-lists-the-errors
  (with-test-app (app 'inspectable)
    (app-send app (key-event #\!) :wait t)
    (let ((report (with-output-to-string (stream) (inspect-app app stream))))
      (is (search "errors, newest first" report))
      (is (search "update exploded on purpose" report)))))

(test the-current-app-is-the-default
  (with-test-app (app 'inspectable)
    (is (eq app *current-app*))
    (app-send *current-app* 3 :wait t)
    (is (= 3 (inspectable-count (app-state app))))
    (is (search "Count 3" (first (app-screen))))))

(test inspect-in-emacs-falls-back-to-the-report
  ;; neither Swank nor Slynk is loaded in the tests
  (with-test-app (app 'inspectable)
    (let ((output (with-output-to-string (*standard-output*)
                    (is (eq app (inspect-in-emacs app))))))
      (is (search "INSPECTABLE: running" output)))))
