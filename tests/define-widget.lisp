;;;; tests/define-widget.lisp
;;;;
;;;; Tests for DEFINE-WIDGET.

(in-package #:tuilisp/tests)

(def-suite define-widget-tests :in tuilisp)
(in-suite define-widget-tests)

(define-widget test-badge
    ((text "" :doc "What it says.")
     (style (style :fg :black :bg :yellow))
     (count 0 :type integer))
  (:documentation "A badge for the tests.")
  (:render (area buffer)
    (buffer-set-string buffer (rect-x area) (rect-y area)
                       (format nil "~A~@[ ~D~]" text (and (plusp count) count)) style)))

(define-widget test-framed
    ((text "inside"))
  (:block t)
  (:render (area buffer)
    (buffer-set-string buffer (rect-x area) (rect-y area) text (style))))

(define-widget test-selector
    ((items (list "a" "b" "c")))
  (:render-stateful (area buffer state)
    (loop for item in items
          for y from (rect-y area)
          do (buffer-set-string buffer (rect-x area) y
                                (format nil "~:[ ~;>~]~A" (eql state (position item items :test #'equal))
                                        item)
                                (style)))))

(define-widget test-self-aware
    ((label "x"))
  (:render (self area buffer)
    (buffer-set-string buffer (rect-x area) (rect-y area)
                       (format nil "~A:~A" (type-of self) label) (style))))

(defun redefine (form)
  "Evaluate FORM, which redefines a class or a method, without the notes about it."
  (handler-bind ((warning #'muffle-warning))
    (eval form)))

(defun render-to-lines (widget width height &optional (state nil state-p))
  (let ((backend (make-test-backend width height)))
    (draw (make-terminal backend)
          (lambda (frame)
            (if state-p
                (render-stateful-widget frame widget (frame-area frame) state)
                (render-widget frame widget (frame-area frame)))))
    (mapcar (lambda (line) (string-right-trim " " line)) (test-backend-lines backend))))

(test define-widget-makes-class-and-constructor
  (let ((badge (make-test-badge :text "new" :count 3)))
    (is (typep badge 'test-badge))
    (is (typep badge 'widget))
    (is (equal "new" (test-badge-text badge)))
    (is (= 3 (test-badge-count badge)))
    (is (equalp (style :fg :black :bg :yellow) (test-badge-style badge)))
    (is (equal "" (test-badge-text (make-test-badge))))
    (setf (test-badge-text badge) "changed")
    (is (equal "changed" (test-badge-text badge)))
    (is (search "A badge" (documentation 'test-badge 'type)))
    (signals error (make-test-badge :bogus 1))))

(test define-widget-renders-with-render-widget
  (is (equal '("new 2" "") (render-to-lines (make-test-badge :text "new" :count 2) 10 2)))
  (is (equal '("hello") (render-to-lines (make-test-badge :text "hello") 10 1))))

(test define-widget-defaults-are-evaluated-per-widget
  (let ((a (make-test-selector)) (b (make-test-selector)))
    (is (equal '("a" "b" "c") (test-selector-items a)))
    (is (not (eq (test-selector-items a) (test-selector-items b))))))

(test define-widget-stateful
  (is (equal '(" a" ">b" " c") (render-to-lines (make-test-selector) 5 3 1))))

(test define-widget-block-option
  (let ((lines (render-to-lines (make-test-framed :block (bordered-block)) 10 3)))
    (is (= 3 (length lines)))
    (is (search "inside" (second lines)))
    (is (plusp (length (first lines))))
    (is (not (search "inside" (first lines)))))
  (is (equal '("inside") (render-to-lines (make-test-framed) 10 1))))

(test define-widget-self-variable
  (is (equal '("TEST-SELF-AWARE:x") (render-to-lines (make-test-self-aware) 20 1))))

(test define-widget-inside-a-block-and-with-layout
  (let ((backend (make-test-backend 12 4)))
    (draw (make-terminal backend)
          (lambda (frame)
            (let ((block (bordered-block :titles '("t"))))
              (render-widget frame block (frame-area frame))
              (with-layout (:vertical 1 (:fill 1) :in (block-inner block (frame-area frame))) (top _)
                (render-widget frame (make-test-badge :text "hi") top)))))
    (is (search "hi" (second (test-backend-lines backend))))))

(test define-widget-prints-its-slots
  (let ((text (prin1-to-string (make-test-badge :text "new"))))
    (is (search "TEST-BADGE" text :test (function char-equal)))
    (is (search "text=\"new\"" text))))

(test define-widget-redefinition-updates-existing-widgets
  (let ((badge (make-test-badge :text "old")))
    ;; a new definition with an added slot and a different render method
    (redefine '(define-widget test-badge
            ((text "")
             (style (style))
             (count 0 :type integer)
             (suffix "!" :doc "Added later."))
            (:render (area buffer)
              (buffer-set-string buffer (rect-x area) (rect-y area)
                                 (concatenate 'string text suffix) (style)))))
    (unwind-protect
         (progn
           (is (equal "!" (slot-value badge (quote suffix))))
           (is (equal '("old!") (render-to-lines badge 10 1))))
      ;; restore the definition for the other tests
      (redefine '(define-widget test-badge
              ((text "" :doc "What it says.")
               (style (style :fg :black :bg :yellow))
               (count 0 :type integer))
              (:documentation "A badge for the tests.")
              (:render (area buffer)
                (buffer-set-string buffer (rect-x area) (rect-y area)
                                   (format nil "~A~@[ ~D~]" text (and (plusp count) count))
                                   style)))))))

(test define-widget-checks-its-options
  (signals error (macroexpand '(define-widget bad () (:frobnicate 1))))
  (signals error (macroexpand '(define-widget bad ((a 1 :bogus 2)))))
  (signals error (macroexpand '(define-widget bad () (:render (area) nil)))))

(test define-widget-names-follow-the-package-of-the-name
  ;; CENTERED is exported by tuilisp and only inherited here: the functions belong to this package
  (let* ((form (macroexpand-1 '(define-widget centered ((text "")))))
         (defun-form (find 'defun (rest form) :key #'first))
         (accessor (getf (cdr (assoc 'text (fourth (find 'defclass (rest form) :key #'first)))) :accessor)))
    (is (eq (find-symbol "MAKE-CENTERED" :tuilisp/tests) (second defun-form)))
    (is (eq (find-symbol "CENTERED-TEXT" :tuilisp/tests) accessor))
    (is (not (eq (find-symbol "MAKE-CENTERED" :tuilisp) (second defun-form))))))
