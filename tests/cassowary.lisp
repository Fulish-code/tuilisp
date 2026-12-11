;;;; tests/cassowary.lisp
;;;;
;;;; Ported from kasuari 0.4: the tests in src/strength.rs, tests/quadrilateral.rs and
;;;; tests/removal.rs, the worked example of the crate documentation, plus tests of the
;;;; expression operators and the solver errors.

(in-package #:tuilisp/tests)

(def-suite cassowary :in tuilisp)
(in-suite cassowary)

;;; Strengths

(test strength-new
  (do-cases ((value expected)
             (-1d0 +strength-zero+)
             (0d0 +strength-zero+)
             (1d0 +strength-weak+)
             (1000d0 +strength-medium+)
             (1000000d0 +strength-strong+)
             (1001001000d0 +strength-required+)
             (1001001001d0 +strength-required+))
    (is (= expected (strength value)))))

(test strength-create
  (do-cases ((strong medium weak multiplier expected)
             (0d0 0d0 0d0 1d0 +strength-zero+)
             (0d0 0d0 1d0 1d0 +strength-weak+)
             (0d0 1d0 0d0 1d0 +strength-medium+)
             (1d0 0d0 0d0 1d0 +strength-strong+)
             (0d0 0d0 1000d0 2d0 +strength-medium+)
             (0d0 1000d0 0d0 2d0 +strength-strong+)
             (1000d0 0d0 0d0 2d0 (* 1000d0 +strength-strong+))
             (1d0 1d0 1d0 1d0 (+ +strength-strong+ +strength-medium+ +strength-weak+))
             (1d0 1d0 1d0 2d0 (* 2d0 (+ +strength-strong+ +strength-medium+ +strength-weak+)))
             (1000d0 1000d0 1000d0 1d0 +strength-required+))
    (is (= expected (strength-create strong medium weak multiplier)))))

(test strength-add
  (do-cases ((a b expected)
             (+strength-zero+ +strength-zero+ +strength-zero+)
             (+strength-zero+ +strength-weak+ +strength-weak+)
             (+strength-weak+ +strength-zero+ +strength-weak+)
             (+strength-weak+ +strength-weak+ 2d0)
             (+strength-weak+ +strength-medium+ 1001d0)
             (+strength-medium+ +strength-strong+ 1001000d0)
             (+strength-strong+ +strength-required+ +strength-required+))
    (is (= expected (strength-add a b)))))

(test strength-sub
  (do-cases ((a b expected)
             (+strength-zero+ +strength-weak+ +strength-zero+)
             (+strength-zero+ +strength-zero+ +strength-zero+)
             (+strength-weak+ +strength-zero+ +strength-weak+)
             (+strength-weak+ +strength-weak+ +strength-zero+)
             (+strength-medium+ +strength-weak+ 999d0)
             (+strength-strong+ +strength-medium+ 999000d0)
             (+strength-required+ +strength-strong+ 1000001000d0)
             (+strength-required+ +strength-required+ +strength-zero+))
    (is (= expected (strength-sub a b)))))

(test strength-mul
  (do-cases ((a factor expected)
             (+strength-weak+ -1d0 +strength-zero+)
             (+strength-zero+ 0d0 +strength-zero+)
             (+strength-zero+ 1d0 +strength-zero+)
             (+strength-weak+ 0d0 +strength-zero+)
             (+strength-weak+ 1d0 +strength-weak+)
             (+strength-weak+ 2d0 2d0)
             (+strength-medium+ 0.5d0 500d0)
             (+strength-strong+ 2d0 2000000d0)
             (+strength-required+ 0.5d0 500500500d0))
    (is (= expected (strength-mul a factor)))))

(test strength-div
  (is (= 100d0 (strength-div +strength-medium+ 10d0)))
  (is (= 100100100d0 (strength-div +strength-required+ 10d0))))

;;; Expressions

(defun terms-of (expression)
  "The terms of EXPRESSION as a list of (variable coefficient)."
  (mapcar (lambda (term) (list (linear-term-variable term) (linear-term-coefficient term)))
          (linear-expression-terms expression)))

(test expression-operators
  (let* ((a (make-solver-variable))
         (b (make-solver-variable))
         (sum (linear+ a b))
         (difference (linear- a b))
         (shifted (linear- (linear* (linear+ a 2) 3) 1)))
    (is (equal (list (list a 1d0) (list b 1d0)) (terms-of sum)))
    (is (= 0d0 (linear-expression-constant sum)))
    (is (equal (list (list a 1d0) (list b -1d0)) (terms-of difference)))
    (is (equal (list (list a 3d0)) (terms-of shifted)))
    (is (= 5d0 (linear-expression-constant shifted)))
    (is (equal (list (list a 0.5d0)) (terms-of (linear/ a 2))))
    (is (equal (list (list a -1d0)) (terms-of (linear-neg a))))
    (is (= -4d0 (linear-expression-constant (linear- 1 5))))))

(test constraint-from-relation
  (let* ((a (make-solver-variable))
         (constraint (constrain a :ge 10 +strength-strong+)))
    (is (eq :ge (linear-constraint-operator constraint)))
    (is (= +strength-strong+ (linear-constraint-strength constraint)))
    (is (= -10d0 (linear-expression-constant (linear-constraint-expression constraint))))
    (is (equal (list (list a 1d0)) (terms-of (linear-constraint-expression constraint))))))

;;; Solver

(defstruct (values-table (:constructor make-values-table ()))
  (table (make-hash-table :test 'eq)))

(defun update-values (values solver)
  "Apply the pending changes of SOLVER to VALUES."
  (dolist (change (solver-fetch-changes solver))
    (setf (gethash (car change) (values-table-table values)) (cdr change))))

(defun value-of (values variable)
  (gethash variable (values-table-table values) 0d0))

(test solver-remove-constraint
  (let* ((values (make-values-table))
         (solver (make-solver))
         (val (make-solver-variable))
         (constraint (constrain val :eq 100d0)))
    (solver-add-constraint solver constraint)
    (update-values values solver)
    (is (= 100d0 (value-of values val)))
    (solver-remove-constraint solver constraint)
    (solver-add-constraint solver (constrain val :eq 0d0))
    (update-values values solver)
    (is (= 0d0 (value-of values val)))))

(test solver-quadrilateral
  (let* ((values (make-values-table))
         (solver (make-solver))
         (points (loop repeat 4 collect (cons (make-solver-variable) (make-solver-variable))))
         (point-starts '((10d0 . 10d0) (10d0 . 200d0) (200d0 . 200d0) (200d0 . 10d0)))
         (midpoints (loop repeat 4 collect (cons (make-solver-variable) (make-solver-variable))))
         (weight 1d0))
    (flet ((px (i) (car (nth i points)))
           (py (i) (cdr (nth i points)))
           (positions (list)
             (mapcar (lambda (point)
                       (cons (value-of values (car point)) (value-of values (cdr point))))
                     list)))
      (loop for i from 0 below 4
            do (solver-add-constraints
                solver
                (list (constrain (px i) :eq (car (nth i point-starts))
                                 (strength-mul +strength-weak+ weight))
                      (constrain (py i) :eq (cdr (nth i point-starts))
                                 (strength-mul +strength-weak+ weight))))
               (setf weight (* weight 2d0)))
      (loop for (start end) in '((0 1) (1 2) (2 3) (3 0))
            do (solver-add-constraints
                solver
                (list (constrain (car (nth start midpoints)) :eq
                                 (linear/ (linear+ (px start) (px end)) 2d0))
                      (constrain (cdr (nth start midpoints)) :eq
                                 (linear/ (linear+ (py start) (py end)) 2d0)))))
      (solver-add-constraints
       solver
       (append
        (loop for (a b) in '((0 2) (0 3) (1 2) (1 3))
              collect (constrain (linear+ (px a) 20d0) :le (px b) +strength-strong+))
        (loop for (a b) in '((0 1) (0 2) (3 1) (3 2))
              collect (constrain (linear+ (py a) 20d0) :le (py b) +strength-strong+))))
      (dolist (point points)
        (solver-add-constraints
         solver
         (list (constrain (car point) :ge 0d0)
               (constrain (cdr point) :ge 0d0)
               (constrain (car point) :le 500d0)
               (constrain (cdr point) :le 500d0))))
      (update-values values solver)
      (is (equal '((10d0 . 105d0) (105d0 . 200d0) (200d0 . 105d0) (105d0 . 10d0))
                 (positions midpoints)))
      (solver-add-edit-variable solver (px 2) +strength-strong+)
      (solver-add-edit-variable solver (py 2) +strength-strong+)
      (solver-suggest-value solver (px 2) 300d0)
      (solver-suggest-value solver (py 2) 400d0)
      (update-values values solver)
      (is (equal '((10d0 . 10d0) (10d0 . 200d0) (300d0 . 400d0) (200d0 . 10d0))
                 (positions points)))
      (is (equal '((10d0 . 105d0) (155d0 . 300d0) (250d0 . 205d0) (105d0 . 10d0))
                 (positions midpoints))))))

(test solver-documentation-example
  (let* ((values (make-values-table))
         (solver (make-solver))
         (window-width (make-solver-variable))
         (box1-left (make-solver-variable))
         (box1-right (make-solver-variable))
         (box2-left (make-solver-variable))
         (box2-right (make-solver-variable)))
    (solver-add-constraints
     solver
     (list (constrain window-width :ge 0d0)
           (constrain box1-left :eq 0d0)
           (constrain box2-right :eq window-width)
           (constrain box2-left :ge box1-right)
           (constrain box1-left :le box1-right)
           (constrain box2-left :le box2-right)
           (constrain (linear- box1-right box1-left) :eq 50d0 +strength-weak+)
           (constrain (linear- box2-right box2-left) :eq 100d0 +strength-weak+)))
    (solver-add-edit-variable solver window-width +strength-strong+)
    (solver-suggest-value solver window-width 300d0)
    (update-values values solver)
    (is (= 300d0 (value-of values window-width)))
    (is (= 50d0 (value-of values box1-right)))
    (is (= 200d0 (value-of values box2-left)))
    (is (= 300d0 (value-of values box2-right)))
    ;; The window is too small for both preferred widths.
    (solver-suggest-value solver window-width 75d0)
    (update-values values solver)
    (is (= 75d0 (value-of values window-width)))
    (is (= 75d0 (value-of values box2-right)))
    (is (<= (value-of values box1-right) (value-of values box2-left)))
    ;; Keeping the boxes in a 1:2 ratio gives each its share.
    (solver-add-constraint
     solver
     (constrain (linear/ (linear- box1-right box1-left) 50d0) :eq
                (linear/ (linear- box2-right box2-left) 100d0) +strength-medium+))
    (update-values values solver)
    (is (= 25d0 (value-of values box1-right)))
    (is (= 25d0 (value-of values box2-left)))
    (is (= 25d0 (solver-value solver box1-right)))))

(test solver-fetch-changes-reports-only-changes
  (let ((solver (make-solver))
        (x (make-solver-variable)))
    (solver-add-constraint solver (constrain x :eq 5d0))
    (is (equal (list (cons x 5d0)) (solver-fetch-changes solver)))
    (is (null (solver-fetch-changes solver)))))

(test solver-edit-variables
  (let ((solver (make-solver))
        (x (make-solver-variable)))
    (solver-add-constraint solver (constrain x :ge 0d0))
    (solver-add-edit-variable solver x +strength-medium+)
    (is (solver-has-edit-variable-p solver x))
    (solver-suggest-value solver x 42d0)
    (is (= 42d0 (solver-value solver x)))
    (solver-remove-edit-variable solver x)
    (is (not (solver-has-edit-variable-p solver x)))))

(test solver-errors
  (let ((solver (make-solver))
        (x (make-solver-variable)))
    (let ((constraint (constrain x :eq 1d0)))
      (solver-add-constraint solver constraint)
      (is (solver-has-constraint-p solver constraint))
      (signals duplicate-constraint (solver-add-constraint solver constraint))
      ;; An equal constraint is a different object, so it is a redundant one, not a duplicate.
      (finishes (solver-add-constraint solver (constrain x :eq 1d0))))
    (signals unsatisfiable-constraint (solver-add-constraint solver (constrain x :eq 2d0)))
    (signals unknown-constraint (solver-remove-constraint solver (constrain x :eq 1d0)))
    (signals bad-required-strength (solver-add-edit-variable solver x +strength-required+))
    (signals unknown-edit-variable (solver-suggest-value solver x 1d0))
    (signals unknown-edit-variable (solver-remove-edit-variable solver x))
    (solver-add-edit-variable solver x +strength-weak+)
    (signals duplicate-edit-variable (solver-add-edit-variable solver x +strength-weak+))))

(test solver-reset
  (let ((solver (make-solver))
        (x (make-solver-variable)))
    (solver-add-constraint solver (constrain x :eq 7d0))
    (is (= 7d0 (solver-value solver x)))
    (solver-reset solver)
    (is (= 0d0 (solver-value solver x)))
    (solver-add-constraint solver (constrain x :eq 3d0))
    (is (= 3d0 (solver-value solver x)))))
