;;;; src/cassowary.lisp
;;;;
;;;; An incremental Cassowary constraint solver: linear expressions over variables, constraints
;;;; with strengths, and a dual-simplex solver with edit variables.
;;;; Port of the `kasuari` crate 0.4 (src/{solver,row,strength,constraint,expression,term,
;;;; variable,relations}.rs), which is what Ratatui's layout is built on.
;;;;
;;;; All numbers are DOUBLE-FLOAT, like Rust's f64, and the same epsilon (1d-8) decides when a
;;;; coefficient counts as zero. Variables, terms, expressions and constraints are immutable.
;;;; Constraints are compared by identity, as in kasuari: adding the very same constraint object
;;;; twice is an error, adding two equal ones is not.
;;;;
;;;; Rust's HashMap iterates in a random order, and kasuari's results do not depend on it. Here
;;;; Lisp hash tables are used, so the pivoting order is whatever the implementation yields.

(in-package #:tuilisp)

;;; Strengths
;;;
;;; A strength is a double between 0 and +STRENGTH-REQUIRED+. A constraint with a lower strength
;;; may be violated when the solver cannot satisfy everything.

(defconstant +strength-required+ 1001001000d0
  "The strength of a constraint that must be satisfied.")
(defconstant +strength-strong+ 1000000d0
  "The strength of a strong constraint, lower than required.")
(defconstant +strength-medium+ 1000d0
  "The strength of a medium constraint, lower than strong.")
(defconstant +strength-weak+ 1d0
  "The strength of a weak constraint, lower than medium.")
(defconstant +strength-zero+ 0d0
  "The lowest strength, zero.")

(defun strength (value)
  "VALUE as a strength: a double clamped to the range [0, +STRENGTH-REQUIRED+]."
  (max +strength-zero+ (min +strength-required+ (float value 1d0))))

(defun strength-create (strong medium weak &optional (multiplier 1d0))
  "A strength built from STRONG, MEDIUM and WEAK weights, each scaled by MULTIPLIER and clipped
to 0..1000 before being applied to its level."
  (flet ((part (weight level)
           (* (max 0d0 (min 1000d0 (* (float weight 1d0) (float multiplier 1d0)))) level)))
    (strength (+ (part strong +strength-strong+)
                 (part medium +strength-medium+)
                 (part weak +strength-weak+)))))

(defun strength-add (a b)
  "The sum of the strengths A and B, as a strength."
  (strength (+ a b)))
(defun strength-sub (a b)
  "The strength A minus the strength B, as a strength (not below zero)."
  (strength (- a b)))
(defun strength-mul (strength factor)
  "STRENGTH multiplied by the number FACTOR, as a strength."
  (strength (* strength (float factor 1d0))))
(defun strength-div (strength divisor)
  "STRENGTH divided by the number DIVISOR, as a strength."
  (strength (/ strength (float divisor 1d0))))

;;; Variables

(defvar *variable-counter* 0)

(defstruct (solver-variable (:constructor %make-solver-variable (id))
                            (:copier nil)
                            (:predicate solver-variable-p))
  "A variable the solver can assign a value to. Every call to MAKE-SOLVER-VARIABLE returns a
distinct variable."
  (id 0 :type fixnum :read-only t))

(defun make-solver-variable ()
  "A new solver variable, different from every other one."
  (%make-solver-variable (incf *variable-counter*)))

(defmethod print-object ((v solver-variable) stream)
  (with-debug-output (v stream)
    (format stream "~D" (solver-variable-id v))))

;;; Terms and expressions

(defstruct (linear-term (:constructor %linear-term (variable coefficient))
                        (:copier nil)
                        (:predicate linear-term-p))
  "A variable times a coefficient."
  (variable nil :type solver-variable :read-only t)
  (coefficient 1d0 :type double-float :read-only t))

(defun linear-term (variable &optional (coefficient 1d0))
  "The term COEFFICIENT times VARIABLE. COEFFICIENT is 1 by default."
  (%linear-term variable (float coefficient 1d0)))

(defmethod print-object ((term linear-term) stream)
  (with-debug-output (term stream)
    (format stream "~F ~S" (linear-term-coefficient term) (linear-term-variable term))))

(defstruct (linear-expression (:constructor %linear-expression (terms constant))
                              (:copier nil)
                              (:predicate linear-expression-p))
  "A sum of terms plus a constant. Terms are kept in order and are not merged."
  (terms nil :type list :read-only t)
  (constant 0d0 :type double-float :read-only t))

(defun linear-expression (&optional terms (constant 0d0))
  "An expression made of the list TERMS (of LINEAR-TERMs) and CONSTANT."
  (%linear-expression terms (float constant 1d0)))

(defmethod print-object ((e linear-expression) stream)
  (with-debug-output (e stream)
    (format stream "~S ~F" (linear-expression-terms e) (linear-expression-constant e))))

(defun to-linear-expression (x)
  "The expression for a number, variable, term or expression."
  (etypecase x
    (linear-expression x)
    (linear-term (%linear-expression (list x) 0d0))
    (solver-variable (%linear-expression (list (%linear-term x 1d0)) 0d0))
    (real (%linear-expression nil (float x 1d0)))))

(defun linear-neg (x)
  "The opposite of X."
  (let ((e (to-linear-expression x)))
    (%linear-expression (mapcar (lambda (term)
                                  (%linear-term (linear-term-variable term)
                                                (- (linear-term-coefficient term))))
                                (linear-expression-terms e))
                        (- (linear-expression-constant e)))))

(defun linear+ (a b)
  "A plus B, where each is a number, variable, term or expression."
  (let ((a (to-linear-expression a))
        (b (to-linear-expression b)))
    (%linear-expression (append (linear-expression-terms a) (linear-expression-terms b))
                        (+ (linear-expression-constant a) (linear-expression-constant b)))))

(defun linear- (a b)
  "A minus B, where each is a number, variable, term or expression."
  (let ((a (to-linear-expression a))
        (b (linear-neg b)))
    (%linear-expression (append (linear-expression-terms a) (linear-expression-terms b))
                        (+ (linear-expression-constant a) (linear-expression-constant b)))))

(defun linear* (x factor)
  "X multiplied by the number FACTOR."
  (let ((e (to-linear-expression x))
        (k (float factor 1d0)))
    (%linear-expression (mapcar (lambda (term)
                                  (%linear-term (linear-term-variable term)
                                                (* (linear-term-coefficient term) k)))
                                (linear-expression-terms e))
                        (* (linear-expression-constant e) k))))

(defun linear/ (x divisor)
  "X divided by the number DIVISOR."
  (let ((e (to-linear-expression x))
        (k (float divisor 1d0)))
    (%linear-expression (mapcar (lambda (term)
                                  (%linear-term (linear-term-variable term)
                                                (/ (linear-term-coefficient term) k)))
                                (linear-expression-terms e))
                        (/ (linear-expression-constant e) k))))

;;; Constraints

(deftype relational-operator ()
  "The operator of a solver constraint: :LE (at most), :EQ (equal) or :GE (at least)."
  '(member :le :eq :ge))

(defstruct (linear-constraint (:constructor %linear-constraint (expression operator strength))
                              (:copier nil)
                              (:predicate linear-constraint-p))
  "EXPRESSION OPERATOR 0, enforced with the given STRENGTH. OPERATOR is :LE, :EQ or :GE."
  (expression nil :type linear-expression :read-only t)
  (operator :eq :type relational-operator :read-only t)
  (strength +strength-required+ :type double-float :read-only t))

(defun linear-constraint (expression operator &optional (strength +strength-required+))
  "The constraint EXPRESSION OPERATOR 0 with STRENGTH (required by default). OPERATOR is :LE, :EQ
  or :GE."
  (%linear-constraint (to-linear-expression expression) operator (strength strength)))

(defmethod print-object ((c linear-constraint) stream)
  (with-debug-output (c stream)
    (format stream "~S ~S 0 ~F" (linear-constraint-expression c) (linear-constraint-operator c)
            (linear-constraint-strength c))))

(defun constrain (lhs operator rhs &optional (strength +strength-required+))
  "The constraint LHS OPERATOR RHS, where OPERATOR is :LE, :EQ or :GE and LHS and RHS are
numbers, variables, terms or expressions. Kasuari writes it `lhs |EQ(strength)| rhs`."
  (linear-constraint (linear- lhs rhs) operator strength))

;;; Errors

(define-condition solver-error (error) ()
  (:documentation "Base type of every error the solver signals."))

(define-condition duplicate-constraint (solver-error) ()
  (:report "The constraint was already added to the solver.")
  (:documentation "Signalled when a constraint that is already in the solver is added again."))

(define-condition unsatisfiable-constraint (solver-error) ()
  (:report "The constraint cannot be satisfied.")
  (:documentation "Signalled when a required constraint conflicts with the ones already in the solver."))

(define-condition unknown-constraint (solver-error) ()
  (:report "The constraint is not in the solver.")
  (:documentation "Signalled when a constraint that is not in the solver is removed."))

(define-condition duplicate-edit-variable (solver-error) ()
  (:report "The variable is already an edit variable.")
  (:documentation "Signalled when a variable that is already an edit variable is made one again."))

(define-condition unknown-edit-variable (solver-error) ()
  (:report "The variable is not an edit variable.")
  (:documentation "Signalled when a variable that is not an edit variable is used as one."))

(define-condition bad-required-strength (solver-error) ()
  (:report "An edit variable cannot have the required strength.")
  (:documentation "Signalled when an edit variable is given the required strength, which it cannot have."))

(define-condition internal-solver-error (solver-error)
  ((message :initarg :message :reader internal-solver-error-message))
  (:report (lambda (condition stream)
             (format stream "The solver entered an invalid state (~A)."
                     (internal-solver-error-message condition))))
  (:documentation "The solver reached a state it should never reach."))

(defun internal-error (message)
  (error 'internal-solver-error :message message))

;;; Symbols
;;;
;;; The solver's internal symbols are fixnums: the id times 8 plus the kind. The id is unique
;;; within a solver; the invalid symbol is 0.

(defconstant +sym-invalid+ 0)
(defconstant +sym-external+ 1)
(defconstant +sym-slack+ 2)
(defconstant +sym-error+ 3)
(defconstant +sym-dummy+ 4)

(declaim (inline make-sym sym-kind))

(defun make-sym (id kind) (+ (* id 8) kind))
(defun sym-kind (sym) (logand sym 7))

;;; Rows

(defconstant +epsilon+ 1d-8)

(declaim (inline near-zero-p))

(defun near-zero-p (value)
  (declare (type double-float value))
  (if (< value 0d0)
      (< (- value) +epsilon+)
      (< value +epsilon+)))

(defstruct (tab-row (:constructor make-tab-row (&optional (constant 0d0)))
                    (:copier nil))
  "A row of the tableau: CONSTANT plus the sum of coefficient times symbol in CELLS."
  (cells (make-hash-table) :type hash-table)
  (constant 0d0 :type double-float))

(defun copy-tab-row (row)
  (let ((copy (make-tab-row (tab-row-constant row)))
        (cells (tab-row-cells row)))
    (maphash (lambda (sym coefficient) (setf (gethash sym (tab-row-cells copy)) coefficient))
             cells)
    copy))

(defun row-add (row value)
  "Add VALUE to the constant of ROW and return the new constant."
  (incf (tab-row-constant row) value))

(defun row-insert-symbol (row sym coefficient)
  (declare (type double-float coefficient))
  (let ((cells (tab-row-cells row)))
    (multiple-value-bind (old found) (gethash sym cells)
      (if found
          (let ((new (+ old coefficient)))
            (if (near-zero-p new)
                (remhash sym cells)
                (setf (gethash sym cells) new)))
          (unless (near-zero-p coefficient)
            (setf (gethash sym cells) coefficient))))))

(defun row-insert-row (row other coefficient)
  "Add OTHER times COEFFICIENT to ROW. True if the constant of ROW changed."
  (declare (type double-float coefficient))
  (let ((constant-diff (* (tab-row-constant other) coefficient)))
    (incf (tab-row-constant row) constant-diff)
    (maphash (lambda (sym value) (row-insert-symbol row sym (* value coefficient)))
             (tab-row-cells other))
    (/= constant-diff 0d0)))

(defun row-reverse-sign (row)
  (setf (tab-row-constant row) (- (tab-row-constant row)))
  (let ((cells (tab-row-cells row)))
    (maphash (lambda (sym value) (setf (gethash sym cells) (- value))) cells)))

(defun row-solve-for-symbol (row sym)
  "Rewrite ROW = 0 as SYM = ROW. SYM must be in ROW."
  (let* ((cells (tab-row-cells row))
         (coefficient (/ -1d0 (gethash sym cells))))
    (remhash sym cells)
    (setf (tab-row-constant row) (* (tab-row-constant row) coefficient))
    (maphash (lambda (key value) (setf (gethash key cells) (* value coefficient))) cells)))

(defun row-solve-for-symbols (row lhs rhs)
  (row-insert-symbol row lhs -1d0)
  (row-solve-for-symbol row rhs))

(defun row-coefficient-for (row sym)
  (gethash sym (tab-row-cells row) 0d0))

(defun row-substitute (row sym other)
  "Replace SYM in ROW by the row OTHER. True if the constant of ROW changed."
  (multiple-value-bind (coefficient found) (gethash sym (tab-row-cells row))
    (when found
      (remhash sym (tab-row-cells row))
      (row-insert-row row other coefficient))))

;;; Solver

(defstruct (var-data (:constructor make-var-data (sym)) (:copier nil))
  (value nil)                         ; NIL until the first fetch; plays the role of NaN
  (sym 0 :type fixnum)
  (count 0 :type fixnum))

(defstruct (edit-info (:copier nil))
  marker other constraint (constant 0d0 :type double-float))

(defstruct (solver (:constructor %make-solver ())
                   (:copier nil)
                   (:predicate solver-p))
  "An incremental Cassowary solver. Add constraints, optionally make variables editable and
suggest values for them, then read the results with SOLVER-FETCH-CHANGES or SOLVER-VALUE."
  (constraints (make-hash-table :test 'eq))     ; constraint -> (marker . other)
  (var-data (make-hash-table :test 'eq))        ; variable -> VAR-DATA
  (var-for-symbol (make-hash-table))
  (public-changes nil)
  (changed (make-hash-table :test 'eq))
  (should-clear-changes nil)
  (rows (make-hash-table))
  (edits (make-hash-table :test 'eq))           ; variable -> EDIT-INFO
  (infeasible-rows nil)                         ; a stack, never holds external symbols
  (objective (make-tab-row))
  (artificial nil)
  (id-tick 1 :type fixnum))

(defun make-solver ()
  "A new solver with no constraints."
  (%make-solver))

(defmethod print-object ((s solver) stream)
  (with-debug-output (s stream)
    (format stream "~D constraints" (hash-table-count (solver-constraints s)))))

(defun solver-reset (solver)
  "Remove every constraint and variable from SOLVER."
  (clrhash (solver-rows solver))
  (clrhash (solver-constraints solver))
  (clrhash (solver-var-data solver))
  (clrhash (solver-var-for-symbol solver))
  (clrhash (solver-changed solver))
  (setf (solver-should-clear-changes solver) nil)
  (clrhash (solver-edits solver))
  (setf (solver-infeasible-rows solver) nil
        (solver-objective solver) (make-tab-row)
        (solver-artificial solver) nil
        (solver-id-tick solver) 1)
  solver)

(defun var-changed (solver variable)
  (when (solver-should-clear-changes solver)
    (clrhash (solver-changed solver))
    (setf (solver-should-clear-changes solver) nil))
  (setf (gethash variable (solver-changed solver)) t))

(defun new-sym (solver kind)
  (prog1 (make-sym (solver-id-tick solver) kind)
    (incf (solver-id-tick solver))))

(defun var-symbol (solver variable)
  "The external symbol of VARIABLE, created on first use. Counts one more reference to it."
  (let ((data (gethash variable (solver-var-data solver))))
    (unless data
      (let ((sym (new-sym solver +sym-external+)))
        (setf (gethash sym (solver-var-for-symbol solver)) variable)
        (setf data (make-var-data sym)
              (gethash variable (solver-var-data solver)) data)))
    (incf (var-data-count data))
    (var-data-sym data)))

(defun create-row (solver constraint)
  "Make the row for CONSTRAINT, with the slack, error and dummy symbols it needs. Returns the
row and the marker and other symbols of the constraint."
  (let* ((expression (linear-constraint-expression constraint))
         (row (make-tab-row (linear-expression-constant expression)))
         (operator (linear-constraint-operator constraint))
         (strength (linear-constraint-strength constraint))
         (objective (solver-objective solver))
         (marker +sym-invalid+)
         (other +sym-invalid+))
    ;; Substitute the current basic variables into the row.
    (dolist (term (linear-expression-terms expression))
      (let ((coefficient (linear-term-coefficient term)))
        (unless (near-zero-p coefficient)
          (let* ((sym (var-symbol solver (linear-term-variable term)))
                 (basic (gethash sym (solver-rows solver))))
            (if basic
                (row-insert-row row basic coefficient)
                (row-insert-symbol row sym coefficient))))))
    (ecase operator
      ((:ge :le)
       (let ((coefficient (if (eq operator :le) 1d0 -1d0))
             (slack (new-sym solver +sym-slack+)))
         (row-insert-symbol row slack coefficient)
         (setf marker slack)
         (when (< strength +strength-required+)
           (let ((err (new-sym solver +sym-error+)))
             (row-insert-symbol row err (- coefficient))
             (row-insert-symbol objective err strength)
             (setf other err)))))
      (:eq
       (if (< strength +strength-required+)
           (let* ((errplus (new-sym solver +sym-error+))
                  (errminus (new-sym solver +sym-error+)))
             (row-insert-symbol row errplus -1d0)
             (row-insert-symbol row errminus 1d0)
             (row-insert-symbol objective errplus strength)
             (row-insert-symbol objective errminus strength)
             (setf marker errplus
                   other errminus))
           (let ((dummy (new-sym solver +sym-dummy+)))
             (row-insert-symbol row dummy 1d0)
             (setf marker dummy)))))
    ;; Keep the constant positive.
    (when (< (tab-row-constant row) 0d0)
      (row-reverse-sign row))
    (values row marker other)))

(defun slack-or-error-p (sym)
  (let ((kind (sym-kind sym)))
    (or (= kind +sym-slack+) (= kind +sym-error+))))

(defun choose-subject (row marker other)
  "The symbol to solve ROW for, or the invalid symbol if there is none."
  (block nil
    (maphash (lambda (sym coefficient)
               (declare (ignore coefficient))
               (when (= (sym-kind sym) +sym-external+)
                 (return sym)))
             (tab-row-cells row))
    (when (and (slack-or-error-p marker)
               (< (row-coefficient-for row marker) 0d0))
      (return marker))
    (when (and (slack-or-error-p other)
               (< (row-coefficient-for row other) 0d0))
      (return other))
    +sym-invalid+))

(defun all-dummies-p (row)
  (block nil
    (maphash (lambda (sym coefficient)
               (declare (ignore coefficient))
               (unless (= (sym-kind sym) +sym-dummy+)
                 (return nil)))
             (tab-row-cells row))
    t))

(defun any-pivotable-symbol (row)
  (block nil
    (maphash (lambda (sym coefficient)
               (declare (ignore coefficient))
               (when (slack-or-error-p sym)
                 (return sym)))
             (tab-row-cells row))
    +sym-invalid+))

(defun solver-substitute (solver sym row)
  "Replace SYM by ROW in every other row, the objective and the artificial objective."
  (maphash (lambda (other-sym other-row)
             (let ((constant-changed (row-substitute other-row sym row)))
               (if (= (sym-kind other-sym) +sym-external+)
                   (when constant-changed
                     (var-changed solver (gethash other-sym (solver-var-for-symbol solver))))
                   (when (< (tab-row-constant other-row) 0d0)
                     (push other-sym (solver-infeasible-rows solver))))))
           (solver-rows solver))
  (row-substitute (solver-objective solver) sym row)
  (when (solver-artificial solver)
    (row-substitute (solver-artificial solver) sym row)))

(defun entering-symbol (objective)
  (block nil
    (maphash (lambda (sym value)
               (when (and (/= (sym-kind sym) +sym-dummy+) (< value 0d0))
                 (return sym)))
             (tab-row-cells objective))
    +sym-invalid+))

(defun dual-entering-symbol (solver row)
  (let ((entering +sym-invalid+)
        (ratio nil))
    (maphash (lambda (sym value)
               (when (and (> value 0d0) (/= (sym-kind sym) +sym-dummy+))
                 (let ((r (/ (row-coefficient-for (solver-objective solver) sym) value)))
                   (when (or (null ratio) (< r ratio))
                     (setf ratio r
                           entering sym)))))
             (tab-row-cells row))
    entering))

(defun leaving-row (solver entering)
  "Remove and return the row that leaves the basis when ENTERING enters it, and its symbol."
  (let ((ratio nil)
        (found nil))
    (maphash (lambda (sym row)
               (when (/= (sym-kind sym) +sym-external+)
                 (let ((temp (row-coefficient-for row entering)))
                   (when (< temp 0d0)
                     (let ((temp-ratio (/ (- (tab-row-constant row)) temp)))
                       (when (or (null ratio) (< temp-ratio ratio))
                         (setf ratio temp-ratio
                               found sym)))))))
             (solver-rows solver))
    (when found
      (let ((row (gethash found (solver-rows solver))))
        (remhash found (solver-rows solver))
        (values found row)))))

(defun marker-leaving-row (solver marker)
  "Remove and return the row to pivot MARKER into the basis with, and its symbol."
  (let ((r1 nil) (r2 nil)
        (first nil) (second nil) (third nil))
    (maphash (lambda (sym row)
               (let ((c (row-coefficient-for row marker)))
                 (unless (= c 0d0)
                   (cond ((= (sym-kind sym) +sym-external+)
                          (setf third sym))
                         ((< c 0d0)
                          (let ((r (/ (- (tab-row-constant row)) c)))
                            (when (or (null r1) (< r r1))
                              (setf r1 r
                                    first sym))))
                         (t
                          (let ((r (/ (tab-row-constant row) c)))
                            (when (or (null r2) (< r r2))
                              (setf r2 r
                                    second sym))))))))
             (solver-rows solver))
    (let ((sym (or first second third)))
      (when sym
        (let ((row (gethash sym (solver-rows solver))))
          (when (and (= (sym-kind sym) +sym-external+) (/= (tab-row-constant row) 0d0))
            (var-changed solver (gethash sym (solver-var-for-symbol solver))))
          (remhash sym (solver-rows solver))
          (values sym row))))))

(defun solver-optimize (solver target)
  "Run the primal simplex on the objective, or on the artificial objective if TARGET is
:ARTIFICIAL."
  (loop
    (let ((entering (entering-symbol (if (eq target :artificial)
                                         (solver-artificial solver)
                                         (solver-objective solver)))))
      (when (= (sym-kind entering) +sym-invalid+)
        (return))
      (multiple-value-bind (leaving row) (leaving-row solver entering)
        (unless leaving
          (internal-error "the objective is unbounded"))
        (row-solve-for-symbols row leaving entering)
        (solver-substitute solver entering row)
        (when (and (= (sym-kind entering) +sym-external+) (/= (tab-row-constant row) 0d0))
          (var-changed solver (gethash entering (solver-var-for-symbol solver))))
        (setf (gethash entering (solver-rows solver)) row)))))

(defun solver-dual-optimize (solver)
  (loop
    (when (null (solver-infeasible-rows solver))
      (return))
    (let* ((leaving (pop (solver-infeasible-rows solver)))
           (row (gethash leaving (solver-rows solver))))
      (when (and row (< (tab-row-constant row) 0d0))
        (remhash leaving (solver-rows solver))
        (let ((entering (dual-entering-symbol solver row)))
          (when (= (sym-kind entering) +sym-invalid+)
            (internal-error "dual optimize failed"))
          (row-solve-for-symbols row leaving entering)
          (solver-substitute solver entering row)
          (when (and (= (sym-kind entering) +sym-external+) (/= (tab-row-constant row) 0d0))
            (var-changed solver (gethash entering (solver-var-for-symbol solver))))
          (setf (gethash entering (solver-rows solver)) row))))))

(defun add-with-artificial-variable (solver row)
  "Add ROW using an artificial variable. True if the row is satisfiable."
  (let ((art (new-sym solver +sym-slack+)))
    (setf (gethash art (solver-rows solver)) (copy-tab-row row))
    (setf (solver-artificial solver) (copy-tab-row row))
    (solver-optimize solver :artificial)
    (let ((success (near-zero-p (tab-row-constant (solver-artificial solver)))))
      (setf (solver-artificial solver) nil)
      ;; If the artificial variable is still basic, pivot it out of the basis.
      (let ((art-row (gethash art (solver-rows solver))))
        (when art-row
          (remhash art (solver-rows solver))
          (when (zerop (hash-table-count (tab-row-cells art-row)))
            (return-from add-with-artificial-variable success))
          (let ((entering (any-pivotable-symbol art-row)))
            (when (= (sym-kind entering) +sym-invalid+)
              (return-from add-with-artificial-variable nil))
            (row-solve-for-symbols art-row art entering)
            (solver-substitute solver entering art-row)
            (setf (gethash entering (solver-rows solver)) art-row))))
      (maphash (lambda (sym other-row)
                 (declare (ignore sym))
                 (remhash art (tab-row-cells other-row)))
               (solver-rows solver))
      (remhash art (tab-row-cells (solver-objective solver)))
      success)))

(defun solver-add-constraint (solver constraint)
  "Add CONSTRAINT to SOLVER. Signals DUPLICATE-CONSTRAINT if that very object was already
added and UNSATISFIABLE-CONSTRAINT if it conflicts with the required constraints."
  (when (nth-value 1 (gethash constraint (solver-constraints solver)))
    (error 'duplicate-constraint))
  (multiple-value-bind (row marker other) (create-row solver constraint)
    (let ((subject (choose-subject row marker other)))
      ;; A row made only of dummies is redundant if its constant is zero and unsatisfiable
      ;; otherwise.
      (when (and (= (sym-kind subject) +sym-invalid+) (all-dummies-p row))
        (if (near-zero-p (tab-row-constant row))
            (setf subject marker)
            (error 'unsatisfiable-constraint)))
      (if (= (sym-kind subject) +sym-invalid+)
          (unless (add-with-artificial-variable solver row)
            (error 'unsatisfiable-constraint))
          (progn
            (row-solve-for-symbol row subject)
            (solver-substitute solver subject row)
            (when (and (= (sym-kind subject) +sym-external+) (/= (tab-row-constant row) 0d0))
              (var-changed solver (gethash subject (solver-var-for-symbol solver))))
            (setf (gethash subject (solver-rows solver)) row)))
      (setf (gethash constraint (solver-constraints solver)) (cons marker other))
      (solver-optimize solver :objective)
      nil)))

(defun solver-add-constraints (solver constraints)
  "Add each of the constraints in the list CONSTRAINTS to SOLVER, as SOLVER-ADD-CONSTRAINT does
  one by one."
  (dolist (constraint constraints)
    (solver-add-constraint solver constraint)))

(defun remove-marker-effects (solver marker strength)
  (let ((row (gethash marker (solver-rows solver))))
    (if row
        (row-insert-row (solver-objective solver) row (- strength))
        (row-insert-symbol (solver-objective solver) marker (- strength)))))

(defun solver-remove-constraint (solver constraint)
  "Remove CONSTRAINT from SOLVER. Signals UNKNOWN-CONSTRAINT if it was not added."
  (multiple-value-bind (tag found) (gethash constraint (solver-constraints solver))
    (unless found
      (error 'unknown-constraint))
    (remhash constraint (solver-constraints solver))
    (let ((marker (car tag))
          (other (cdr tag))
          (strength (linear-constraint-strength constraint)))
      ;; Remove the error effects from the objective before pivoting.
      (when (= (sym-kind marker) +sym-error+)
        (remove-marker-effects solver marker strength))
      (when (= (sym-kind other) +sym-error+)
        (remove-marker-effects solver other strength))
      ;; If the marker is basic, drop its row; otherwise pivot it into the basis first.
      (if (nth-value 1 (gethash marker (solver-rows solver)))
          (remhash marker (solver-rows solver))
          (multiple-value-bind (leaving row) (marker-leaving-row solver marker)
            (unless leaving
              (internal-error "failed to find leaving row"))
            (row-solve-for-symbols row leaving marker)
            (solver-substitute solver marker row)))
      (solver-optimize solver :objective)
      ;; Forget the variables that no remaining constraint uses.
      (dolist (term (linear-expression-terms (linear-constraint-expression constraint)))
        (unless (near-zero-p (linear-term-coefficient term))
          (let ((data (gethash (linear-term-variable term) (solver-var-data solver))))
            (when (and data (zerop (decf (var-data-count data))))
              (remhash (var-data-sym data) (solver-var-for-symbol solver))
              (remhash (linear-term-variable term) (solver-var-data solver))))))
      nil)))

(defun solver-has-constraint-p (solver constraint)
  "True if CONSTRAINT, that very object, was added to SOLVER and not removed."
  (nth-value 1 (gethash constraint (solver-constraints solver))))

(defun solver-add-edit-variable (solver variable strength)
  "Make VARIABLE editable with STRENGTH, which must be lower than +STRENGTH-REQUIRED+."
  (when (nth-value 1 (gethash variable (solver-edits solver)))
    (error 'duplicate-edit-variable))
  (when (= strength +strength-required+)
    (error 'bad-required-strength))
  (let ((constraint (constrain variable :eq 0d0 strength)))
    (solver-add-constraint solver constraint)
    (let ((tag (gethash constraint (solver-constraints solver))))
      (setf (gethash variable (solver-edits solver))
            (make-edit-info :marker (car tag) :other (cdr tag) :constraint constraint))))
  nil)

(defun solver-remove-edit-variable (solver variable)
  "Make VARIABLE not editable any more. Signals UNKNOWN-EDIT-VARIABLE if it is not an edit
  variable of SOLVER."
  (multiple-value-bind (info found) (gethash variable (solver-edits solver))
    (unless found
      (error 'unknown-edit-variable))
    (remhash variable (solver-edits solver))
    (handler-case (solver-remove-constraint solver (edit-info-constraint info))
      (unknown-constraint ()
        (internal-error "edit constraint not in system"))))
  nil)

(defun solver-has-edit-variable-p (solver variable)
  "True if VARIABLE is an edit variable of SOLVER."
  (nth-value 1 (gethash variable (solver-edits solver))))

(defun solver-suggest-value (solver variable value)
  "Suggest VALUE for the edit variable VARIABLE and re-solve."
  (let ((info (gethash variable (solver-edits solver))))
    (unless info
      (error 'unknown-edit-variable))
    (let* ((value (float value 1d0))
           (delta (- value (edit-info-constant info)))
           (marker (edit-info-marker info))
           (other (edit-info-other info))
           (rows (solver-rows solver))
           (marker-row (gethash marker rows))
           (other-row (gethash other rows)))
      (setf (edit-info-constant info) value)
      ;; The marker and other symbols are never external.
      (cond (marker-row
             (when (< (row-add marker-row (- delta)) 0d0)
               (push marker (solver-infeasible-rows solver))))
            (other-row
             (when (< (row-add other-row delta) 0d0)
               (push other (solver-infeasible-rows solver))))
            (t
             (maphash (lambda (sym row)
                        (let* ((coefficient (row-coefficient-for row marker))
                               (diff (* delta coefficient)))
                          (when (and (/= diff 0d0) (= (sym-kind sym) +sym-external+))
                            (var-changed solver (gethash sym (solver-var-for-symbol solver))))
                          (when (and (/= coefficient 0d0)
                                     (< (row-add row diff) 0d0)
                                     (/= (sym-kind sym) +sym-external+))
                            (push sym (solver-infeasible-rows solver)))))
                      rows)))
      (solver-dual-optimize solver)
      nil)))

(defun solver-fetch-changes (solver)
  "The variables whose value changed since the last call, as a list of (variable . value).
The first call after a change returns the changes; calling it twice in a row with nothing in
between returns nothing the second time. Variables the solver has not changed keep value 0."
  (if (solver-should-clear-changes solver)
      (progn (clrhash (solver-changed solver))
             (setf (solver-should-clear-changes solver) nil))
      (setf (solver-should-clear-changes solver) t))
  (let ((changes '()))
    (maphash (lambda (variable flag)
               (declare (ignore flag))
               (let ((data (gethash variable (solver-var-data solver))))
                 (when data
                   (let* ((row (gethash (var-data-sym data) (solver-rows solver)))
                          (new (if row (tab-row-constant row) 0d0))
                          (old (var-data-value data)))
                     (unless (and old (= old new))
                       (push (cons variable new) changes)
                       (setf (var-data-value data) new))))))
             (solver-changed solver))
    (setf (solver-public-changes solver) (nreverse changes))))

(defun solver-value (solver variable)
  "The current value of VARIABLE, 0 if the solver does not know it."
  (let* ((data (gethash variable (solver-var-data solver)))
         (row (and data (gethash (var-data-sym data) (solver-rows solver)))))
    (if row (tab-row-constant row) 0d0)))
