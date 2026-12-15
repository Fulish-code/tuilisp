;;;; src/layout-dsl.lisp
;;;;
;;;; WITH-LAYOUT: split an area and name the parts.
;;;;
;;;;   (with-layout (:vertical 3 (:fill 1) 1 :in frame) (header body footer)
;;;;     (render-widget frame (title) header)
;;;;     ...)
;;;;
;;;; is the same as binding the list that SPLIT returns with DESTRUCTURING-BIND, with the layout
;;;; built from the constraints. It uses the layout solver of src/layout.lisp, so the areas are
;;;; those Ratatui would compute.

(in-package #:tuilisp)

(defparameter *with-layout-options* '(:in :margin :horizontal-margin :vertical-margin :flex :spacing)
  "The keywords that end the constraints of WITH-LAYOUT and give options.")

(defun layout-constraint-form (spec)
  "The form that evaluates to the constraint written as SPEC in WITH-LAYOUT: an integer is a
length, (:KIND ARGUMENT...) is a constraint with its arguments evaluated, a bare keyword such as
:FILL is that constraint with the argument 1, and any other form is evaluated and has to give a
constraint designator."
  (cond ((integerp spec) `(list :length ,spec))
        ((and (consp spec) (keywordp (first spec))) `(list ,@spec))
        ((eq spec :fill) '(list :fill 1))
        (t spec)))

(defun ensure-area (designator)
  "The area DESIGNATOR stands for: a rect, or a frame, which stands for its area."
  (etypecase designator
    (rect designator)
    (frame (frame-area designator))))

(defmacro with-layout ((direction &rest specification) names &body body)
  "Split an area along DIRECTION (:VERTICAL or :HORIZONTAL) and bind NAMES to the parts, in
order, around BODY. SPECIFICATION is the constraints, then options:

  (with-layout (:horizontal (:percentage 30) (:fill 1) :in area :spacing 1) (menu content) ...)

A constraint is an integer (a length), (:LENGTH n), (:MIN n), (:MAX n), (:PERCENTAGE n),
(:RATIO a b), (:FILL n) or a bare :FILL; their arguments are evaluated. Any other form is evaluated
and has to give a constraint designator. The options are :IN (required: a rect or a frame), :MARGIN,
:HORIZONTAL-MARGIN, :VERTICAL-MARGIN, :FLEX and :SPACING, which are those of LAYOUT. A name that is
NIL or called _ is not bound. An error is signalled if the layout does not make as many parts as
there are names."
  (let* ((split-at (or (position-if (lambda (x) (member x *with-layout-options*)) specification)
                       (length specification)))
         (constraints (subseq specification 0 split-at))
         (options (subseq specification split-at)))
    (unless (evenp (length options))
      (error "WITH-LAYOUT: the options ~S are not keyword and value pairs." options))
    (loop for (key nil) on options by #'cddr
          unless (member key *with-layout-options*)
            do (error "WITH-LAYOUT: unknown option ~S, expected one of ~{~S~^ ~}."
                      key *with-layout-options*))
    (unless (getf options :in)
      (error "WITH-LAYOUT needs :IN, the area to split."))
    (unless (member direction '(:vertical :horizontal))
      (error "WITH-LAYOUT: the direction is :VERTICAL or :HORIZONTAL, not ~S." direction))
    (unless (= (length constraints) (length names))
      (error "WITH-LAYOUT: ~D constraints but ~D names." (length constraints) (length names)))
    (let ((variables (let ((n 0))
                       (mapcar (lambda (name)
                                 (if (or (null name) (string= (symbol-name name) "_"))
                                     (gensym (format nil "UNUSED~D-" (incf n)))
                                     name))
                               names))))
      `(destructuring-bind ,variables
           (layout-areas (layout ,direction (list ,@(mapcar #'layout-constraint-form constraints))
                                 ,@(loop for (key value) on options by #'cddr
                                         unless (eq key :in) append (list key value)))
                         (ensure-area ,(getf options :in))
                         ,(length names))
         (declare (ignorable ,@variables))
         ,@body))))
