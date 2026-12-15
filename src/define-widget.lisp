;;;; src/define-widget.lisp
;;;;
;;;; DEFINE-WIDGET: a widget class and its RENDER method in one form.
;;;;
;;;;   (define-widget badge
;;;;       ((text "" :doc "What the badge says.")
;;;;        (style (style :fg :black :bg :yellow)))
;;;;     (:render (area buffer)
;;;;       (buffer-set-string buffer (rect-x area) (rect-y area) text style)))
;;;;
;;;;   (render-widget frame (make-badge :text "new") area)
;;;;
;;;; The slots are variables inside the render method. Evaluating the form again redefines the
;;;; class and the method, and the objects that exist are updated: this is what makes a widget
;;;; hot-reloadable. The helpers that parse slots are shared with DEFINE-APP (src/app.lisp).

(in-package #:tuilisp)

(defclass described-object ()
  ()
  (:documentation "The base of the classes made by DEFINE-WIDGET and DEFINE-APP: they print their
declared slots."))

(defclass widget (described-object)
  ()
  (:documentation "The base class of the widgets made by DEFINE-WIDGET."))

(defgeneric declared-slot-names (object)
  (:documentation "The names of the slots that DEFINE-WIDGET or DEFINE-APP declared for the
class of OBJECT, including those of the classes it includes, for printing and inspection.")
  (:method-combination append)
  (:method append (object)
    (declare (ignore object))
    '()))

(defmethod print-object ((widget described-object) stream)
  (print-unreadable-object (widget stream :type t :identity t)
    (let ((*print-length* 5) (*print-level* 2) (*print-pretty* nil))
      (loop for name in (declared-slot-names widget)
            for first = t then nil
            do (unless first (write-char #\Space stream))
               (if (slot-boundp widget name)
                   (format stream "~(~A~)=~S" name (slot-value widget name))
                   (format stream "~(~A~)=<unbound>" name))))))

(defun definition-package (name)
  "The package where the accessors and the constructor of the widget or application NAME are
interned: the home package of NAME, so that evaluating a definition again, from any package, gives
the same names; but the current package if NAME is a symbol that it only inherits (a name that
a used package exports must not make functions in that package)."
  (let ((home (symbol-package name)))
    (if (and home
             (not (eq home *package*))
             (eq (find-symbol (symbol-name name) *package*) name))
        *package*
        (or home *package*))))

(defun parse-slot-spec (spec)
  "The name, default form and plist of options (:DOC, :TYPE) of a slot given as NAME or
(NAME DEFAULT :DOC string :TYPE type)."
  (destructuring-bind (name &optional default &rest options) (if (consp spec) spec (list spec))
    (loop for (key nil) on options by #'cddr
          unless (member key '(:doc :type))
            do (error "Unknown slot option ~S in ~S, expected :DOC or :TYPE." key spec))
    (values name default options)))

(defun slot-definition-form (class-name spec)
  "The DEFCLASS slot specifier for the slot SPEC (see PARSE-SLOT-SPEC) of CLASS-NAME, with an
initarg, an initform and a reader and writer called CLASS-NAME-SLOT-NAME."
  (multiple-value-bind (name default options) (parse-slot-spec spec)
    (let ((accessor (intern (format nil "~A-~A" (symbol-name class-name) (symbol-name name))
                            (definition-package class-name))))
      `(,name :initarg ,(intern (symbol-name name) :keyword)
              :initform ,default
              :accessor ,accessor
              ,@(when (getf options :type) (list :type (getf options :type)))
              ,@(when (getf options :doc) (list :documentation (getf options :doc)))))))

(defun slot-spec-name (spec)
  (if (consp spec) (first spec) spec))

(defun render-method-form (generic self-class area-parameters body slot-names block-p)
  "The DEFMETHOD form of GENERIC for the class SELF-CLASS. AREA-PARAMETERS is the lambda list
of the option, (AREA BUFFER) or (SELF AREA BUFFER), plus STATE for stateful widgets."
  (let* ((stateful (eq generic 'render-stateful))
         (expected (if stateful 3 2))
         (self (if (= (length area-parameters) (1+ expected)) (first area-parameters) (gensym "SELF")))
         (parameters (if (= (length area-parameters) (1+ expected))
                         (rest area-parameters)
                         area-parameters)))
    (unless (= (length parameters) expected)
      (error "The lambda list of ~(~S~) in DEFINE-WIDGET is ~:[(AREA BUFFER)~;(AREA BUFFER STATE)~], ~
              optionally with a variable for the widget first, not ~S."
             generic stateful area-parameters))
    (destructuring-bind (area buffer &optional state) parameters
      `(defmethod ,generic ((,self ,self-class) ,area ,buffer ,@(when stateful (list state)))
         (declare (ignorable ,self ,buffer ,@(when stateful (list state))))
         (with-slots ,slot-names ,self
           (let ((,area ,(if block-p
                             `(let ((frame-block (slot-value ,self 'block)))
                                (if frame-block
                                    (prog1 (block-inner frame-block ,area)
                                      (render frame-block ,area ,buffer))
                                    ,area))
                             area)))
             (declare (ignorable ,area))
             ,@body))
         nil))))

(defmacro define-widget (name slots &body options)
  "Define a widget class NAME with SLOTS, a constructor MAKE-NAME that takes the slots as
keywords, readers and writers NAME-SLOT, and the methods that draw it. A slot is SLOT or
(SLOT DEFAULT :DOC \"...\" :TYPE type); DEFAULT is a form evaluated when a widget is made.

OPTIONS are
  (:RENDER (AREA BUFFER) form...)         the method of RENDER, with the slots as variables;
  (:RENDER-STATEFUL (AREA BUFFER STATE) form...)   the method of RENDER-STATEFUL;
  (:BLOCK T)                              add a slot BLOCK: a block that is drawn around the
                                          widget, so that AREA is the area inside it;
  (:INCLUDE class...)                     superclasses;
  (:DOCUMENTATION \"...\").

The lambda list may start with a variable for the widget itself: (:RENDER (WIDGET AREA BUFFER)).
Only the slots of NAME are variables in the methods. Evaluating the form again redefines the
class and the methods, and widgets that exist are updated (the new slots get their defaults)."
  (let* ((own-names (mapcar #'slot-spec-name slots))
         (block-p (let ((option (assoc :block options))) (and option (second option))))
         (all-slots (if block-p (append slots '((block nil :doc "A block drawn around the widget."))) slots))
         (slot-names (mapcar #'slot-spec-name all-slots))
         (includes (or (loop for option in options when (eq (first option) :include) append (rest option))
                       '(widget)))
         (documentation (second (assoc :documentation options)))
         (constructor (intern (format nil "MAKE-~A" (symbol-name name))
                              (definition-package name))))
    (declare (ignorable own-names))
    (dolist (option options)
      (unless (member (first option) '(:render :render-stateful :block :include :documentation))
        (error "Unknown DEFINE-WIDGET option ~S." (first option))))
    `(progn
       (defclass ,name ,includes
         ,(mapcar (lambda (spec) (slot-definition-form name spec)) all-slots)
         ,@(when documentation `((:documentation ,documentation))))
       (defmethod declared-slot-names append ((object ,name))
         ',slot-names)
       (defun ,constructor (&rest initargs &key &allow-other-keys)
         ,(format nil "Make a ~(~A~) widget. The keywords are its slots: ~{~(~A~)~^ ~}." name slot-names)
         (apply #'make-instance ',name initargs))
       ,@(loop for option in options
               when (eq (first option) :render)
                 collect (render-method-form 'render name (second option) (cddr option)
                                             slot-names block-p)
               when (eq (first option) :render-stateful)
                 collect (render-method-form 'render-stateful name (second option) (cddr option)
                                             slot-names block-p))
       ',name)))
