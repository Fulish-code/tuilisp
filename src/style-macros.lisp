;;;; src/style-macros.lisp
;;;;
;;;; Style composition: COMPOSE-STYLE builds a style from a short list of parts, and WITH-STYLES,
;;;; DEFINE-STYLE and STYLED name and use them.
;;;;
;;;;   (with-styles ((title :yellow :bold)
;;;;                 (warning title :on :red))      ; builds on the style named before it
;;;;     (render-widget frame (paragraph (span "Careful" warning)) area))

(in-package #:tuilisp)

(defun compose-style (&rest parts)
  "A style made by applying PARTS from left to right, each on top of the ones before it. A part is
  a style (or NIL, which changes nothing),
  a modifier keyword such as :BOLD, which adds it,
  :NOT and a modifier keyword, which removes it,
  :FG, :BG or :UNDERLINE-COLOR and a color designator,
  :ON and a color designator (the background),
  a color keyword such as :RED, a color or an integer color index (the foreground), or
  a list of arguments for STYLE, such as (:FG :RED :ADD-MODIFIER :BOLD)."
  (let ((result (style)))
    (loop while parts
          do (let ((part (pop parts)))
               (flet ((argument ()
                        (when (null parts)
                          (error "COMPOSE-STYLE: ~S needs a value after it." part))
                        (pop parts)))
                 (setf result
                       (cond ((null part) result)
                             ((style-p part) (patch-style result part))
                             ((eq part :not)
                              (style-remove-modifiers result (argument)))
                             ((member part '(:fg :foreground))
                              (style-with result :fg (argument)))
                             ((member part '(:bg :background :on))
                              (style-with result :bg (argument)))
                             ((eq part :underline-color)
                              (style-with result :underline-color (argument)))
                             (t (patch-style result (ensure-style part))))))))
    result))

(defmacro with-styles ((&rest bindings) &body body)
  "Bind names to styles around BODY. Each binding is (NAME PART...), where the parts are those of
COMPOSE-STYLE and are evaluated. The bindings are made one after the other, so a
part can be the name of an earlier binding:

  (with-styles ((title :yellow :bold) (alert title :on :red)) ...)"
  `(let* ,(loop for (name . parts) in bindings
                collect `(,name (compose-style ,@parts)))
     ,@body))

(defmacro define-style (name &rest parts)
  "Define NAME as a special variable that holds the style of PARTS (see COMPOSE-STYLE), like
DEFPARAMETER: evaluating the form again changes the style, which is how a style is tuned from the
REPL while an application runs. A string before the parts is the documentation."
  (let ((documentation (when (stringp (first parts)) (pop parts))))
    `(defparameter ,name (compose-style ,@parts) ,@(when documentation (list documentation)))))

(defun styled (content &rest parts)
  "A span with CONTENT (a string) and the style of PARTS, see COMPOSE-STYLE:
(STYLED \"ok\" :green :bold)."
  (span content (apply #'compose-style parts)))
