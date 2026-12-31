;;;; scripts/new-year-frames.lisp
;;;;
;;;; Reprogram the fireworks of examples/new-year.lisp at its prompt on the test backend, under a
;;;; line that says what is being shown, and write every screen as JSON lines for
;;;; scripts/make-gif.py. Everything typed is really evaluated by the REPL.
;;;;
;;;;   sbcl --non-interactive --load scripts/new-year-frames.lisp frames.jsonl
;;;;   python scripts/make-gif.py frames.jsonl docs/images/new-year-2027.gif

(require "asdf")

(defpackage #:tuilisp-new-year-frames
  (:use #:cl))

(in-package #:tuilisp-new-year-frames)

(defparameter *root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))

(push *root* (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF")))
(funcall (find-symbol "LOAD-SYSTEM" "ASDF") "tuilisp-repl/core")

;;; The example names TUILISP-APP:RUN-APP in MAIN, which is not called here.
(unless (find-package "TUILISP-APP")
  (export (intern "RUN-APP" (make-package "TUILISP-APP" :use '())) "TUILISP-APP"))

(load (merge-pathnames "examples/new-year.lisp" *root*) :external-format :utf-8)

(defparameter *script*
  '((("Live redefinition" "change a function while it is being used")
     "(defun shape (a)
(values (expt (sin a) 3)
(/ (- (* 13 (cos a))
(* 5 (cos (* 2 a)))
(* 2 (cos (* 3 a)))
(cos (* 4 a)))
16)))")
    (("CLOS" "add behaviour to objects that are already flying")
     "(defmethod move :after ((s spark))
(setf (color s) (pick *colors*)))")
    (("Macros" "invent the syntax you were missing")
     "(defmacro times (n &body body)
`(loop repeat ,n do ,@body))"
     "(times 9 (launch))")
    (("Batteries from 1994" "FORMAT speaks numbers")
     "(setf *sign* (format nil \"~@R\" 2027))"
     "(setf *sign* (format nil \"~:@(~R~)\" 2027))")
    (("Conditions" "a bug does not end the party")
     "(defun shape (a) (values (car a) 0))"
     "(times 2 (launch))"
     "(defun shape (a) (values (cos a) (sin a)))")))

(defun json-string (string)
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for char across string
          do (cond ((or (char= char #\") (char= char #\\))
                    (write-char #\\ out)
                    (write-char char out))
                   ((< 31 (char-code char) 127) (write-char char out))
                   (t (format out "\\u~4,'0X" (char-code char)))))
    (write-char #\" out)))

(defun color-json (color)
  (cond ((eq color :reset) "null")
        ((keywordp color) (json-string (string-downcase color)))
        (t "null")))

;;; The screen is made of three: a line above the application, the application, and the keys below.

(defun cells (backend)
  (coerce (tuilisp::buffer-content (tuilisp::test-backend-buffer backend)) 'list))

(defun write-frame (out backends cursor milliseconds)
  (format out "{\"columns\":124,\"ms\":~D,\"cursor\":[~D,~D],\"cells\":["
          milliseconds (tuilisp:pos-x cursor) (+ 2 (tuilisp:pos-y cursor)))
  (loop for cell in (mapcan #'cells backends)
        for first = t then nil
        do (unless first (write-char #\, out))
           (format out "[~A,~A,~A,~D]"
                   (json-string (or (tuilisp::cell-raw-symbol cell) " "))
                   (color-json (tuilisp::cell-fg cell))
                   (color-json (tuilisp::cell-bg cell))
                   (if (member :reversed (tuilisp::modifier-names (tuilisp::cell-modifier cell)))
                       1 0)))
  (format out "]}~%"))

(defun caption (frame step)
  (tuilisp:render-widget
   frame
   (tuilisp:line
    (list (tuilisp:span " TUILISP " (tuilisp:style :fg :black :bg :light-cyan :add-modifier :bold))
          (tuilisp:span (format nil "  ~A" (first step))
                        (tuilisp:style :fg :light-yellow :add-modifier :bold))
          (tuilisp:span (format nil "   ~A" (second step)) (tuilisp:style :fg :gray))))
   (tuilisp:frame-area frame)))

(defun keys (frame)
  (tuilisp:render-widget
   frame
   (tuilisp:make-key-hints :hints '(("Enter" "evaluate") ("Tab" "complete") ("Up" "history")))
   (tuilisp:frame-area frame)))

(defun main (path)
  (let* ((state (funcall (find-symbol "MAKE-NEW-YEAR" "NEW-YEAR")))
         (backends (list (tuilisp:make-test-backend 124 2)
                         (tuilisp:make-test-backend 124 31)
                         (tuilisp:make-test-backend 124 1)))
         (terminals (mapcar #'tuilisp:make-terminal backends))
         (step '("Happy New Year 2027" "a terminal program written in Common Lisp")))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (labels ((tick () (tuilisp:app-update state :tick))
               (press (code) (tuilisp:app-update state (tuilisp:key-event code)))
               (shot (milliseconds)
                 (tick)
                 (destructuring-bind (above app below) terminals
                   (tuilisp:draw above (lambda (frame) (caption frame step)))
                   (tuilisp:draw app (lambda (frame) (tuilisp:app-view state frame)))
                   (tuilisp:draw below #'keys))
                 (write-frame out backends (tuilisp:cursor-position (second backends))
                              milliseconds))
               (hold (frames)
                 (loop repeat frames do (shot 90))))
        (loop repeat 14 do (tick))
        (hold 18)
        (loop for (title . inputs) in *script*
              do (setf step title)
                 (hold 8)
                 (dolist (input inputs)
                   (loop for char across input
                         for i from 1
                         do (press (if (char= char #\Newline) :enter char))
                            (when (or (zerop (mod i 3)) (char= char #\Newline)) (shot 80)))
                   (hold 4)
                   (press :enter)
                   (hold 12))
                 (hold 20))
        (setf step '("All of this is TUILISP" "github.com/Fulish-code/tuilisp"))
        (loop for i below 34
              do (when (evenp i)
                   (funcall (find-symbol "LAUNCH" "NEW-YEAR")))
                 (shot 90))))))

(main (second sb-ext:*posix-argv*))
