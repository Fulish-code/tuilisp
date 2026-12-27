;;;; scripts/demo-frames.lisp
;;;;
;;;; Type into examples/live.lisp on the test backend and write every screen as JSON lines, one
;;;; frame per line, for scripts/make-gif.py. Only the core system and tuilisp-repl/core are
;;;; needed (no terminal).
;;;;
;;;;   sbcl --non-interactive --load scripts/demo-frames.lisp frames.jsonl
;;;;   python scripts/make-gif.py frames.jsonl docs/images/live.gif

(require "asdf")

(defpackage #:tuilisp-demo-frames
  (:use #:cl))

(in-package #:tuilisp-demo-frames)

(defparameter *root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))

(push *root* (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF")))
(funcall (find-symbol "LOAD-SYSTEM" "ASDF") "tuilisp-repl/core")

;;; The example names TUILISP-APP:RUN-APP in MAIN, which is not called here.
(unless (find-package "TUILISP-APP")
  (export (intern "RUN-APP" (make-package "TUILISP-APP" :use '())) "TUILISP-APP"))

(load (merge-pathnames "examples/live.lisp" *root*) :external-format :utf-8)

(defparameter *script*
  '("(setf *value* 85)"
    "(setf *color* :magenta)"
    "(defun panel (frame area)
(render-widget frame
(make-sparkline
:data *data*
:style (style :fg *color*))
area))"
    "(setf *color* :cyan)"
    "(setf *data* (reverse (sort *data* #'<)))"
    "(setf *data* :oops)")
  "What is typed, one input after another. Each line of a form is indented by the REPL.")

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

(defun write-frame (out backend milliseconds)
  (let* ((buffer (tuilisp::test-backend-buffer backend))
         (cells (tuilisp::buffer-content buffer))
         (cursor (tuilisp:cursor-position backend)))
    (format out "{\"ms\":~D,\"cursor\":[~D,~D],\"cells\":["
            milliseconds (tuilisp:pos-x cursor) (tuilisp:pos-y cursor))
    (loop for cell across cells
          for first = t then nil
          do (unless first (write-char #\, out))
             (format out "[~A,~A,~A,~D]"
                     (json-string (or (tuilisp::cell-raw-symbol cell) " "))
                     (color-json (tuilisp::cell-fg cell))
                     (color-json (tuilisp::cell-bg cell))
                     (if (member :reversed (tuilisp::modifier-names (tuilisp::cell-modifier cell)))
                         1 0)))
    (format out "]}~%")))

(defun main (path)
  (let* ((state (funcall (find-symbol "MAKE-LIVE" "TUILISP-LIVE")))
         (backend (tuilisp:make-test-backend 100 22))
         (terminal (tuilisp:make-terminal backend)))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :external-format :utf-8)
      (flet ((frame (milliseconds)
               (tuilisp:draw terminal (lambda (frame) (tuilisp:app-view state frame)))
               (write-frame out backend milliseconds))
             (press (code)
               (tuilisp:app-update state (tuilisp:key-event code))))
        (frame 1500)
        (dolist (input *script*)
          (loop for char across input
                do (press (if (char= char #\Newline) :enter char))
                   (frame (if (char= char #\Newline) 250 45)))
          (frame 500)
          (press :enter)
          (frame 2200))
        (frame 2500)))))

(main (second sb-ext:*posix-argv*))
