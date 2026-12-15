;;;; src/conditions.lisp
;;;;
;;;; Conditions and restarts for errors an application can recover from, instead of panics.
;;;; Ratatui has none of this: a panic in a widget kills the program, after a hook restores the
;;;; terminal. Here a widget that fails is a condition with restarts, so an application, or the
;;;; person at the REPL, can choose what happens.
;;;;
;;;; TERMINAL-TOO-SMALL is signalled by REQUIRE-MINIMUM-SIZE, with the restarts USE-MINIMUM-SIZE
;;;; and WAIT-FOR-RESIZE. WIDGET-RENDER-ERROR is signalled by RENDER-GUARDED when a widget fails,
;;;; with the restarts SKIP-WIDGET, RENDER-PLACEHOLDER and RETRY. RENDER-WIDGET calls
;;;; RENDER-GUARDED while *RENDER-GUARD* is true, which the application loop of tuilisp-app sets.

(in-package #:tuilisp)

(define-condition tuilisp-error (error) ()
  (:documentation "The base of the errors that TUILISP signals for situations an application
can recover from."))

;;; Terminal too small

(define-condition terminal-too-small (tuilisp-error)
  ((required :initarg :required :reader terminal-too-small-required
             :documentation "The size the interface needs, as a SIZE.")
   (actual :initarg :actual :reader terminal-too-small-actual
           :documentation "The size of the area it was given, as a SIZE."))
  (:report (lambda (condition stream)
             (let ((required (terminal-too-small-required condition))
                   (actual (terminal-too-small-actual condition)))
               (format stream "The terminal is too small: ~Dx~D, but ~Dx~D is needed."
                       (size-width actual) (size-height actual)
                       (size-width required) (size-height required)))))
  (:documentation "Signalled by REQUIRE-MINIMUM-SIZE when an area is smaller than an interface
can be drawn in."))

(defun require-minimum-size (area width height)
  "AREA if it is at least WIDTH columns by HEIGHT rows. Otherwise signals TERMINAL-TOO-SMALL
with two restarts. USE-MINIMUM-SIZE returns an area as big as the minimum at the position of
AREA (widgets clip to the buffer, so drawing in it shows part of the interface). WAIT-FOR-RESIZE
returns NIL, which tells the caller to draw something that explains the problem, see
RENDER-TOO-SMALL-MESSAGE, and to try again on the next frame."
  (if (and (>= (rect-width area) width) (>= (rect-height area) height))
      area
      (restart-case
          (error 'terminal-too-small :required (size width height)
                                     :actual (rect-size area))
        (use-minimum-size ()
          :report "Draw the interface at its minimum size, clipped to the terminal."
          (rect (rect-x area) (rect-y area)
                (max width (rect-width area)) (max height (rect-height area))))
        (wait-for-resize ()
          :report "Show a message and wait for the terminal to grow."
          nil))))

(defun render-too-small-message (buffer area condition)
  "Draw in AREA of BUFFER what CONDITION, a TERMINAL-TOO-SMALL, says: the size the terminal has
and the one that is needed. Lines that do not fit are left out."
  (let ((required (terminal-too-small-required condition))
        (actual (terminal-too-small-actual condition))
        (y (rect-y area)))
    (dolist (line (list "Terminal too small"
                        (format nil "now  ~Dx~D" (size-width actual) (size-height actual))
                        (format nil "need ~Dx~D" (size-width required) (size-height required))))
      (when (< y (rect-bottom area))
        (buffer-set-stringn buffer (rect-x area) y line (rect-width area)
                            (style :fg :yellow))
        (incf y)))))

;;; Widget errors

(define-condition widget-render-error (tuilisp-error)
  ((widget :initarg :widget :reader widget-render-error-widget)
   (area :initarg :area :reader widget-render-error-area)
   (cause :initarg :cause :reader widget-render-error-cause
          :documentation "The error that RENDER signalled."))
  (:report (lambda (condition stream)
             (format stream "Rendering ~A failed: ~A"
                     (let ((*print-length* 4) (*print-level* 2) (*print-circle* t))
                       (ignore-errors (princ-to-string (widget-render-error-widget condition))))
                     (widget-render-error-cause condition))))
  (:documentation "Signalled by RENDER-GUARDED when RENDER signals an error. The original error is
WIDGET-RENDER-ERROR-CAUSE."))

(defvar *render-guard* nil
  "When true, RENDER-WIDGET draws through RENDER-GUARDED. The application loop binds it to true
around the view. It is false by default, so that a widget error is an ordinary error.")

(defun condition-message (condition)
  "The report of CONDITION as a string, which never fails."
  (handler-case (princ-to-string condition)
    (error () (format nil "~S" (type-of condition)))))

(defun render-error-placeholder (area buffer condition)
  "Draw a small red box with the message of CONDITION in AREA of BUFFER, where a widget that
failed should have been."
  (let ((area (rect-intersection area (buffer-area buffer))))
    (unless (rect-empty-p area)
      (let ((block (bordered-block :border-style (style :fg :red) :titles '("error")))
            (message (condition-message
                      (if (typep condition 'widget-render-error)
                          (widget-render-error-cause condition)
                          condition))))
        (if (and (>= (rect-width area) 3) (>= (rect-height area) 3))
            (let ((inner (block-inner block area)))
              (render block area buffer)
              (buffer-set-stringn buffer (rect-x inner) (rect-y inner) (first-line message)
                                  (rect-width inner) (style :fg :red)))
            (buffer-set-stringn buffer (rect-x area) (rect-y area) "!" (rect-width area)
                                (style :fg :red :add-modifier :bold)))))
    nil))

(defun first-line (string)
  (subseq string 0 (position #\Newline string)))

(defun render-guarded (widget area buffer &optional (state nil state-p))
  "Like RENDER, or RENDER-STATEFUL when STATE is given, but an error that RENDER signals becomes a WIDGET-RENDER-ERROR, signalled where
the error happened with these restarts: RETRY renders the widget again (useful after
redefining its RENDER method), SKIP-WIDGET draws nothing and RENDER-PLACEHOLDER draws a red box
with the message. An error in a widget that is rendered inside another guarded one belongs to
the innermost."
  (let ((cause nil))
    (loop
      (restart-case
          (return
            (handler-bind ((error (lambda (condition)
                                    (unless (typep condition 'tuilisp-error)
                                      (setf cause condition)
                                      (error 'widget-render-error :widget widget :area area
                                                                  :cause condition)))))
              (if state-p
                  (render-stateful widget area buffer state)
                  (render widget area buffer))))
        (retry ()
          :report "Render the widget again."
          nil)
        (skip-widget ()
          :report "Draw nothing where the widget goes."
          (return nil))
        (render-placeholder ()
          :report "Draw a box with the error message where the widget goes."
          (render-error-placeholder area buffer cause)
          (return nil))))))

(defun render-error-panel (buffer area condition &key (title "Error") hint)
  "Draw CONDITION as a panel that fills AREA of BUFFER: a red border with TITLE, the message
and HINT, a line of advice, in dim text."
  (let ((area (rect-intersection area (buffer-area buffer))))
    (unless (rect-empty-p area)
      (render (make-clear) area buffer)
      (render (paragraph (text (append (list (line (condition-message condition)
                                                   :style (style :fg :red)))
                                       (when hint
                                         (list (line "")
                                               (line hint :style (style :fg :dark-gray))))))
                         :block (bordered-block :titles (list title)
                                                :border-style (style :fg :red))
                         :wrap :trim)
              area buffer)))
  nil)
