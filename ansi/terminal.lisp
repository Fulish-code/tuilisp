;;;; ansi/terminal.lisp

(in-package #:tuilisp-ansi)

(defun console-size ()
  "The size of the terminal as a SIZE; 80x24 when standard output is not a terminal."
  (multiple-value-bind (cols rows)
      (if (uiop:os-windows-p) (windows-window-size) (unix-window-size))
    (if cols (size cols rows) (size 80 24))))

(defun console-pixel-size ()
  "The size of the terminal in pixels as a SIZE, zero where the system does not say."
  (multiple-value-bind (cols rows xpixel ypixel)
      (if (uiop:os-windows-p) (values nil nil) (unix-window-size))
    (declare (ignore rows))
    (if cols (size xpixel ypixel) (size 0 0))))

(defstruct (terminal-backend
            (:include ansi-backend)
            (:constructor %make-terminal-backend (stream size window-size cursor-function))
            (:copier nil)
            (:predicate nil))
  "An ANSI backend on the real terminal, which also undoes what it changed."
  (active nil)
  (restore-mode nil)
  (alternate-screen nil)
  (hidden-cursor nil)
  (input-modes '()))

(defun esc (control)
  (format nil "~C[~A" (code-char 27) control))

(defmethod restore-terminal ((backend terminal-backend))
  (when (terminal-backend-active backend)
    (setf (terminal-backend-active backend) nil)
    (let ((stream (tuilisp::ansi-backend-stream backend)))
      (unwind-protect
           (progn
             (when (terminal-backend-input-modes backend)
               (write-string (tuilisp:input-mode-string (terminal-backend-input-modes backend) nil)
                             stream))
             (when (terminal-backend-hidden-cursor backend)
               (write-string (esc "?25h") stream))
             (when (terminal-backend-alternate-screen backend)
               (write-string (esc "?1049l") stream))
             (call-next-method))
        (let ((restore (terminal-backend-restore-mode backend)))
          (setf (terminal-backend-restore-mode backend) nil)
          (when restore (funcall restore)))))))

(defun make-terminal-backend (&key (alternate-screen t) (hide-cursor t) events mouse paste focus)
  "An ANSI backend on standard output that has switched the console to raw mode, the alternate
screen if ALTERNATE-SCREEN and a hidden cursor if HIDE-CURSOR. RESTORE-TERMINAL undoes all of it,
and WITH-TERMINAL calls that on exit.

Output goes through a UTF-8 stream of its own (see MAKE-UTF8-OUTPUT-STREAM), and the size is
read from the OS on every call, so a resized window is noticed by the next DRAW.

EVENTS prepares the input to be read with MAKE-ANSI-EVENT-SOURCE. MOUSE, PASTE and FOCUS ask the
terminal to report mouse events, bracketed pastes and focus changes, and imply EVENTS;
RESTORE-TERMINAL turns them off again. On Windows the console reports mouse and focus as records
and has no bracketed paste, so PASTE has no effect there.

If stdin or stdout is not a terminal, raw mode is skipped and the size is 80x24: the escape
sequences still go to stdout, which is handy for redirecting to a file."
  (let* ((windows (uiop:os-windows-p))
         (stream (make-utf8-output-stream (if windows #'windows-write-octets #'unix-write-octets)))
         (backend (%make-terminal-backend stream #'console-size #'console-pixel-size nil))
         (ok nil))
    (unwind-protect
         (progn
           (setf (terminal-backend-active backend) t
                 (terminal-backend-restore-mode backend)
                 (if windows
                     (windows-enter-raw-mode :events (or events mouse paste focus) :mouse mouse)
                     (unix-enter-raw-mode)))
           (when alternate-screen
             (setf (terminal-backend-alternate-screen backend) t)
             (write-string (esc "?1049h") stream))
           (when hide-cursor
             (setf (terminal-backend-hidden-cursor backend) t)
             (write-string (esc "?25l") stream))
           (unless windows
             (let ((modes (append (and mouse '(:mouse)) (and paste '(:paste))
                                  (and focus '(:focus)))))
               (when modes
                 (setf (terminal-backend-input-modes backend) modes)
                 (write-string (tuilisp:input-mode-string modes t) stream))))
           (finish-output stream)
           (setf ok t)
           backend)
      (unless ok (restore-terminal backend)))))

(defmacro with-ansi-terminal ((var &key (viewport :fullscreen) mouse paste focus events) &body body)
  "Run BODY with VAR bound to a TUILISP terminal on the real console, as WITH-TERMINAL does with
a backend from MAKE-TERMINAL-BACKEND. VIEWPORT is as for MAKE-TERMINAL; only the fullscreen
viewport uses the alternate screen. The console is restored however BODY is left.

EVENTS, if given, is a symbol that BODY sees bound to an event source for POLL-EVENT and
READ-EVENT (see MAKE-ANSI-EVENT-SOURCE). MOUSE, PASTE and FOCUS, all off by default, make the
terminal report those events and need EVENTS."
  (let ((backend (gensym "BACKEND")) (vp (gensym "VIEWPORT")))
    (when (and (or mouse paste focus) (null events))
      (error "WITH-ANSI-TERMINAL: :MOUSE, :PASTE and :FOCUS need :EVENTS to read what they report."))
    `(let* ((,vp ,viewport)
            (,backend (make-terminal-backend :alternate-screen (eq ,vp :fullscreen)
                                             :events ,(and events t)
                                             :mouse ,mouse :paste ,paste :focus ,focus)))
       (unwind-protect
            (with-terminal (,var ,backend :viewport ,vp)
              ,(if events
                   `(let ((,events (make-ansi-event-source)))
                      ,@body)
                   `(progn ,@body)))
         (restore-terminal ,backend)))))
