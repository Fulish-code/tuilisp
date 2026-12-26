;;;; repl/run.lisp
;;;;
;;;; The REPL on the whole terminal. Evaluation happens in a thread of its own, so the screen
;;;; stays alive while something runs, output appears as it is written and Ctrl+C can stop it.

(in-package #:tuilisp-repl)

(defconstant +pending-output-limit+ 200000
  "The most characters of output that wait to be drawn; older ones are dropped.")

(defvar *interruptible* nil
  "True in the evaluation thread while it evaluates, so that an interrupt has something to stop.")

(defstruct (worker (:constructor make-worker (repl))
                   (:copier nil))
  (repl nil)
  (app nil)                             ; the application that shows it, to ask for a repaint
  (thread nil)
  (lock (bt:make-lock "tuilisp repl"))
  (wake (bt:make-condition-variable))
  (jobs '())                            ; inputs to evaluate, oldest first
  (messages '())                        ; (KIND . TEXT) for the transcript, newest first
  (output (make-string-output-stream))  ; written by the evaluation, not yet a message
  (pending 0)                           ; characters in OUTPUT
  (dropped nil)
  (stop nil))

;;; The stream that evaluated code writes to

(defclass channel-stream (trivial-gray-streams:fundamental-character-output-stream)
  ((worker :initarg :worker :reader channel-worker)
   (column :initform 0 :accessor channel-column)))

(defun channel-write (stream string start end)
  (let ((worker (channel-worker stream))
        (newline (position #\Newline string :start start :end end :from-end t)))
    (setf (channel-column stream)
          (if newline (- end newline 1) (+ (channel-column stream) (- end start))))
    (bt:with-lock-held ((worker-lock worker))
      (when (> (+ (worker-pending worker) (- end start)) +pending-output-limit+)
        (get-output-stream-string (worker-output worker))
        (setf (worker-pending worker) 0
              (worker-dropped worker) t
              start (max start (- end +pending-output-limit+))))
      (write-string string (worker-output worker) :start start :end end)
      (incf (worker-pending worker) (- end start)))))

(defmethod trivial-gray-streams:stream-write-char ((stream channel-stream) char)
  (channel-write stream (string char) 0 1)
  char)

(defmethod trivial-gray-streams:stream-write-string ((stream channel-stream) string
                                                     &optional (start 0) end)
  (channel-write stream string start (or end (length string)))
  string)

(defmethod trivial-gray-streams:stream-line-column ((stream channel-stream))
  (channel-column stream))

;;; Messages between the two threads

(defun flush-output (worker)
  "Make the output written so far a message. The lock is held."
  (when (worker-dropped worker)
    (push (cons :note "; ... output dropped ...") (worker-messages worker))
    (setf (worker-dropped worker) nil))
  (when (plusp (worker-pending worker))
    (push (cons :output (get-output-stream-string (worker-output worker)))
          (worker-messages worker))
    (setf (worker-pending worker) 0)))

(defun post (worker kind text)
  (bt:with-lock-held ((worker-lock worker))
    (flush-output worker)
    (push (cons kind text) (worker-messages worker))))

(defun drain-worker (worker)
  "Move what the evaluation produced into the transcript. Called by the thread that draws."
  (let ((repl (worker-repl worker))
        (messages (bt:with-lock-held ((worker-lock worker))
                    (flush-output worker)
                    (shiftf (worker-messages worker) '()))))
    (loop for (kind . text) in (reverse messages)
          do (case kind
               (:done (setf (repl-busy repl) (max 0 (1- (repl-busy repl)))))
               (:repaint (when (worker-app worker)
                           (tuilisp-app:app-send (worker-app worker) :repaint)))
               (t (repl-print repl kind text))))))

;;; The evaluation thread

(defun next-job (worker)
  (bt:with-lock-held ((worker-lock worker))
    (loop until (or (worker-jobs worker) (worker-stop worker))
          do (bt:condition-wait (worker-wake worker) (worker-lock worker)))
    (unless (worker-stop worker)
      (pop (worker-jobs worker)))))

(defun work (worker)
  (let ((output (make-instance 'channel-stream :worker worker))
        (emit (lambda (kind text) (post worker kind text))))
    (loop for job = (next-job worker)
          while job
          do (unwind-protect
                  (when (eq (catch 'interrupt
                              (let ((*interruptible* t))
                                (when (run-input (worker-repl worker) job output emit)
                                  (post worker :repaint ""))
                                nil))
                            :interrupted)
                    (post worker :note "; Interrupted"))
               (post worker :done "")))))

(defun submit-job (worker string)
  (incf (repl-busy (worker-repl worker)))
  (bt:with-lock-held ((worker-lock worker))
    (setf (worker-jobs worker) (append (worker-jobs worker) (list string)))
    (bt:condition-notify (worker-wake worker))))

(defun interrupt-worker (worker)
  "Stop what is being evaluated and forget what waits."
  (bt:with-lock-held ((worker-lock worker))
    (decf (repl-busy (worker-repl worker)) (length (worker-jobs worker)))
    (setf (worker-jobs worker) '()))
  (bt:interrupt-thread (worker-thread worker)
                       (lambda ()
                         (when *interruptible*
                           (setf *interruptible* nil)
                           (throw 'interrupt :interrupted)))))

(defun start-worker (repl)
  "Give REPL a thread that evaluates its inputs. Returns the worker; end it with STOP-WORKER."
  (let ((worker (make-worker repl)))
    (setf (worker-thread worker) (bt:make-thread (lambda () (work worker))
                                                 :name "TUILISP REPL evaluation")
          (repl-evaluator repl) (lambda (repl string)
                                  (declare (ignore repl))
                                  (submit-job worker string))
          (repl-interrupter repl) (lambda (repl)
                                    (declare (ignore repl))
                                    (interrupt-worker worker)))
    worker))

(defun stop-worker (worker)
  (let ((thread (worker-thread worker))
        (repl (worker-repl worker)))
    (bt:with-lock-held ((worker-lock worker))
      (setf (worker-stop worker) t)
      (bt:condition-notify (worker-wake worker)))
    (when (repl-busy-p repl)
      (interrupt-worker worker))
    (loop repeat 200
          while (bt:thread-alive-p thread)
          do (sleep 0.01))
    (when (bt:thread-alive-p thread)
      (bt:destroy-thread thread))
    (setf (repl-evaluator repl) nil
          (repl-interrupter repl) nil
          (repl-busy repl) 0)))

;;; The application

(define-app repl-screen
    (worker)
  (:view (screen frame)
    (setf (worker-app worker) tuilisp-app:*current-app*)
    (let ((repl (worker-repl worker)))
      (drain-worker worker)
      (render-widget frame (make-repl-view :repl repl) (frame-area frame))
      (when (repl-cursor repl)
        (set-cursor-position frame (repl-cursor repl)))))
  (:update (screen message)
    ;; Ctrl+L, and an evaluation that ran out of memory, write the whole screen again: something
    ;; else may have written on the terminal.
    (when (and (worker-app worker)
               (or (eq message :repaint) (key-event-matches-p message #\l :control)))
      (clear (tuilisp-app:app-terminal (worker-app worker))))
    (unless (eq message :repaint)
      (when (eq (repl-handle-event (worker-repl worker) message) :quit)
        :quit))))

(defun default-history-file ()
  (merge-pathnames ".tuilisp-repl-history" (user-homedir-pathname)))

(defun repl (&key (package "COMMON-LISP-USER") (history-file (default-history-file)) mouse
                  backend events)
  "Open a Lisp REPL on the terminal and return when the user leaves it with Ctrl+D or :quit.

  :PACKAGE       the package to start in
  :HISTORY-FILE  where the inputs are kept between sessions (~/.tuilisp-repl-history); NIL for
                 nowhere
  :MOUSE         true to scroll with the wheel; the terminal then stops selecting text with a
                 plain drag (hold Shift to select)
  :BACKEND :EVENTS  replace the terminal, for tests

Returns the REPL object, so that a later call can look at its transcript."
  (let* ((repl (make-repl :package package :history-file history-file))
         (worker (start-worker repl)))
    (unwind-protect
         (let ((app (tuilisp-app:run-app (make-repl-screen :worker worker)
                                         :name 'repl :backend backend :events events
                                         :refresh 0.05 :ctrl-c-quits nil :paste t
                                         :mouse mouse)))
           (let ((failure (tuilisp-app:app-last-error app)))
             (when failure
               (format *error-output* "~&The REPL caught an error of its own: ~A~%"
                       (tuilisp-app:app-failure-message failure)))))
      (stop-worker worker))
    repl))
