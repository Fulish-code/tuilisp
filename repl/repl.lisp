;;;; repl/repl.lisp
;;;;
;;;; The REPL itself: the transcript, the editor, the session and what each key does.

(in-package #:tuilisp-repl)

(defconstant +transcript-limit+ 5000
  "How many lines of the transcript are kept.")

(defconstant +line-limit+ 4000
  "The longest line of the transcript; longer ones are broken.")

(defstruct (repl (:constructor %make-repl (session))
                 (:copier nil)
                 (:predicate repl-p))
  "A Lisp REPL: what was typed and printed, and the line being edited. See MAKE-REPL."
  (session nil :read-only t)
  (editor (make-editor) :read-only t)
  (lines '())                           ; the transcript, newest first: (KIND . STRING)
  (count 0)                             ; its length
  (open nil)                            ; true if the newest line may be continued
  (scroll 0)                            ; rows of the transcript hidden below the view
  (page 10)                             ; rows of the last view, for PageUp and PageDown
  (hint nil)                            ; a message shown in the status line
  (cursor nil)                          ; where the last view drew the cursor
  (history-file nil)
  (search nil)                          ; what Ctrl+R looks for, while it is pressed again and again
  ;; How an input is run; an application that evaluates in another thread replaces these.
  (evaluator nil)                       ; (FUNCALL evaluator REPL STRING)
  (interrupter nil)                     ; (FUNCALL interrupter REPL)
  (busy 0))                             ; inputs waiting or being evaluated

(setf (documentation 'repl-p 'function) "True if the argument is a REPL made by MAKE-REPL."
      (documentation 'repl-cursor 'function)
      "Where the last view of the REPL drew the cursor: a POS, or NIL. Give it to
SET-CURSOR-POSITION after rendering the view.")

(defun repl-package (repl)
  "The package in which REPL reads and prints."
  (session-value (repl-session repl) '*package*))

(defun repl-history (repl)
  "The inputs submitted to REPL, newest first."
  (copy-list (editor-history (repl-editor repl))))

(defun repl-text (repl)
  "The text being edited in REPL."
  (editor-text (repl-editor repl)))

(defun repl-set-text (repl text)
  "Replace the text being edited in REPL by TEXT, with the cursor at its end."
  (editor-set-text (repl-editor repl) (clean-input text))
  repl)

(defun repl-busy-p (repl)
  "True while REPL is evaluating."
  (plusp (repl-busy repl)))

(defun repl-clear (repl)
  "Empty the transcript of REPL."
  (setf (repl-lines repl) '()
        (repl-count repl) 0
        (repl-open repl) nil
        (repl-scroll repl) 0)
  repl)

(defun repl-transcript (repl)
  "The transcript of REPL as a list of (KIND . LINE), oldest first. The kinds are :INPUT,
:OUTPUT, :VALUE, :ERROR and :NOTE."
  (reverse (repl-lines repl)))

;;; Writing to the transcript

(defun printable-line (string)
  "STRING without control characters, with tabs made into spaces and terminal escape sequences
removed."
  (if (notany (lambda (char) (let ((code (char-code char))) (or (< code 32) (<= 127 code 159))))
              string)
      string
      (with-output-to-string (out)
        (let ((escape nil))
          (loop for char across string
                for code = (char-code char)
                do (cond ((eq escape :start) (setf escape (if (char= char #\[) :sequence nil)))
                         ((eq escape :sequence) (when (<= #x40 code #x7E) (setf escape nil)))
                         ((= code 27) (setf escape :start))
                         ((= code 9) (write-string "  " out))
                         ((or (< code 32) (<= 127 code 159)))
                         (t (write-char char out))))))))

(defun add-line (repl kind string)
  (push (cons kind string) (repl-lines repl))
  (when (> (incf (repl-count repl)) (+ +transcript-limit+ 500))
    ;; Trimmed now and then, not on every line.
    (setf (cdr (nthcdr (1- +transcript-limit+) (repl-lines repl))) '()
          (repl-count repl) +transcript-limit+)))

(defun repl-print (repl kind text)
  "Add TEXT to the transcript of REPL with KIND: :INPUT, :OUTPUT, :VALUE, :ERROR or :NOTE. A
:OUTPUT text that does not end in a newline is continued by the next one. Returns REPL."
  (let ((start 0)
        (length (length text))
        (continued (and (eq kind :output) (repl-open repl))))
    (loop
      (let* ((newline (position #\Newline text :start start))
             (end (or newline length))
             (piece (printable-line (subseq text start end))))
        (when (and (null newline) (= start length) (plusp start))
          (return))
        (when continued
          (setf piece (concatenate 'string (cdr (pop (repl-lines repl))) piece)
                continued nil)
          (decf (repl-count repl)))
        (loop for from from 0 by +line-limit+
              do (add-line repl kind (subseq piece from (min (length piece)
                                                             (+ from +line-limit+))))
              while (< (+ from +line-limit+) (length piece)))
        (unless newline
          (setf (repl-open repl) (eq kind :output))
          (return))
        (setf start (1+ newline)
              (repl-open repl) nil))))
  repl)

;;; Evaluation

(defun prompt-string (repl)
  (let* ((package (repl-package repl))
         (name (package-name package))
         (short (reduce (lambda (a b) (if (< (length b) (length a)) b a))
                        (package-nicknames package) :initial-value name)))
    (concatenate 'string short "> ")))

(defun echo-input (repl string emit)
  (let ((prompt (prompt-string repl)))
    (loop with start = 0
          for head = prompt then (make-string (length prompt) :initial-element #\Space)
          for newline = (position #\Newline string :start start)
          do (funcall emit :input (concatenate 'string head (subseq string start newline)))
             (if newline (setf start (1+ newline)) (return)))))

(defun run-input (repl string output emit)
  "Echo STRING and evaluate it, writing to OUTPUT and reporting to EMIT."
  (echo-input repl string emit)
  (session-evaluate (repl-session repl) string output emit))

(defun evaluate-here (repl string)
  "The default evaluator: in this thread, returning when the evaluation is done."
  (let ((output (make-string-output-stream)))
    (flet ((flush ()
             (let ((text (get-output-stream-string output)))
               (when (plusp (length text))
                 (repl-print repl :output text)))))
      (unwind-protect
           (run-input repl string output
                      (lambda (kind text)
                        (flush)
                        (repl-print repl kind text)))
        (flush)))))

(defun repl-evaluate (repl string)
  "Evaluate STRING in REPL as if it had been typed and submitted. Returns REPL."
  (setf (repl-scroll repl) 0
        (repl-hint repl) nil)
  (funcall (or (repl-evaluator repl) #'evaluate-here) repl string)
  repl)

(defun make-repl (&key (package "COMMON-LISP-USER") history-file (greeting t))
  "Make a REPL that reads in PACKAGE. With HISTORY-FILE, the history is read from that file now
and each input is added to it. GREETING false leaves the transcript empty. Give it the events
with REPL-HANDLE-EVENT and draw it with MAKE-REPL-VIEW."
  (let ((repl (%make-repl (make-session package))))
    (when history-file
      (setf (repl-history-file repl) history-file)
      (repl-load-history repl history-file))
    (when greeting
      (repl-print repl :note (format nil "~A ~A - :help for the keys, Ctrl+D to leave"
                                     (lisp-implementation-type) (lisp-implementation-version))))
    repl))

;;; History files

(defun repl-load-history (repl file)
  "Add the inputs saved in FILE to the history of REPL. A file that does not exist or cannot be
read is ignored. Returns REPL."
  (handler-case
      (with-open-file (in file :if-does-not-exist nil)
        (when in
          (with-standard-io-syntax
            (let ((*read-eval* nil))
              (loop for entry = (read in nil nil)
                    while (stringp entry)
                    do (editor-remember (repl-editor repl) entry))))))
    (error () nil))
  repl)

(defun repl-save-history (repl file)
  "Write the history of REPL to FILE, at most the newest 1000 inputs. Returns REPL."
  (let ((history (editor-history (repl-editor repl))))
    (with-open-file (out file :direction :output :if-exists :supersede
                              :if-does-not-exist :create)
      (with-standard-io-syntax
        (dolist (entry (reverse (subseq history 0 (min 1000 (length history)))))
          (prin1 (coerce entry 'simple-string) out)
          (terpri out)))))
  repl)

;;; Keys

(defparameter *help*
  "Enter        evaluate, or go to a new line while a form is open
Ctrl+O       new line (also Ctrl+J and Alt+Enter)
Tab          complete a symbol
Up, Down     move between lines, then through the history (also Ctrl+P, Ctrl+N)
Ctrl+R       search the history for what is typed
PageUp/Down  scroll
Ctrl+C       interrupt the evaluation, or clear the input
Ctrl+L       clear the screen
Ctrl+D       leave
:load FILE   load a Lisp file
:describe X  what the symbol X names
:time FORM   say how long a form takes and what it allocates
:save FILE   write the transcript to a new file
:help :clear :quit")

(defun command-argument (text name)
  "What follows the command NAME in TEXT, or NIL if TEXT is not that command with an argument."
  (let ((length (length name)))
    (and (< length (length text))
         (string-equal name text :end2 length)
         (whitespace-char-p (char text length))
         (string-trim '(#\Space #\Tab #\Newline) (subseq text length)))))

(defun command-form (text)
  "The form that the command TEXT stands for, or TEXT itself if it is not a command."
  (let (argument)
    (cond ((setf argument (command-argument text ":load"))
           (format nil "(load ~S)" (string-trim "\"" argument)))
          ((setf argument (command-argument text ":time"))
           (format nil "(time ~A)" argument))
          ((setf argument (command-argument text ":describe"))
           (format nil "(describe '~A)" (string-left-trim "'" argument)))
          (t text))))

(defun save-transcript (repl file)
  "What :save does: write the transcript to FILE, which must not exist yet."
  (handler-case
      (let ((lines (repl-transcript repl)))
        (with-open-file (out file :direction :output :if-exists nil :if-does-not-exist :create)
          (if out
              (dolist (line lines)
                (write-line (cdr line) out))
              (error "~A already exists" file)))
        (repl-print repl :note (format nil "~D lines written to ~A" (length lines) file)))
    (error (condition)
      (repl-print repl :error (format nil "Not saved: ~A" condition))))
  t)

(defun submit (repl)
  "What Enter does. Returns :QUIT or T."
  (let* ((editor (repl-editor repl))
         (text (editor-text editor))
         (trimmed (string-trim '(#\Space #\Newline) text)))
    (cond ((zerop (length trimmed)) t)
          ((string-equal trimmed ":quit") :quit)
          ((string-equal trimmed ":clear")
           (editor-set-text editor "")
           (repl-clear repl)
           t)
          ((string-equal trimmed ":help")
           (editor-set-text editor "")
           (repl-print repl :note *help*)
           (setf (repl-scroll repl) 0)
           t)
          ((command-argument trimmed ":save")
           (editor-remember editor trimmed)
           (editor-set-text editor "")
           (save-transcript repl (string-trim "\"" (command-argument trimmed ":save"))))
          ((complete-input-p text)
           (editor-remember editor trimmed)
           (editor-set-text editor "")
           (when (repl-history-file repl)
             (handler-case (repl-save-history repl (repl-history-file repl))
               (error (condition)
                 (setf (repl-history-file repl) nil)
                 (repl-print repl :error (format nil "History not saved: ~A" condition)))))
           (repl-evaluate repl (command-form trimmed))
           t)
          (t (new-line repl)))))

(defun new-line (repl)
  "Add a line at the cursor, indented as the text before it asks."
  (let* ((editor (repl-editor repl))
         (before (subseq (editor-text editor) 0 (editor-cursor editor))))
    (editor-insert editor (concatenate 'string (string #\Newline)
                                       (make-string (indentation before) :initial-element #\Space)))
    t))

(defun complete (repl)
  "What Tab does: complete the symbol before the cursor, or indent."
  (let* ((editor (repl-editor repl))
         (text (editor-text editor))
         (cursor (editor-cursor editor))
         (start (token-start text cursor)))
    (if (= start cursor)
        (editor-insert editor "  ")
        (let* ((token (subseq text start cursor))
               (found (symbol-completions token (repl-package repl)))
               (prefix (common-prefix found)))
          (cond ((null found) (setf (repl-hint repl) "No completion"))
                (t (when (> (length prefix) (length token))
                     (editor-replace editor start cursor prefix))
                   (when (rest found)
                     (setf (repl-hint repl)
                           (format nil "~D: ~{~A~^ ~}" (length found)
                                   (subseq found 0 (min 30 (length found))))))))))
    t))

(defun scroll-by (repl rows)
  (setf (repl-scroll repl) (max 0 (+ (repl-scroll repl) rows)))
  t)

(defun search-history (repl)
  "What Ctrl+R does: show an older input that contains what was typed before the first Ctrl+R."
  (let* ((editor (repl-editor repl))
         (pattern (or (repl-search repl) (editor-text editor))))
    (setf (repl-search repl) pattern)
    (unless (editor-history-search editor pattern)
      (setf (repl-hint repl) (format nil "No older input with ~S" pattern)))
    t))

(defun handle-key (repl event)
  (let* ((editor (repl-editor repl))
         (text (editor-text editor))
         (cursor (editor-cursor editor))
         (code (key-event-code event)))
    (flet ((key (code &rest modifiers)
             (apply #'key-event-matches-p event code modifiers))
           (move (position) (editor-move-to editor position) t)
           (erase (start end) (editor-replace editor start end "") t))
      (cond ((or (key :page-up)) (scroll-by repl (repl-page repl)))
            ((key :page-down) (scroll-by repl (- (repl-page repl))))
            (t
             (setf (repl-scroll repl) 0)
             (unless (key #\r :control)
               (setf (repl-search repl) nil))
             (cond ((or (key :enter :alt) (key #\o :control) (key #\j :control)) (new-line repl))
                   ((key :enter) (submit repl))
                   ((key :tab) (complete repl))
                   ((key #\c :control)
                    (cond ((and (repl-busy-p repl) (repl-interrupter repl))
                           (funcall (repl-interrupter repl) repl))
                          ((plusp (length text)) (editor-set-text editor ""))
                          (t (setf (repl-hint repl) "Ctrl+D leaves")))
                    t)
                   ((key #\d :control)
                    (cond ((zerop (length text)) :quit)
                          (t (erase cursor (next-position text cursor)))))
                   ((key #\l :control) (repl-clear repl) t)
                   ((key :up) (unless (editor-move-line editor -1)
                                (editor-history-move editor 1))
                    t)
                   ((key :down) (unless (editor-move-line editor 1)
                                  (editor-history-move editor -1))
                    t)
                   ((key #\r :control) (search-history repl))
                   ((key #\p :control) (editor-history-move editor 1) t)
                   ((key #\n :control) (editor-history-move editor -1) t)
                   ((key :left :control) (move (word-position text cursor -1)))
                   ((key :right :control) (move (word-position text cursor 1)))
                   ((key :left) (move (previous-position text cursor)))
                   ((key :right) (move (next-position text cursor)))
                   ((key :home :control) (move 0))
                   ((key :end :control) (move (length text)))
                   ((or (key :home) (key #\a :control)) (move (line-start text cursor)))
                   ((or (key :end) (key #\e :control)) (move (line-end text cursor)))
                   ((key :backspace) (erase (previous-position text cursor) cursor))
                   ((key :delete) (erase cursor (next-position text cursor)))
                   ((key #\u :control) (erase (line-start text cursor) cursor))
                   ((key #\k :control) (erase cursor (line-end text cursor)))
                   ((or (key #\w :control) (key :backspace :control) (key :backspace :alt))
                    (erase (word-position text cursor -1) cursor))
                   ((key :escape) t)
                   ((and (characterp code)
                         (not (intersection (key-modifier-names (key-event-modifiers event))
                                            '(:control :alt))))
                    (editor-insert editor (clean-input (string code)))
                    t)
                   (t nil)))))))

(defun repl-handle-event (repl event)
  "Do what EVENT asks of REPL. Returns :QUIT if the user wants to leave, T if the event was used
and NIL if it was not."
  (cond ((paste-event-p event)
         (setf (repl-hint repl) nil (repl-scroll repl) 0)
         (editor-insert (repl-editor repl) (clean-input (paste-event-text event)))
         t)
        ((mouse-event-p event)
         (case (mouse-event-kind event)
           (:scroll-up (scroll-by repl 3))
           (:scroll-down (scroll-by repl -3))))
        ((and (key-event-p event) (not (eq (key-event-kind event) :release)))
         (setf (repl-hint repl) nil)
         (handle-key repl event))
        (t nil)))
