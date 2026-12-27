;;;; repl/view.lisp
;;;;
;;;; Drawing a REPL: the transcript, the input under it as in a terminal, and a status line.

(in-package #:tuilisp-repl)

(defun wrap-line (string width)
  "STRING cut into pieces of at most WIDTH columns, as a list of (START . PIECE)."
  (cond ((<= (string-width string) width) (list (cons 0 string)))
        (t (let ((rows '())
                 (start 0)
                 (position 0)
                 (used 0))
             (dolist (grapheme (string-graphemes string))
               (let ((w (string-cell-width grapheme)))
                 (when (and (> (+ used w) width) (> position start))
                   (push (cons start (subseq string start position)) rows)
                   (setf start position used 0))
                 (incf used w)
                 (incf position (length grapheme))))
             (push (cons start (subseq string start)) rows)
             (nreverse rows)))))

(defun input-rows (repl width)
  "The rows that show the text being edited, each (STYLE-KIND . STRING), and as three more values
the row and the column of the cursor among them and, for each row, the part of the text it shows:
(START END HEAD), HEAD being the characters of the prompt before it."
  (let* ((editor (repl-editor repl))
         (text (editor-text editor))
         (cursor (editor-cursor editor))
         (prompt (prompt-string repl))
         (indent (make-string (length prompt) :initial-element #\Space))
         (rows '())
         (parts '())
         (count 0)
         (cursor-row 0)
         (cursor-column 0)
         (start 0))
    (loop for head = prompt then indent
          for newline = (position #\Newline text :start start)
          do (let* ((end (or newline (length text)))
                    (line (concatenate 'string head (subseq text start end)))
                    ;; the cursor, as a position in LINE, if it is on this line
                    (at (and (<= start cursor end) (+ (length head) (- cursor start)))))
               (loop for (row . rest) on (wrap-line line width)
                     do (push (cons :input (cdr row)) rows)
                        (let ((skip (max 0 (- (length head) (car row)))))
                          (push (list (+ start (max 0 (- (car row) (length head))))
                                      (+ start (max 0 (- (+ (car row) (length (cdr row)))
                                                         (length head))))
                                      (min skip (length (cdr row))))
                                parts))
                        (when (and at (>= at (car row))
                                   (or (null rest) (< at (car (first rest)))))
                          (setf cursor-row count
                                cursor-column (string-width
                                               (subseq (cdr row) 0 (- at (car row))))))
                        (incf count))
               (when (and at (>= cursor-column width))
                 ;; the line fills the row exactly: the cursor goes to the next one
                 (push (cons :input "") rows)
                 (push (list end end 0) parts)
                 (setf cursor-row count cursor-column 0)
                 (incf count)))
             (if newline (setf start (1+ newline)) (return)))
    (values (nreverse rows) cursor-row cursor-column (nreverse parts))))

(defun highlight (buffer area input parts top from to style)
  "Add STYLE to the characters from FROM to TO of the text being edited, whose rows INPUT and
PARTS (from INPUT-ROWS) start TOP rows below the top of AREA."
  (loop for (nil . string) in input
        for (start end head) in parts
        for y from (+ (rect-y area) top)
        for low = (max from start)
        for high = (min to end)
        do (when (and (< low high) (<= (rect-y area) y) (< y (+ (rect-y area) (rect-height area))))
             (let ((x (string-width (subseq string 0 (+ head (- low start)))))
                   (width (string-width (subseq string (+ head (- low start))
                                                (+ head (- high start))))))
               (buffer-set-style buffer (rect (+ (rect-x area) x) y width 1) style)))))

(defun transcript-rows (repl width needed)
  "At least NEEDED rows from the end of the transcript, or all of them, oldest first."
  (let ((rows '())
        (count 0))
    (dolist (line (repl-lines repl))
      (when (>= count needed) (return))
      (loop for row in (reverse (wrap-line (cdr line) width))
            do (push (cons (car line) (cdr row)) rows)
               (incf count)))
    (values rows count)))

(defun kind-style (kind)
  (case kind
    (:input (style :add-modifier :bold))
    (:value (style :fg :cyan))
    (:error (style :fg :red))
    (:note (style :fg :dark-gray))
    (t (style))))

(defun render-repl (repl area buffer)
  (setf (repl-cursor repl) nil)
  (unless (rect-empty-p area)
    (let* ((width (rect-width area))
           (status-p (> (rect-height area) 1))
           (height (if status-p (1- (rect-height area)) (rect-height area))))
      (setf (repl-page repl) (max 1 (1- height)))
      (multiple-value-bind (input cursor-row cursor-column parts) (input-rows repl width)
        (let ((input-count (length input)))
          (multiple-value-bind (above above-count)
              (transcript-rows repl width (+ height (repl-scroll repl)))
            (let* ((total (+ above-count input-count))
                   (scroll (min (repl-scroll repl) (max 0 (- total height))))
                   (first (max 0 (- total height scroll))))
              ;; Keep the cursor in sight when the input is taller than the screen.
              (when (zerop scroll)
                (setf first (min first (+ above-count cursor-row))))
              (setf (repl-scroll repl) scroll)
              (loop for row in (nthcdr first (append above input))
                    for y from (rect-y area) below (+ (rect-y area) height)
                    do (buffer-set-stringn buffer (rect-x area) y (cdr row) width
                                           (kind-style (car row))))
              (let ((text (editor-text (repl-editor repl)))
                    (shown (rect (rect-x area) (rect-y area) width height)))
                (when (<= (length text) 4000) ; looked at on every frame
                  (loop for (kind from to) in (text-regions text)
                        do (highlight buffer shown input parts (- above-count first) from to
                                      (if (eq kind :string)
                                          (style :fg :green)
                                          (style :fg :dark-gray)))))
                (multiple-value-bind (open close)
                    (matching-paren text (editor-cursor (repl-editor repl)))
                  (when open
                    (dolist (at (list open close))
                      (highlight buffer shown input parts (- above-count first) at (1+ at)
                                 (style :fg :yellow :add-modifier :underlined))))))
              (let ((y (- (+ above-count cursor-row) first)))
                (when (< -1 y height)
                  (setf (repl-cursor repl)
                        (pos (+ (rect-x area) (min cursor-column (1- width)))
                             (+ (rect-y area) y)))))))))
      (when status-p
        (let ((y (+ (rect-y area) height))
              (style (style :add-modifier :reversed)))
          (buffer-set-style buffer (rect (rect-x area) y width 1) style)
          (buffer-set-stringn
           buffer (rect-x area) y
           (format nil " ~A | ~A"
                   (package-name (repl-package repl))
                   (cond ((repl-hint repl))
                         ((repl-busy-p repl) "evaluating... Ctrl+C interrupts")
                         ((plusp (repl-scroll repl)) "scrolled: PageDown goes back")
                         (t "Enter evaluates  Tab completes  :help")))
           width style))))))

(define-widget repl-view
    ((repl nil :doc "The REPL to draw, made by MAKE-REPL."))
  (:documentation "Draws a REPL: the transcript, the input and a status line. After rendering it,
REPL-CURSOR says where the cursor goes.")
  (:render (area buffer)
    (when repl
      (render-repl repl area buffer))))
