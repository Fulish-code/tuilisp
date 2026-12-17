;;;; src/ansi.lisp
;;;;
;;;; A backend that writes ANSI/VT escape sequences to any character stream. It does not touch
;;;; the console: the terminal size comes from a function the platform layer supplies. Numbers
;;;; are written digit by digit so that the output never depends on the printer variables.

(in-package #:tuilisp)

(defconstant +ansi-scratch-size+ 4096
  "How many characters BACKEND-DRAW collects before it writes them to the stream.")

(defstruct (ansi-backend (:constructor %make-ansi-backend (stream size window-size cursor-function))
                         (:copier nil)
                         (:predicate ansi-backend-p))
  "A backend over the character stream STREAM. SIZE and WINDOW-SIZE are a SIZE or a function
that returns one; CURSOR-FUNCTION, if given, returns the real cursor POS."
  (stream nil)
  (size (size 80 24))
  (window-size (size 0 0))
  (cursor-function nil)
  (pos (pos 0 0) :type pos)
  ;; the output of BACKEND-DRAW is collected here before it goes to the stream
  (scratch (make-array +ansi-scratch-size+ :element-type 'character) :type simple-char-string)
  (fill 0 :type fixnum)
  (sgr-open nil))

(defun make-ansi-backend (stream &key (size (size 80 24)) (window-size (size 0 0)) cursor-position)
  "A backend that writes escape sequences to STREAM. SIZE is the screen size in columns and rows
and WINDOW-SIZE the size in pixels, each a SIZE or a function of no arguments that returns
one. CURSOR-POSITION, a function of no arguments that returns a POS, asks the terminal where the
cursor is; without it the backend reports where it last put the cursor."
  (%make-ansi-backend stream size window-size cursor-position))

(defun write-decimal (integer stream)
  (when (minusp integer)
    (write-char #\- stream)
    (setf integer (- integer)))
  (let ((digits '()))
    (loop do (multiple-value-bind (rest digit) (floor integer 10)
               (push (code-char (+ 48 digit)) digits)
               (setf integer rest))
          until (zerop integer))
    (dolist (digit digits)
      (write-char digit stream))))

(defun write-csi (stream final &rest params)
  "Write ESC [ PARAMS... FINAL, with the numbers separated by semicolons."
  (write-char (code-char 27) stream)
  (write-char #\[ stream)
  (loop for (param . more) on params
        do (write-decimal param stream)
           (when more
             (write-char #\; stream)))
  (write-char final stream))

(defun write-private-mode (stream number final)
  (write-char (code-char 27) stream)
  (write-string "[?" stream)
  (write-decimal number stream)
  (write-char final stream))

;;; Writing a batch of cells
;;;
;;; BACKEND-DRAW builds its output in a string that the backend keeps between calls and writes to
;;; the stream in big pieces, instead of one character at a time. The numbers of the escape
;;; sequences are written straight into it, with no lists in between.

(defun ansi-write-scratch (backend)
  "Write what the backend has collected to its stream and empty its buffer."
  (let ((fill (ansi-backend-fill backend)))
    (when (plusp fill)
      (write-string (ansi-backend-scratch backend) (ansi-backend-stream backend) :end fill)
      (setf (ansi-backend-fill backend) 0))))

(declaim (inline ansi-put-char))
(defun ansi-put-char (backend char)
  (let ((fill (ansi-backend-fill backend)))
    (when (>= fill +ansi-scratch-size+)
      (ansi-write-scratch backend)
      (setf fill 0))
    (setf (schar (ansi-backend-scratch backend) fill) char
          (ansi-backend-fill backend) (1+ fill))))

(defun ansi-put-string (backend string)
  (let ((length (length string))
        (fill (ansi-backend-fill backend)))
    (declare (type fixnum length fill))
    (cond ((= length 1)
           (ansi-put-char backend (char string 0)))
          ((<= (+ fill length) +ansi-scratch-size+)
           (replace (ansi-backend-scratch backend) string :start1 fill)
           (setf (ansi-backend-fill backend) (+ fill length)))
          (t
           (ansi-write-scratch backend)
           (if (<= length +ansi-scratch-size+)
               (progn (replace (ansi-backend-scratch backend) string)
                      (setf (ansi-backend-fill backend) length))
               ;; longer than the buffer: straight to the stream
               (write-string string (ansi-backend-stream backend)))))))

(defun ansi-put-decimal (backend integer)
  (declare (type integer integer))
  (cond
    ((typep integer '(integer 0 #.most-positive-fixnum))
     (let ((fill (ansi-backend-fill backend)))
       (declare (type fixnum fill))
       ;; the longest fixnum has 19 digits
       (when (> (+ fill 20) +ansi-scratch-size+)
         (ansi-write-scratch backend)
         (setf fill 0))
       (let ((scratch (ansi-backend-scratch backend))
             (digits (loop for rest of-type fixnum = integer then (floor rest 10)
                           for count of-type fixnum from 1
                           when (< rest 10) return count)))
         (declare (type fixnum digits))
         (loop for index of-type fixnum from (+ fill digits -1) downto fill
               for rest of-type fixnum = integer then (floor rest 10)
               do (setf (schar scratch index) (code-char (+ 48 (rem rest 10)))))
         (setf (ansi-backend-fill backend) (+ fill digits)))))
    (t
     (when (minusp integer)
       (ansi-put-char backend #\-)
       (setf integer (- integer)))
     (let ((digits '()))
       (loop do (multiple-value-bind (rest digit) (floor integer 10)
                  (push (code-char (+ 48 digit)) digits)
                  (setf integer rest))
             until (zerop integer))
       (dolist (digit digits)
         (ansi-put-char backend digit))))))

(defun ansi-put-csi (backend final first &optional second)
  "Write ESC [ FIRST ; SECOND FINAL, with SECOND left out if it is NIL."
  (ansi-put-char backend (code-char 27))
  (ansi-put-char backend #\[)
  (ansi-put-decimal backend first)
  (when second
    (ansi-put-char backend #\;)
    (ansi-put-decimal backend second))
  (ansi-put-char backend final))

(declaim (inline ansi-sgr-param))
(defun ansi-sgr-param (backend number)
  "Add the parameter NUMBER to the SGR sequence being written, which this opens if it is the first."
  (if (ansi-backend-sgr-open backend)
      (ansi-put-char backend #\;)
      (progn (ansi-put-char backend (code-char 27))
             (ansi-put-char backend #\[)
             (setf (ansi-backend-sgr-open backend) t)))
  (ansi-put-decimal backend number))

(defun ansi-sgr-close (backend)
  (when (ansi-backend-sgr-open backend)
    (ansi-put-char backend #\m)
    (setf (ansi-backend-sgr-open backend) nil)))

(defun ansi-sgr-color (backend color kind)
  "Add the SGR parameters that set COLOR as the foreground (KIND :FG), background (:BG) or
underline color (:UNDERLINE)."
  (let ((extended (ecase kind (:fg 38) (:bg 48) (:underline 58))))
    (etypecase color
      (keyword
       (if (eq color :reset)
           (ansi-sgr-param backend (ecase kind (:fg 39) (:bg 49) (:underline 59)))
           (let ((index (1- (position color *named-colors* :test #'eq))))
             (cond ((eq kind :underline)
                    (ansi-sgr-param backend extended)
                    (ansi-sgr-param backend 5)
                    (ansi-sgr-param backend index))
                   ((< index 8)
                    (ansi-sgr-param backend (+ index (if (eq kind :fg) 30 40))))
                   (t
                    (ansi-sgr-param backend (+ (- index 8) (if (eq kind :fg) 90 100))))))))
      (indexed
       (ansi-sgr-param backend extended)
       (ansi-sgr-param backend 5)
       (ansi-sgr-param backend (indexed-index color)))
      (rgb
       (ansi-sgr-param backend extended)
       (ansi-sgr-param backend 2)
       (ansi-sgr-param backend (rgb-r color))
       (ansi-sgr-param backend (rgb-g color))
       (ansi-sgr-param backend (rgb-b color))))))

(defmacro modifier-in-p (modifiers name)
  "True if the modifiers MODIFIERS include the modifier called NAME."
  `(logtest ,modifiers (load-time-value (modifier ,name))))

(defun ansi-sgr-modifiers (backend from to)
  "Add the SGR parameters that turn the modifiers FROM into TO."
  (declare (type (unsigned-byte 16) from to))
  (let* ((removed (logandc2 from to))
         (added (logandc2 to from))
         (reset-intensity (logtest removed (load-time-value (modifier :bold :dim))))
         (reset-blink (logtest removed (load-time-value (modifier :slow-blink :rapid-blink)))))
    (flet ((emit (number) (ansi-sgr-param backend number)))
      (when (modifier-in-p removed :reversed) (emit 27))
      (when reset-intensity
        (emit 22)
        (when (modifier-in-p to :dim) (emit 2))
        (when (modifier-in-p to :bold) (emit 1)))
      (when (modifier-in-p removed :italic) (emit 23))
      (when (modifier-in-p removed :underlined) (emit 24))
      (when (modifier-in-p removed :crossed-out) (emit 29))
      (when (modifier-in-p removed :hidden) (emit 28))
      (when reset-blink
        (emit 25)
        (when (modifier-in-p to :slow-blink) (emit 5))
        (when (modifier-in-p to :rapid-blink) (emit 6)))
      (when (modifier-in-p added :reversed) (emit 7))
      (when (and (modifier-in-p added :bold) (not reset-intensity)) (emit 1))
      (when (modifier-in-p added :italic) (emit 3))
      (when (modifier-in-p added :underlined) (emit 4))
      (when (and (modifier-in-p added :dim) (not reset-intensity)) (emit 2))
      (when (modifier-in-p added :crossed-out) (emit 9))
      (when (modifier-in-p added :hidden) (emit 8))
      (when (and (modifier-in-p added :slow-blink) (not reset-blink)) (emit 5))
      (when (and (modifier-in-p added :rapid-blink) (not reset-blink)) (emit 6)))))

(defmethod backend-draw ((backend ansi-backend) updates)
  (let ((fg :reset) (bg :reset) (underline :reset) (modifier 0)
        ;; where the cursor is if the next cell is drawn right after the last one
        (next-known nil) (next-x 0) (next-y 0)
        (last-x nil) (last-y 0))
    (declare (type (unsigned-byte 16) modifier))
    (setf (ansi-backend-fill backend) 0
          (ansi-backend-sgr-open backend) nil)
    (loop for (x y cell) in updates
          do (unless (and next-known (= x next-x) (= y next-y))
               (ansi-put-csi backend #\H (1+ y) (1+ x)))
             (let ((cell-modifier (cell-modifier cell)))
               (when (/= modifier cell-modifier)
                 (ansi-sgr-modifiers backend modifier cell-modifier)
                 (setf modifier cell-modifier)))
             (unless (color= fg (cell-fg cell))
               (ansi-sgr-color backend (cell-fg cell) :fg)
               (setf fg (cell-fg cell)))
             (unless (color= bg (cell-bg cell))
               (ansi-sgr-color backend (cell-bg cell) :bg)
               (setf bg (cell-bg cell)))
             (unless (color= underline (cell-underline-color cell))
               (ansi-sgr-color backend (cell-underline-color cell) :underline)
               (setf underline (cell-underline-color cell)))
             (ansi-sgr-close backend)
             (ansi-put-string backend (cell-symbol cell))
             (let ((width (cell-width cell)))
               ;; after a wide character the terminal's own width rules decide where the
               ;; cursor is, so force a move
               (setf next-known (<= width 1)
                     next-x (1+ x)
                     next-y y
                     last-x (+ x (max 1 width))
                     last-y y)))
    (when last-x
      (setf (ansi-backend-pos backend) (pos (min last-x +u16-max+) last-y))
      (when (or (not (eq fg :reset)) (not (eq bg :reset)) (not (eq underline :reset))
                (/= modifier 0))
        (ansi-put-csi backend #\m 0)))
    (ansi-write-scratch backend)))

(defmethod hide-cursor ((backend ansi-backend))
  (write-private-mode (ansi-backend-stream backend) 25 #\l))

(defmethod show-cursor ((backend ansi-backend))
  (write-private-mode (ansi-backend-stream backend) 25 #\h))

(defmethod cursor-position ((backend ansi-backend))
  (let ((function (ansi-backend-cursor-function backend)))
    (if function
        (funcall function)
        (ansi-backend-pos backend))))

(defmethod set-cursor-position ((backend ansi-backend) x &optional y)
  (multiple-value-bind (x y) (position-arguments x y)
    (write-csi (ansi-backend-stream backend) #\H (1+ y) (1+ x))
    (setf (ansi-backend-pos backend) (pos x y))))

(defmethod clear ((backend ansi-backend))
  (clear-region backend :all))

(defmethod clear-region ((backend ansi-backend) clear-type)
  (let ((stream (ansi-backend-stream backend)))
    (ecase clear-type
      (:all (write-csi stream #\J 2))
      (:after-cursor (write-csi stream #\J 0))
      (:before-cursor (write-csi stream #\J 1))
      (:current-line (write-csi stream #\K 2))
      (:until-new-line (write-csi stream #\K 0)))))

(defun ansi-size (value)
  (if (functionp value) (funcall value) value))

(defmethod backend-size ((backend ansi-backend))
  (ansi-size (ansi-backend-size backend)))

(defmethod window-size ((backend ansi-backend))
  (values (backend-size backend) (ansi-size (ansi-backend-window-size backend))))

(defmethod flush ((backend ansi-backend))
  (finish-output (ansi-backend-stream backend)))

(defmethod append-lines ((backend ansi-backend) count)
  (let ((pos (ansi-backend-pos backend))
        (height (size-height (backend-size backend))))
    (dotimes (i count)
      (write-char (code-char 10) (ansi-backend-stream backend)))
    (setf (ansi-backend-pos backend)
          (pos (pos-x pos) (min (+ (pos-y pos) count) (sat- height 1))))))

(defmethod restore-terminal ((backend ansi-backend))
  (write-csi (ansi-backend-stream backend) #\m 0)
  (flush backend))
