;;;; src/ansi.lisp
;;;;
;;;; A backend that writes ANSI/VT escape sequences to any character stream. It does not touch
;;;; the console: the terminal size comes from a function the platform layer supplies. Numbers
;;;; are written digit by digit so that the output never depends on the printer variables.

(in-package #:tuilisp)

(defstruct (ansi-backend (:constructor %make-ansi-backend (stream size window-size cursor-function))
                         (:copier nil)
                         (:predicate ansi-backend-p))
  "A backend over the character stream STREAM. SIZE and WINDOW-SIZE are a SIZE or a function
that returns one; CURSOR-FUNCTION, if given, returns the real cursor POS."
  (stream nil)
  (size (size 80 24))
  (window-size (size 0 0))
  (cursor-function nil)
  (pos (pos 0 0) :type pos))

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

(defun color-sgr-params (color kind)
  "The SGR parameters that set COLOR as the foreground (KIND :FG), background (:BG) or underline
color (:UNDERLINE)."
  (let ((extended (ecase kind (:fg 38) (:bg 48) (:underline 58))))
    (etypecase color
      (keyword
       (if (eq color :reset)
           (list (ecase kind (:fg 39) (:bg 49) (:underline 59)))
           (let ((index (1- (position color *named-colors*))))
             (cond ((eq kind :underline) (list extended 5 index))
                   ((< index 8) (list (+ index (if (eq kind :fg) 30 40))))
                   (t (list (+ (- index 8) (if (eq kind :fg) 90 100))))))))
      (indexed (list extended 5 (indexed-index color)))
      (rgb (list extended 2 (rgb-r color) (rgb-g color) (rgb-b color))))))

(defun modifier-sgr-params (from to)
  "The SGR parameters that turn the modifiers FROM into TO."
  (let* ((removed (logandc2 from to))
         (added (logandc2 to from))
         (reset-intensity (logtest removed (modifier :bold :dim)))
         (reset-blink (logtest removed (modifier :slow-blink :rapid-blink)))
         (params '()))
    (flet ((emit (&rest numbers) (setf params (append params numbers)))
           (has (modifiers mask) (logtest modifiers (modifier mask))))
      (when (has removed :reversed) (emit 27))
      (when reset-intensity
        (emit 22)
        (when (has to :dim) (emit 2))
        (when (has to :bold) (emit 1)))
      (when (has removed :italic) (emit 23))
      (when (has removed :underlined) (emit 24))
      (when (has removed :crossed-out) (emit 29))
      (when (has removed :hidden) (emit 28))
      (when reset-blink
        (emit 25)
        (when (has to :slow-blink) (emit 5))
        (when (has to :rapid-blink) (emit 6)))
      (when (has added :reversed) (emit 7))
      (when (and (has added :bold) (not reset-intensity)) (emit 1))
      (when (has added :italic) (emit 3))
      (when (has added :underlined) (emit 4))
      (when (and (has added :dim) (not reset-intensity)) (emit 2))
      (when (has added :crossed-out) (emit 9))
      (when (has added :hidden) (emit 8))
      (when (and (has added :slow-blink) (not reset-blink)) (emit 5))
      (when (and (has added :rapid-blink) (not reset-blink)) (emit 6)))
    params))

(defmethod backend-draw ((backend ansi-backend) updates)
  (let ((stream (ansi-backend-stream backend))
        (fg :reset) (bg :reset) (underline :reset) (modifier 0)
        (next-pos nil)
        (last nil))
    (loop for (x y cell) in updates
          do (unless (and next-pos (= x (car next-pos)) (= y (cdr next-pos)))
               (write-csi stream #\H (1+ y) (1+ x)))
             (let ((params (and (/= modifier (cell-modifier cell))
                                (prog1 (modifier-sgr-params modifier (cell-modifier cell))
                                  (setf modifier (cell-modifier cell))))))
               (unless (equalp fg (cell-fg cell))
                 (setf params (append params (color-sgr-params (cell-fg cell) :fg))
                       fg (cell-fg cell)))
               (unless (equalp bg (cell-bg cell))
                 (setf params (append params (color-sgr-params (cell-bg cell) :bg))
                       bg (cell-bg cell)))
               (unless (equalp underline (cell-underline-color cell))
                 (setf params (append params (color-sgr-params (cell-underline-color cell)
                                                               :underline))
                       underline (cell-underline-color cell)))
               (when params
                 (apply #'write-csi stream #\m params)))
             (write-string (cell-symbol cell) stream)
             (let ((width (cell-width cell)))
               ;; after a wide character the terminal's own width rules decide where the
               ;; cursor is, so force a move
               (setf next-pos (and (<= width 1) (cons (1+ x) y))
                     last (cons (+ x (max 1 width)) y))))
    (when last
      (setf (ansi-backend-pos backend) (pos (min (car last) +u16-max+) (cdr last)))
      (when (or (not (eq fg :reset)) (not (eq bg :reset)) (not (eq underline :reset))
                (/= modifier 0))
        (write-csi stream #\m 0)))))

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
