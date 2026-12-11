;;;; src/input-parser.lisp
;;;;
;;;; Turns the characters a terminal sends into events. The parser knows nothing about where the
;;;; characters come from: a backend decodes its bytes (UTF-8) first and feeds the result.
;;;;
;;;; Handled: plain characters, control keys, Alt+key (ESC prefix), CSI and SS3 keys with xterm
;;;; modifier parameters, the kitty keyboard protocol in its CSI u form, SGR mouse reports,
;;;; bracketed paste and focus reports. Anything else is dropped without disturbing the input
;;;; that follows it.
;;;;
;;;; Choices that differ between terminals:
;;;;  - A character already carries its case, so Shift is not added for an uppercase letter. The
;;;;    kitty protocol does report Shift; it is kept and the code is made uppercase.
;;;;  - 0x08 is Ctrl+H and 0x7F is Backspace; 0x0A is Ctrl+J and 0x0D is Enter.
;;;;  - ESC [ R is F3, never a cursor position report, since this layer sends no queries.

(in-package #:tuilisp)

(defconstant +escape-code+ 27)
(defconstant +shift+ #b000001)
(defconstant +alt+ #b000010)
(defconstant +control+ #b000100)
(defconstant +max-sequence-length+ 64
  "Longer escape sequences are garbage; they are dropped instead of growing the buffer.")

(defparameter *paste-end* (format nil "~C[201~~" (code-char +escape-code+))
  "What ends a bracketed paste.")

(defstruct (input-parser (:constructor make-input-parser ())
                         (:copier nil)
                         (:predicate input-parser-p))
  "The state of an escape sequence parser. Feed it with PARSER-FEED."
  (state :ground)
  (sequence (make-array 16 :element-type 'character :adjustable t :fill-pointer 0))
  (paste (make-array 64 :element-type 'character :adjustable t :fill-pointer 0)))

(defun parser-pending-p (parser)
  "True if PARSER holds the start of an escape sequence, so that PARSER-FLUSH would produce
something if no more input arrives soon. A paste in progress does not count."
  (not (member (input-parser-state parser) '(:ground :paste))))

(defun parser-reset-sequence (parser)
  (setf (fill-pointer (input-parser-sequence parser)) 0
        (input-parser-state parser) :ground))

;;; Keys

(defun control-key (code)
  "The key code and modifiers for the control character CODE (0 to 31 or 127), as two values."
  (case code
    (0 (values #\Space +control+))
    (9 (values :tab 0))
    (13 (values :enter 0))
    (27 (values :escape 0))
    (127 (values :backspace 0))
    (t (if (<= 28 code 31)
           (values (code-char (+ code (- (char-code #\4) 28))) +control+)
           (values (code-char (+ code 96)) +control+)))))

(defun ground-key (char)
  "The key event for the single character CHAR, without a modifier other than Control."
  (let ((code (char-code char)))
    (if (or (< code 32) (= code 127))
        (multiple-value-bind (key modifiers) (control-key code)
          (%key-event key modifiers :press))
        (%key-event char 0 :press))))

(defun alt-key-event (event)
  (%key-event (key-event-code event)
              (logior (key-event-modifiers event) +alt+)
              (key-event-kind event)))

;;; CSI parameters

(defun parse-csi-parameters (string start)
  "The parameters in STRING from START as a list of fields; each field is a list of the
integers (or NIL for an empty one) between its colons. \"1;5:3\" gives ((1) (5 3))."
  (let ((fields '())
        (subfields '())
        (value nil)
        (digits nil))
    (flet ((end-subfield ()
             (push (and digits value) subfields)
             (setf value nil digits nil))
           (end-field ()
             (push (nreverse subfields) fields)
             (setf subfields '())))
      (loop for i from start below (length string)
            for char = (char string i)
            do (cond ((digit-char-p char)
                      (setf value (+ (* 10 (or value 0)) (digit-char-p char))
                            digits t))
                     ((char= char #\:) (end-subfield))
                     ((char= char #\;) (end-subfield) (end-field))))
      (end-subfield)
      (end-field))
    (nreverse fields)))

(defun field-value (fields index &optional default)
  "The first integer of the field INDEX of FIELDS, or DEFAULT if it is missing or empty."
  (or (first (nth index fields)) default))

(defun xterm-modifiers (field)
  "The modifier mask of the modifier FIELD of a key report (1 + the mask), without lock bits."
  (let ((value (first field)))
    (if (and value (plusp value))
        (logand (1- value) +all-key-modifiers+)
        0)))

(defun report-kind (field)
  "The key kind from the second subfield of the modifier FIELD (kitty protocol)."
  (case (second field)
    (2 :repeat)
    (3 :release)
    (t :press)))

(defparameter *csi-final-keys*
  '((#\A . :up) (#\B . :down) (#\C . :right) (#\D . :left) (#\H . :home) (#\F . :end)
    (#\P . (:f 1)) (#\Q . (:f 2)) (#\R . (:f 3)) (#\S . (:f 4)))
  "Keys named by the final character of a CSI sequence or the character of an SS3 sequence.")

(defun tilde-key (number)
  "The key code for the number of a CSI number ~ sequence, or NIL."
  (case number
    ((1 7) :home) (2 :insert) (3 :delete) ((4 8) :end) (5 :page-up) (6 :page-down)
    (t (let ((n (cdr (assoc number '((11 . 1) (12 . 2) (13 . 3) (14 . 4) (15 . 5) (17 . 6)
                                     (18 . 7) (19 . 8) (20 . 9) (21 . 10) (23 . 11) (24 . 12)
                                     (25 . 13) (26 . 14) (28 . 15) (29 . 16) (31 . 17)
                                     (32 . 18) (33 . 19) (34 . 20))))))
         (and n (list :f n))))))

(defun kitty-key-code (code)
  "The key code for a kitty keyboard protocol code point, or NIL for keys not represented."
  (case code
    (27 :escape) (13 :enter) (9 :tab) (127 :backspace)
    (t (cond ((<= 57376 code 57398) (list :f (- code 57376 -13)))
             ((or (< code 32) (<= 57344 code 63743) (<= #xD800 code #xDFFF)
                  (>= code char-code-limit))
              nil)
             (t (code-char code))))))

(defun csi-key-event (code fields)
  "A key event for CODE with the modifier parameters in the field list FIELDS (the second
field holds modifiers and, after a colon, the kind), or NIL if CODE is NIL."
  (when code
    (let ((modifiers (nth 1 fields)))
      (%key-event code (xterm-modifiers modifiers) (report-kind modifiers)))))

(defun csi-u-event (fields)
  "The event for the kitty keyboard protocol sequence CSI code ; modifiers:kind u."
  (let* ((code (kitty-key-code (field-value fields 0 0)))
         (modifiers (nth 1 fields))
         (mask (xterm-modifiers modifiers)))
    (when code
      ;; The protocol names the key without Shift; the character has the case that was typed.
      (when (and (characterp code) (logtest mask +shift+) (lower-case-p code))
        (setf code (char-upcase code)))
      (%key-event code mask (report-kind modifiers)))))

(defun sgr-mouse-event (fields final)
  "The mouse event for CSI < button ; column ; row M or m."
  (let* ((b (field-value fields 0 0))
         (column (max 0 (1- (field-value fields 1 1))))
         (row (max 0 (1- (field-value fields 2 1))))
         (modifiers (logior (if (logtest b 4) +shift+ 0)
                            (if (logtest b 8) +alt+ 0)
                            (if (logtest b 16) +control+ 0)))
         (low (logand b 3))
         (button (if (logtest b 128)
                     (case low (0 :back) (1 :forward) (t nil))
                     (case low (0 :left) (1 :middle) (2 :right) (t nil)))))
    (cond ((logtest b 64)
           (%mouse-event (case low (0 :scroll-up) (1 :scroll-down) (2 :scroll-left)
                           (t :scroll-right))
                         nil column row modifiers))
          ((logtest b 32)
           (if button
               (%mouse-event :drag button column row modifiers)
               (%mouse-event :moved nil column row modifiers)))
          ((null button) nil)
          (t (%mouse-event (if (char= final #\m) :up :down) button column row modifiers)))))

(defun dispatch-csi (parser)
  "Handle the complete CSI sequence in the buffer of PARSER. Returns a list of events."
  (let* ((sequence (input-parser-sequence parser))
         (length (length sequence))
         (final (char sequence (1- length)))
         (private (and (> length 1) (find (char sequence 0) "<=>?")))
         (start (if private 1 0))
         (parameters (subseq sequence start (1- length)))
         (intermediate (find-if (lambda (c) (<= #x20 (char-code c) #x2F)) parameters))
         (fields (and (not intermediate) (parse-csi-parameters parameters 0)))
         (event nil))
    (unless intermediate
      (cond ((eql private #\<)
             (when (member final '(#\M #\m))
               (setf event (sgr-mouse-event fields final))))
            (private nil)
            ((and (char= final #\I) (zerop (length parameters))) (setf event (focus-event t)))
            ((and (char= final #\O) (zerop (length parameters))) (setf event (focus-event nil)))
            ((char= final #\u) (setf event (csi-u-event fields)))
            ((char= final #\Z)
             (setf event (%key-event :backtab (logior +shift+ (xterm-modifiers (nth 1 fields)))
                                     (report-kind (nth 1 fields)))))
            ((char= final #\~)
             (let ((number (field-value fields 0)))
               (cond ((eql number 200)
                      (setf (input-parser-state parser) :paste)
                      (setf (fill-pointer (input-parser-paste parser)) 0))
                     ((eql number 27)
                      ;; xterm modifyOtherKeys: CSI 27 ; modifiers ; code ~
                      (let ((code (field-value fields 2 0)))
                        (setf event (csi-key-event (and (< 0 code char-code-limit)
                                                        (or (case code (13 :enter) (9 :tab)
                                                              (27 :escape) (127 :backspace))
                                                            (and (>= code 32) (code-char code))))
                                                   fields))))
                     (t (setf event (csi-key-event (tilde-key number) fields))))))
            (t (let ((key (cdr (assoc final *csi-final-keys*))))
                 (setf event (csi-key-event key fields))))))
    (setf (fill-pointer sequence) 0)
    (when (eq (input-parser-state parser) :csi)
      (setf (input-parser-state parser) :ground))
    (and event (list event))))

;;; The state machine

(defun feed-char (parser char)
  "Advance PARSER by CHAR. Returns a list of the events it completes."
  (let ((code (char-code char)))
    (ecase (input-parser-state parser)
      (:ground
       (if (= code +escape-code+)
           (progn (setf (input-parser-state parser) :escape) nil)
           (list (ground-key char))))
      (:escape
       (setf (input-parser-state parser) :ground)
       (cond ((char= char #\[)
              (setf (input-parser-state parser) :csi)
              nil)
             ((char= char #\O)
              (setf (input-parser-state parser) :ss3)
              nil)
             (t (list (alt-key-event (ground-key char))))))
      (:ss3
       (let ((key (cdr (assoc char *csi-final-keys*))))
         (setf (input-parser-state parser) :ground)
         (cond (key (list (%key-event key 0 :press)))
               ((char= char #\M) (list (%key-event :enter 0 :press)))
               ((= code +escape-code+)
                (setf (input-parser-state parser) :escape)
                nil)
               ((or (< code 32) (= code 127)) (feed-char parser char))
               (t nil))))
      (:csi
       (let ((sequence (input-parser-sequence parser)))
         (cond ((<= #x20 code #x3F)
                (if (< (length sequence) +max-sequence-length+)
                    (vector-push-extend char sequence)
                    (setf (fill-pointer sequence) 0
                          (input-parser-state parser) :csi-discard))
                nil)
               ((<= #x40 code #x7E)
                (vector-push-extend char sequence)
                (dispatch-csi parser))
               ((= code +escape-code+)
                (parser-reset-sequence parser)
                (setf (input-parser-state parser) :escape)
                nil)
               (t (parser-reset-sequence parser)
                  (feed-char parser char)))))
      (:csi-discard
       (cond ((<= #x20 code #x3F) nil)
             ((<= #x40 code #x7E)
              (setf (input-parser-state parser) :ground)
              nil)
             ((= code +escape-code+)
              (setf (input-parser-state parser) :escape)
              nil)
             (t (setf (input-parser-state parser) :ground)
                (feed-char parser char))))
      (:paste
       (let ((paste (input-parser-paste parser))
             (end *paste-end*))
         (vector-push-extend char paste)
         (let ((length (length paste))
               (end-length (length end)))
           (when (and (>= length end-length)
                      (string= end paste :start2 (- length end-length)))
             (let ((text (subseq paste 0 (- length end-length))))
               (setf (fill-pointer paste) 0
                     (input-parser-state parser) :ground)
               (list (paste-event text))))))))))

(defun parser-feed (parser input)
  "Feed PARSER a character or a string of characters. Returns the list of events that the
input completes, in order. A sequence split across calls is completed by the next call."
  (let ((events '()))
    (flet ((feed (char)
             (dolist (event (feed-char parser char))
               (push event events))))
      (if (characterp input)
          (feed input)
          (loop for char across input do (feed char))))
    (nreverse events)))

(defun parser-flush (parser)
  "Settle what PARSER holds when no more input is coming soon: a lone ESC is the Escape key,
ESC followed by [ or O is Alt+[ or Alt+O, and a longer incomplete sequence is dropped. A
paste in progress is kept. Returns a list of events."
  (let ((state (input-parser-state parser))
        (event nil))
    (case state
      (:escape (setf event (%key-event :escape 0 :press)))
      (:ss3 (setf event (%key-event #\O +alt+ :press)))
      (:csi (when (zerop (length (input-parser-sequence parser)))
              (setf event (%key-event #\[ +alt+ :press)))))
    (unless (eq state :paste)
      (parser-reset-sequence parser))
    (and event (list event))))

(defun parse-input (string)
  "The events in STRING, parsed from a fresh parser and then flushed."
  (let ((parser (make-input-parser)))
    (append (parser-feed parser string) (parser-flush parser))))

;;; Input modes

(defparameter *input-mode-codes*
  '((:mouse . "?1000;1002;1003;1006") (:paste . "?2004") (:focus . "?1004"))
  "The DEC private mode numbers behind each input mode. Mouse capture asks for button, drag and
motion reports in the SGR encoding.")

(defun input-mode-string (modes enable)
  "The escape sequences that turn the input MODES on (ENABLE true) or off. MODES is :MOUSE,
:PASTE, :FOCUS or a list of them; off sequences come in the reverse order."
  (let ((modes (if (listp modes) modes (list modes))))
    (with-output-to-string (out)
      (dolist (mode (if enable modes (reverse modes)))
        (let ((code (or (cdr (assoc mode *input-mode-codes*))
                        (error "Unknown input mode ~S. Known modes: ~{~S~^ ~}."
                               mode (mapcar #'car *input-mode-codes*)))))
          (format out "~C[~A~C" (code-char +escape-code+) code (if enable #\h #\l)))))))
