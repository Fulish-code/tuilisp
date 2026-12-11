;;;; ansi/input.lisp
;;;;
;;;; Reading events from the console. On Unix, raw bytes from stdin are decoded as UTF-8 and fed
;;;; to the escape sequence parser of the core. On Windows, console input records are translated
;;;; directly. Resizes are found by comparing the window size, not with SIGWINCH: signal
;;;; handlers are not portable across implementations, and the console has no such signal.

(in-package #:tuilisp-ansi)

;;; UTF-8 decoding

(defstruct (utf8-decoder (:constructor make-utf8-decoder ())
                         (:copier nil))
  "Decodes UTF-8 one octet at a time."
  (remaining 0)
  (code 0)
  (minimum 0))

(defun utf8-decode-octet (decoder octet)
  "Advance DECODER by OCTET. Returns the list of characters that this completes: none inside a
sequence, one normally, and U+FFFD for each malformed sequence (one octet after it, if that
octet was what exposed the error)."
  (flet ((replacement () (code-char #xFFFD))
         (start (remaining bits minimum)
           (setf (utf8-decoder-remaining decoder) remaining
                 (utf8-decoder-code decoder) bits
                 (utf8-decoder-minimum decoder) minimum)
           '()))
    (cond ((plusp (utf8-decoder-remaining decoder))
           (cond ((= (logand octet #xC0) #x80)
                  (setf (utf8-decoder-code decoder)
                        (logior (ash (utf8-decoder-code decoder) 6) (logand octet #x3F)))
                  (when (zerop (decf (utf8-decoder-remaining decoder)))
                    (let ((code (utf8-decoder-code decoder)))
                      (list (if (and (>= code (utf8-decoder-minimum decoder))
                                     (<= code #x10FFFF)
                                     (not (<= #xD800 code #xDFFF))
                                     (< code char-code-limit))
                                (code-char code)
                                (replacement))))))
                 (t (setf (utf8-decoder-remaining decoder) 0)
                    (cons (replacement) (utf8-decode-octet decoder octet)))))
          ((< octet #x80) (list (code-char octet)))
          ((<= #xC2 octet #xDF) (start 1 (logand octet #x1F) #x80))
          ((<= #xE0 octet #xEF) (start 2 (logand octet #x0F) #x800))
          ((<= #xF0 octet #xF4) (start 3 (logand octet #x07) #x10000))
          (t (list (replacement))))))

(defun utf8-decode-octets (decoder octets)
  "The list of characters that the vector OCTETS completes in DECODER."
  (loop for octet across octets
        append (utf8-decode-octet decoder octet)))

;;; Windows records to events

(defstruct (windows-input-state (:constructor make-windows-input-state ())
                                (:copier nil))
  "What translating console records remembers between them."
  (high-surrogate nil)
  (buttons 0))

(defconstant +key-shift+ (tuilisp:key-modifiers :shift))
(defconstant +key-alt+ (tuilisp:key-modifiers :alt))
(defconstant +key-control+ (tuilisp:key-modifiers :control))

(defconstant +windows-shift+ #x10)
(defconstant +windows-alt+ #x3 "LEFT_ALT_PRESSED or RIGHT_ALT_PRESSED.")
(defconstant +windows-control+ #xC "LEFT_CTRL_PRESSED or RIGHT_CTRL_PRESSED.")

(defun windows-key-modifiers (control-state)
  "The key modifier mask for the dwControlKeyState of a record."
  (tuilisp:key-modifiers (and (logtest control-state +windows-shift+) :shift)
                         (and (logtest control-state +windows-alt+) :alt)
                         (and (logtest control-state +windows-control+) :control)))

(defun windows-virtual-key (virtual-key)
  "The key code of the virtual-key code VIRTUAL-KEY if it is a named key, or NIL."
  (case virtual-key
    (#x08 :backspace) (#x09 :tab) (#x0D :enter) (#x1B :escape)
    (#x21 :page-up) (#x22 :page-down) (#x23 :end) (#x24 :home)
    (#x25 :left) (#x26 :up) (#x27 :right) (#x28 :down) (#x2D :insert) (#x2E :delete)
    (t (when (<= #x70 virtual-key #x87)
         (list :f (1+ (- virtual-key #x70)))))))

(defun windows-key-code (virtual-key unit modifiers)
  "The key code and modifier mask for a key press given its virtual-key code, the character UNIT
it produced (0 for none) and the modifiers it came with. NIL for keys that are not events, such
as a lone Shift."
  (let ((named (windows-virtual-key virtual-key))
        (letter-or-digit (or (<= (char-code #\A) virtual-key (char-code #\Z))
                             (<= (char-code #\0) virtual-key (char-code #\9)))))
    (flet ((from-virtual-key ()
             (code-char (if (<= (char-code #\A) virtual-key (char-code #\Z))
                            (+ virtual-key 32)
                            virtual-key))))
      (cond ((and (eq named :tab) (logtest modifiers +key-shift+))
             (values :backtab modifiers))
            (named (values named modifiers))
            ((and (>= unit 32) (/= unit 127))
             ;; AltGr arrives as Ctrl+Alt with the character it made; the character is the key.
             (let ((altgr (= (logand modifiers (logior +key-control+ +key-alt+))
                             (logior +key-control+ +key-alt+))))
               (values (code-char unit)
                       (logandc2 modifiers
                                 (logior +key-shift+
                                         (if altgr (logior +key-control+ +key-alt+) 0))))))
            ((and (<= 1 unit 26) letter-or-digit)
             (values (code-char (+ unit 96)) (logior modifiers +key-control+)))
            ((and (zerop unit) (or letter-or-digit (= virtual-key 32))
                  (logtest modifiers (logior +key-control+ +key-alt+)))
             (values (if (= virtual-key 32) #\Space (from-virtual-key)) modifiers))
            (t nil)))))

(defun windows-key-events (state down-p repeat virtual-key unit control-state)
  "The events for a KEY_EVENT record: DOWN-P, REPEAT (the repeat count), VIRTUAL-KEY (wVirtualKeyCode),
UNIT (the UTF-16 unit in uChar) and CONTROL-STATE (dwControlKeyState). STATE is a
WINDOWS-INPUT-STATE, which joins a pair of units that arrive in two records. A key held down is
a press followed by repeats; every key also produces a release."
  (let ((modifiers (windows-key-modifiers control-state)))
    (cond ((<= #xD800 unit #xDBFF)
           (when down-p (setf (windows-input-state-high-surrogate state) unit))
           '())
          ((<= #xDC00 unit #xDFFF)
           (let ((high (windows-input-state-high-surrogate state)))
             (setf (windows-input-state-high-surrogate state) nil)
             (when (and down-p high)
               (let ((code (+ #x10000 (ash (- high #xD800) 10) (- unit #xDC00))))
                 (when (< code char-code-limit)
                   (list (tuilisp:key-event (code-char code) :modifiers (logandc2 modifiers +key-shift+))))))))
          (t
           (when down-p (setf (windows-input-state-high-surrogate state) nil))
           (cond
             ;; A character composed from the numeric keypad arrives with the release of Alt.
             ((and (not down-p) (= virtual-key #x12) (plusp unit))
              (list (tuilisp:key-event (code-char unit))))
             (t
              (multiple-value-bind (code mask)
                  (windows-key-code virtual-key unit modifiers)
                (cond ((null code) '())
                      ((not down-p) (list (tuilisp:key-event code :modifiers mask :kind :release)))
                      (t (loop for i from 0 below (max 1 repeat)
                               collect (tuilisp:key-event code :modifiers mask
                                                               :kind (if (zerop i)
                                                                         :press
                                                                         :repeat))))))))))))

(defun windows-mouse-events (state column row buttons control-state flags)
  "The events for a MOUSE_EVENT record, with the position already relative to the window.
Button changes are found against the buttons held at the previous record, kept in STATE."
  (let* ((modifiers (windows-key-modifiers control-state))
         (column (max 0 column))
         (row (max 0 row))
         (held (logand buttons 7))
         (before (windows-input-state-buttons state))
         (wheel (let ((delta (ash buttons -16)))
                  (if (>= delta #x8000) (- delta #x10000) delta)))
         (names '((1 . :left) (4 . :middle) (2 . :right))))
    (flet ((event (kind button)
             (tuilisp:mouse-event kind button column row :modifiers modifiers)))
      (cond ((logtest flags 4)
             (list (event (if (plusp wheel) :scroll-up :scroll-down) nil)))
            ((logtest flags 8)
             (list (event (if (plusp wheel) :scroll-right :scroll-left) nil)))
            (t
             (setf (windows-input-state-buttons state) held)
             (if (logtest flags 1)
                 (let ((button (loop for (bit . name) in names
                                     when (logtest bit held) return name)))
                   (list (if button (event :drag button) (event :moved nil))))
                 (append
                  (loop for (bit . name) in names
                        when (and (logtest bit held) (not (logtest bit before)))
                          collect (event :down name))
                  (loop for (bit . name) in names
                        when (and (logtest bit before) (not (logtest bit held)))
                          collect (event :up name)))))))))

(defun windows-record-events (state record)
  "The events for one console input RECORD as WINDOWS-READ-RECORDS returns it, with mouse
positions relative to the window and resize sizes in window cells. A list, possibly empty."
  (ecase (first record)
    (:key (destructuring-bind (down-p repeat virtual-key unit control-state) (rest record)
            (windows-key-events state down-p repeat virtual-key unit control-state)))
    (:mouse (destructuring-bind (column row buttons control-state flags) (rest record)
              (windows-mouse-events state column row buttons control-state flags)))
    (:resize (list (tuilisp:resize-event (max 0 (second record)) (max 0 (third record)))))
    (:focus (list (tuilisp:focus-event (second record))))
    (:other '())))

;;; The event source

(defparameter *escape-timeout* 0.05
  "Seconds to wait for the rest of an escape sequence before taking ESC as the Escape key.")

(defparameter *resize-interval* 0.05
  "Seconds between looks at the window size while waiting for input.")

(defstruct (ansi-event-source (:constructor %make-ansi-event-source ())
                              (:copier nil)
                              (:predicate nil))
  "Events from the console on standard input; see MAKE-ANSI-EVENT-SOURCE."
  (parser (tuilisp:make-input-parser))
  (decoder (make-utf8-decoder))
  (queue '())
  (size nil)
  (escape-since nil)
  (closed nil)
  (windows nil)
  (handle nil)
  (state (make-windows-input-state)))

(defmethod print-object ((source ansi-event-source) stream)
  (tuilisp::with-debug-output (source stream)
    (write-string (if (ansi-event-source-windows source) "WINDOWS" "UNIX") stream)))

(defun make-ansi-event-source ()
  "An event source on standard input for POLL-EVENT and READ-EVENT. Create it after the console
is in raw mode (MAKE-TERMINAL-BACKEND with :EVENTS, or WITH-ANSI-TERMINAL with :EVENTS).

On Unix it reads bytes, so it also works on a pipe, and ends with EVENT-SOURCE-CLOSED at end of
file. On Windows standard input must be a console."
  (let ((source (%make-ansi-event-source)))
    (when (uiop:os-windows-p)
      (let ((handle (windows-std-handle +std-input-handle+)))
        (unless (windows-console-mode handle)
          (error "Standard input is not a console, so it has no input records to read."))
        (setf (ansi-event-source-windows source) t
              (ansi-event-source-handle source) handle)))
    (let ((size (console-size)))
      (setf (ansi-event-source-size source)
            (list (size-width size) (size-height size))))
    source))

(defun now-seconds ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defun enqueue-events (source events)
  "Append EVENTS to the queue of SOURCE, leaving out a resize that changes nothing."
  (dolist (event events)
    (if (tuilisp:resize-event-p event)
        (let ((size (list (tuilisp:resize-event-columns event) (tuilisp:resize-event-rows event))))
          (unless (equal size (ansi-event-source-size source))
            (setf (ansi-event-source-size source) size)
            (setf (ansi-event-source-queue source)
                  (append (ansi-event-source-queue source) (list event)))))
        (setf (ansi-event-source-queue source)
              (append (ansi-event-source-queue source) (list event))))))

(defun note-size (source)
  "Queue a resize event if the window is no longer the size it was last seen at."
  (let ((size (console-size)))
    (enqueue-events source (list (tuilisp:resize-event (size-width size) (size-height size))))))

(defun feed-octets (source octets)
  (let* ((parser (ansi-event-source-parser source))
         (characters (utf8-decode-octets (ansi-event-source-decoder source) octets)))
    (enqueue-events source (tuilisp:parser-feed parser (coerce characters 'string)))
    (setf (ansi-event-source-escape-since source)
          (and (tuilisp:parser-pending-p parser) (now-seconds)))))

(defun flush-stale-escape (source)
  (let ((since (ansi-event-source-escape-since source)))
    (when (and since (>= (now-seconds) (+ since *escape-timeout*)))
      (setf (ansi-event-source-escape-since source) nil)
      (enqueue-events source (tuilisp:parser-flush (ansi-event-source-parser source))))))

(defun pump-unix (source seconds)
  "Wait up to SECONDS for bytes on stdin and parse what arrives."
  (when (unix-wait-stdin seconds)
    (let ((octets (unix-read-stdin 4096)))
      (cond ((null octets))
            ((zerop (length octets))
             (setf (ansi-event-source-closed source) t)
             (enqueue-events source
                             (tuilisp:parser-flush (ansi-event-source-parser source))))
            (t (feed-octets source octets))))))

(defun pump-windows (source seconds)
  "Wait up to SECONDS for console records and translate what arrives."
  (let ((handle (ansi-event-source-handle source)))
    (when (windows-wait-input handle seconds)
      (let ((records (windows-read-records handle))
            (origin nil))
        (dolist (record records)
          (case (first record)
            (:mouse
             ;; the console reports positions in the screen buffer, not in the window
             (unless origin
               (setf origin (multiple-value-list (windows-window-origin))))
             (setf record (list* :mouse (- (second record) (or (first origin) 0))
                                 (- (third record) (or (second origin) 0))
                                 (cdddr record))))
            (:resize
             ;; the record has the size of the buffer; what matters is the window
             (let ((size (console-size)))
               (setf record (list :resize (size-width size) (size-height size))))))
          (enqueue-events source (windows-record-events (ansi-event-source-state source)
                                                        record)))))))

(defun wait-time (source remaining)
  "How long to wait for input: until the next look at the window size, the end of the escape
timeout or REMAINING seconds (NIL for no limit), whichever is first."
  (let ((wait *resize-interval*)
        (since (ansi-event-source-escape-since source)))
    (when remaining (setf wait (min wait remaining)))
    (when since (setf wait (min wait (max 0 (- (+ since *escape-timeout*) (now-seconds))))))
    wait))

(defun next-queued-event (source)
  (when (null (ansi-event-source-queue source))
    (note-size source)
    (flush-stale-escape source))
  (pop (ansi-event-source-queue source)))

(defmethod tuilisp:poll-event ((source ansi-event-source) &optional (timeout 0))
  "Waiting happens in short steps so that a resize is noticed: with TIMEOUT NIL the window size
is looked at about twenty times a second."
  (let ((deadline (and timeout (+ (now-seconds) timeout))))
    (loop
      (let ((event (next-queued-event source)))
        (when event (return event)))
      (when (ansi-event-source-closed source)
        (error 'tuilisp:event-source-closed :source source))
      (let ((remaining (and deadline (max 0 (- deadline (now-seconds))))))
        (if (ansi-event-source-windows source)
            (pump-windows source (wait-time source remaining))
            (pump-unix source (wait-time source remaining))))
      (when (and deadline (>= (now-seconds) deadline))
        (return (next-queued-event source))))))
