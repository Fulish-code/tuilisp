;;;; tests/ansi-platform.lisp
;;;;
;;;; What tuilisp-ansi can check without a terminal.

(defpackage #:tuilisp-ansi/tests
  (:use #:cl #:fiveam)
  (:export #:run-tests))

(in-package #:tuilisp-ansi/tests)

(def-suite ansi-platform)
(in-suite ansi-platform)

(defun run-tests ()
  (run! 'ansi-platform))

(test winsize-request-per-os
  (is (= #x5413 (tuilisp-ansi::winsize-request :linux)))
  (is (= #x40087468 (tuilisp-ansi::winsize-request :macosx)))
  (is (= #x40087468 (tuilisp-ansi::winsize-request :freebsd))))

(test console-size-always-positive
  (let ((size (tuilisp-ansi:console-size)))
    (is (tuilisp:size-p size))
    (is (plusp (tuilisp:size-width size)))
    (is (plusp (tuilisp:size-height size)))))

(defun encode (string)
  (let ((chunks '()))
    (let ((stream (tuilisp-ansi:make-utf8-output-stream (lambda (octets) (push octets chunks)))))
      (write-string string stream)
      (finish-output stream))
    (apply #'concatenate '(vector (unsigned-byte 8)) (reverse chunks))))

(test utf8-stream-encodes
  (is (equalp #(104 105) (encode "hi")))
  (is (equalp #(#xE2 #x94 #x8C) (encode (string (code-char #x250C)))))
  (is (equalp #(#xF0 #x9F #x98 #x80) (encode (string (code-char #x1F600))))))

(test utf8-stream-writes-only-on-flush
  (let* ((calls 0)
         (stream (tuilisp-ansi:make-utf8-output-stream (lambda (octets)
                                                         (declare (ignore octets))
                                                         (incf calls)))))
    (write-char #\a stream)
    (is (= 0 calls))
    (finish-output stream)
    (finish-output stream)
    (is (= 1 calls))))

(test backend-restores-once
  (let ((backend (tuilisp-ansi:make-terminal-backend :alternate-screen nil :hide-cursor nil)))
    (tuilisp:restore-terminal backend)
    (tuilisp:restore-terminal backend)
    (is-true t)))

;;; UTF-8 input

(defun decode (&rest octets)
  (let ((decoder (tuilisp-ansi::make-utf8-decoder)))
    (coerce (tuilisp-ansi::utf8-decode-octets decoder (coerce octets 'vector)) 'string)))

(defun chars (&rest codes)
  (map 'string #'code-char codes))

(test utf8-decoder-decodes-every-length
  (is (string= "hi" (decode 104 105)))
  (is (string= (chars #xE9) (decode #xC3 #xA9)))
  (is (string= (chars #x250C) (decode #xE2 #x94 #x8C)))
  (is (string= (chars #x1F600) (decode #xF0 #x9F #x98 #x80)))
  (is (string= (chars 65 #x4E16 66) (decode 65 #xE4 #xB8 #x96 66)))
  (is (string= (chars 0) (decode 0)))
  (is (string= (chars #x7F) (decode #x7F)))
  (is (string= (chars #x80) (decode #xC2 #x80)))
  (is (string= (chars #x7FF) (decode #xDF #xBF)))
  (is (string= (chars #x800) (decode #xE0 #xA0 #x80)))
  (is (string= (chars #xFFFF) (decode #xEF #xBF #xBF)))
  (is (string= (chars #x10000) (decode #xF0 #x90 #x80 #x80)))
  (is (string= (chars #x10FFFF) (decode #xF4 #x8F #xBF #xBF))))

(test utf8-decoder-keeps-state-between-calls
  (let ((decoder (tuilisp-ansi::make-utf8-decoder)))
    (is (null (tuilisp-ansi::utf8-decode-octet decoder #xF0)))
    (is (null (tuilisp-ansi::utf8-decode-octet decoder #x9F)))
    (is (null (tuilisp-ansi::utf8-decode-octet decoder #x98)))
    (is (equal (list (code-char #x1F600)) (tuilisp-ansi::utf8-decode-octet decoder #x80)))
    (is (equal (list #\a) (tuilisp-ansi::utf8-decode-octet decoder 97)))))

(test utf8-decoder-replaces-malformed-input
  (let ((bad (code-char #xFFFD)))
    (is (string= (string bad) (decode #x80)))         ; stray continuation
    (is (string= (string bad) (decode #xFF)))
    (is (string= (string bad) (decode #xC0)))         ; overlong lead bytes
    (is (string= (string bad) (decode #xC1)))
    (is (string= (string bad) (decode #xF5)))         ; beyond U+10FFFF
    (is (string= (coerce (list bad bad) 'string) (decode #xC0 #x80)))
    (is (string= (coerce (list bad #\a) 'string) (decode #xC3 97)))   ; cut short
    (is (string= (coerce (list bad #\a) 'string) (decode #xE2 #x94 97)))
    (is (string= (string bad) (decode #xE0 #x80 #x80)))               ; overlong
    (is (string= (string bad) (decode #xF0 #x80 #x80 #x80)))
    (is (string= (string bad) (decode #xED #xA0 #x80)))               ; surrogate
    (is (string= (string bad) (decode #xF4 #x90 #x80 #x80)))          ; beyond U+10FFFF
    (is (string= (coerce (list bad (code-char #xE9)) 'string) (decode #xC3 #xC3 #xA9)))))

(test utf8-decoder-agrees-with-babel
  (let ((string (coerce (list #\a (code-char #xE9) (code-char #x4E16) (code-char #x1F600)
                              (code-char #x10FFFF) #\Space)
                        'string)))
    (is (string= string
                 (apply #'decode (coerce (babel:string-to-octets string :encoding :utf-8) 'list))))))

;;; Windows records

(defconstant +shift+ #x10)
(defconstant +left-ctrl+ #x8)
(defconstant +right-alt+ #x1)
(defconstant +left-alt+ #x2)

(defun windows-events (&rest records)
  "The events for RECORDS, one fresh state shared by all of them."
  (let ((state (tuilisp-ansi::make-windows-input-state)))
    (loop for record in records
          append (tuilisp-ansi::windows-record-events state record))))

(defun key-down (vk unit &optional (control 0) (repeat 1))
  (list :key t repeat vk unit control))

(defun key-up (vk unit &optional (control 0))
  (list :key nil 1 vk unit control))

(defun same-events (expected actual)
  (and (= (length expected) (length actual))
       (every #'tuilisp:event= expected actual)))

(defmacro is-events (expected &rest records)
  `(let ((actual (windows-events ,@records)))
     (is (same-events ,expected actual) "~S gave ~S" (list ,@records) actual)))

(defun ke (code &key (modifiers 0) (kind :press))
  (tuilisp:key-event code :modifiers modifiers :kind kind))

(test windows-character-keys
  (is-events (list (ke #\a)) (key-down 65 97))
  (is-events (list (ke #\a :kind :release)) (key-up 65 97))
  (is-events (list (ke #\A)) (key-down 65 65 +shift+))
  (is-events (list (ke #\1)) (key-down 49 49))
  (is-events (list (ke #\!)) (key-down 49 33 +shift+))
  (is-events (list (ke #\Space)) (key-down 32 32))
  (is-events (list (ke (code-char #xE9))) (key-down 186 #xE9))
  (is-events (list (ke (code-char #x4E16))) (key-down 0 #x4E16))
  (is-events (list (ke #\a) (ke #\a :kind :release)) (key-down 65 97) (key-up 65 97)))

(test windows-alt-and-control-with-characters
  (is-events (list (ke #\x :modifiers :alt)) (key-down 88 120 +left-alt+))
  (is-events (list (ke #\x :modifiers :alt)) (key-down 88 120 +right-alt+))
  (is-events (list (ke #\a :modifiers :control)) (key-down 65 1 +left-ctrl+))
  (is-events (list (ke #\z :modifiers :control)) (key-down 90 26 +left-ctrl+))
  (is-events (list (ke #\c :modifiers :control)) (key-down 67 3 +left-ctrl+))
  (is-events (list (ke #\a :modifiers '(:control :shift))) (key-down 65 1 (logior +left-ctrl+ +shift+)))
  (is-events (list (ke #\a :modifiers '(:control :alt))) (key-down 65 1 (logior +left-ctrl+ +left-alt+)))
  (is-events (list (ke #\5 :modifiers :control)) (key-down 53 0 +left-ctrl+))
  (is-events (list (ke #\a :modifiers :alt)) (key-down 65 0 +left-alt+))
  (is-events (list (ke #\Space :modifiers :control)) (key-down 32 0 +left-ctrl+)))

(test windows-altgr-characters-have-no-modifiers
  (is-events (list (ke #\@)) (key-down 81 64 (logior +left-ctrl+ +right-alt+)))
  (is-events (list (ke #\\)) (key-down 219 92 (logior +left-ctrl+ +right-alt+))))

(test windows-named-keys
  (loop for (vk code) in '((8 :backspace) (9 :tab) (13 :enter) (27 :escape) (33 :page-up)
                           (34 :page-down) (35 :end) (36 :home) (37 :left) (38 :up) (39 :right)
                           (40 :down) (45 :insert) (46 :delete) (#x70 (:f 1)) (#x75 (:f 6))
                           (#x7B (:f 12)) (#x87 (:f 24)))
        do
    (is-events (list (ke code)) (key-down vk 0))
    (is-events (list (ke code :kind :release)) (key-up vk 0))
    (is-events (list (ke code :modifiers '(:control :alt)))
               (key-down vk 0 (logior +left-ctrl+ +left-alt+)))))

(test windows-keys-with-a-character-and-a-name
  (is-events (list (ke :enter)) (key-down 13 13))
  (is-events (list (ke :enter :modifiers :control)) (key-down 13 10 +left-ctrl+))
  (is-events (list (ke :tab)) (key-down 9 9))
  (is-events (list (ke :escape)) (key-down 27 27))
  (is-events (list (ke :backspace)) (key-down 8 8))
  (is-events (list (ke :backspace :modifiers :control)) (key-down 8 127 +left-ctrl+)))

(test windows-shift-tab-is-backtab
  (is-events (list (ke :backtab :modifiers :shift)) (key-down 9 9 +shift+))
  (is-events (list (ke :backtab :modifiers :shift :kind :release)) (key-up 9 9 +shift+)))

(test windows-modifier-keys-alone-are-not-events
  (dolist (vk '(16 17 18 20 91 92 144 145 255))
    (is-events '() (key-down vk 0 +shift+))
    (is-events '() (key-up vk 0))))

(test windows-repeat-count
  (is-events (list (ke #\a) (ke #\a :kind :repeat) (ke #\a :kind :repeat))
             (key-down 65 97 0 3))
  (is-events (list (ke :down)) (key-down 40 0 0 0))
  (is-events (list (ke #\a :kind :release)) (list :key nil 5 65 97 0)))

(test windows-surrogate-pairs-are-combined
  (let ((high (+ #xD800 (ash (- #x1F600 #x10000) -10)))
        (low (+ #xDC00 (logand (- #x1F600 #x10000) #x3FF))))
    (is-events (list (ke (code-char #x1F600))) (key-down 0 high) (key-down 0 low))
    (is-events (list (ke (code-char #x1F600)))
               (key-down 0 high) (key-up 0 high) (key-down 0 low) (key-up 0 low))
    (is-events '() (key-down 0 high))
    (is-events '() (key-down 0 low))
    (is-events (list (ke #\a)) (key-down 0 high) (key-down 65 97))
    (is-events (list (ke #\a)) (key-down 0 low) (key-down 65 97))
    (is-events (list (ke (code-char #x1F600)) (ke (code-char #x1F600)))
               (key-down 0 high) (key-down 0 low) (key-down 0 high) (key-down 0 low))))

(test windows-alt-numpad-composition
  (is-events (list (ke (code-char #xE9))) (key-up 18 #xE9))
  (is-events '() (key-up 18 0)))

(defun mouse (x y buttons &optional (control 0) (flags 0))
  (list :mouse x y buttons control flags))

(defun me (kind button column row &optional (modifiers 0))
  (tuilisp:mouse-event kind button column row :modifiers modifiers))

(test windows-mouse-buttons
  (is-events (list (me :down :left 3 4)) (mouse 3 4 1))
  (is-events (list (me :down :right 3 4)) (mouse 3 4 2))
  (is-events (list (me :down :middle 3 4)) (mouse 3 4 4))
  (is-events (list (me :down :left 3 4) (me :up :left 3 4)) (mouse 3 4 1) (mouse 3 4 0))
  (is-events (list (me :down :right 0 0) (me :up :right 1 1)) (mouse 0 0 2) (mouse 1 1 0))
  (is-events '() (mouse 3 4 0 0 0))
  (is-events (list (me :down :left 3 4) (me :down :right 3 4) (me :up :left 3 4))
             (mouse 3 4 1) (mouse 3 4 3) (mouse 3 4 2))
  (is-events (list (me :down :left 3 4) (me :down :right 3 4))
             (mouse 3 4 0) (mouse 3 4 3))
  (is-events (list (me :down :left 1 1)) (mouse 1 1 1 0 2)))

(test windows-mouse-double-click-is-a-press
  (is-events (list (me :down :left 1 1) (me :up :left 1 1) (me :down :left 1 1))
             (mouse 1 1 1) (mouse 1 1 0) (mouse 1 1 1 0 2)))

(test windows-mouse-motion-and-drag
  (is-events (list (me :moved nil 5 6)) (mouse 5 6 0 0 1))
  (is-events (list (me :down :left 5 6) (me :drag :left 6 6) (me :up :left 6 6))
             (mouse 5 6 1) (mouse 6 6 1 0 1) (mouse 6 6 0))
  (is-events (list (me :drag :right 5 6)) (mouse 5 6 2 0 1)))

(test windows-mouse-wheel
  (is-events (list (me :scroll-up nil 2 2)) (mouse 2 2 (ash 120 16) 0 4))
  (is-events (list (me :scroll-down nil 2 2)) (mouse 2 2 (ash (- #x10000 120) 16) 0 4))
  (is-events (list (me :scroll-right nil 2 2)) (mouse 2 2 (ash 120 16) 0 8))
  (is-events (list (me :scroll-left nil 2 2)) (mouse 2 2 (ash (- #x10000 120) 16) 0 8))
  ;; the wheel does not change which buttons count as held
  (is-events (list (me :down :left 2 2) (me :scroll-up nil 2 2) (me :up :left 2 2))
             (mouse 2 2 1) (mouse 2 2 (logior 1 (ash 120 16)) 0 4) (mouse 2 2 0)))

(test windows-mouse-modifiers-and-negative-positions
  (is-events (list (me :down :left 0 0 '(:shift :control)))
             (mouse -3 -1 1 (logior +shift+ +left-ctrl+)))
  (is-events (list (me :down :left 0 0 :alt)) (mouse 0 0 1 +right-alt+)))

(test windows-resize-and-focus-records
  (is-events (list (tuilisp:resize-event 100 40)) (list :resize 100 40))
  (is-events (list (tuilisp:focus-event t)) (list :focus t))
  (is-events (list (tuilisp:focus-event nil)) (list :focus nil))
  (is-events '() (list :other)))

(test windows-unknown-records-are-rejected
  (signals error (windows-events (list :bogus))))

;;; The terminal macro

(test with-ansi-terminal-checks-its-options-when-expanded
  (signals error (macroexpand-1 '(tuilisp-ansi:with-ansi-terminal (terminal :mouse t) nil)))
  (signals error (macroexpand-1 '(tuilisp-ansi:with-ansi-terminal (terminal :paste t) nil)))
  (signals error (macroexpand-1 '(tuilisp-ansi:with-ansi-terminal (terminal :focus t) nil)))
  (finishes (macroexpand-1 '(tuilisp-ansi:with-ansi-terminal (terminal :mouse t :events events)
                              nil)))
  (finishes (macroexpand-1 '(tuilisp-ansi:with-ansi-terminal (terminal) nil))))

(test event-source-prints-without-a-terminal
  ;; on Windows it needs a console, which a test run usually lacks
  (unless (uiop:os-windows-p)
    (let ((source (tuilisp-ansi:make-ansi-event-source)))
      (is (string= "#<ANSI-EVENT-SOURCE UNIX>" (prin1-to-string source))))))
