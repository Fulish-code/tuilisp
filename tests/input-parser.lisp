;;;; tests/input-parser.lisp
;;;;
;;;; The escape sequence parser.

(in-package #:tuilisp/tests)

(def-suite input-parser-tests :in tuilisp)
(in-suite input-parser-tests)

(defun esc (&rest parts)
  "The concatenation of the strings in PARTS; ESC comes first, and again before every part
that begins with ^."
  (with-output-to-string (out)
    (write-char (code-char 27) out)
    (dolist (part parts)
      (loop for char across part
            do (if (char= char #\^)
                   (write-char (code-char 27) out)
                   (write-char char out))))))

(defun seq (&rest parts)
  "The concatenation of PARTS with ^ replaced by ESC."
  (substitute (code-char 27) #\^ (apply #'concatenate 'string parts)))

(defun raw (&rest codes)
  (map 'string #'code-char codes))

(defun k (code &rest modifiers)
  (key-event code :modifiers modifiers))

(defun parsed (string)
  (parse-input string))

(defun parsed-in-pieces (string size)
  "Feed STRING in pieces of SIZE characters, flush at the end, and collect every event."
  (let ((parser (make-input-parser))
        (events '()))
    (loop for start from 0 below (length string) by size
          do (setf events (append events (parser-feed parser (subseq string start
                                                                     (min (length string)
                                                                          (+ start size)))))))
    (append events (parser-flush parser))))

(defmacro is-parsed (expected input)
  "Check that INPUT parses to the list EXPECTED, however it is split into feeds: whole,
one character at a time, and cut in two at every position."
  `(let ((expected ,expected) (input ,input))
     (is (events= expected (parsed input)) "whole: ~S gave ~S" input (parsed input))
     (is (events= expected (parsed-in-pieces input 1)) "by character: ~S" input)
     (loop for cut from 1 below (length input)
           do (let ((parser (make-input-parser)))
                (is (events= expected
                             (append (parser-feed parser (subseq input 0 cut))
                                     (parser-feed parser (subseq input cut))
                                     (parser-flush parser)))
                    "cut at ~D: ~S" cut input)))))

;;; Plain characters and control keys

(test parser-plain-characters
  (is-parsed (list (k #\a)) "a")
  (is-parsed (list (k #\A)) "A")
  (is-parsed (list (k #\Space)) " ")
  (is-parsed (list (k #\h) (k #\i)) "hi")
  (is-parsed (list (k #\~) (k #\#)) "~#"))

(test parser-decoded-unicode-characters
  (let ((e-acute (code-char #xE9))
        (box (code-char #x250C))
        (wide (code-char #x4E16)))
    (is-parsed (list (k e-acute)) (string e-acute))
    (is-parsed (list (k box) (k wide)) (coerce (list box wide) 'string)))
  (when (> char-code-limit #x1F600)
    (let ((emoji (code-char #x1F600)))
      (is-parsed (list (k emoji)) (string emoji)))))

(test parser-control-letters
  (loop for code from 1 to 26
        unless (member code '(9 13))
          do (is (events= (list (k (code-char (+ code 96)) :control))
                          (parsed (raw code)))
                 "control code ~D" code)))

(test parser-named-control-keys
  (is-parsed (list (k :enter)) (raw 13))
  (is-parsed (list (k :tab)) (raw 9))
  (is-parsed (list (k :backspace)) (raw 127))
  (is-parsed (list (k #\Space :control)) (raw 0))
  (is-parsed (list (k #\h :control)) (raw 8))
  (is-parsed (list (k #\j :control)) (raw 10))
  (is-parsed (list (k #\4 :control) (k #\5 :control) (k #\6 :control) (k #\7 :control))
             (raw 28 29 30 31)))

(test parser-escape-needs-a-flush
  (let ((parser (make-input-parser)))
    (is (null (parser-feed parser (raw 27))))
    (is (parser-pending-p parser))
    (is (events= (list (k :escape)) (parser-flush parser)))
    (is (not (parser-pending-p parser)))
    (is (null (parser-flush parser)))))

(test parser-escape-before-text-is-alt
  (is-parsed (list (k #\x :alt)) (esc "x"))
  (is-parsed (list (k #\X :alt)) (esc "X"))
  (is-parsed (list (k #\1 :alt)) (esc "1"))
  (is-parsed (list (k #\a :alt :control)) (esc (raw 1)))
  (is-parsed (list (k :enter :alt)) (esc (raw 13)))
  (is-parsed (list (k :backspace :alt)) (esc (raw 127)))
  (is-parsed (list (k :tab :alt)) (esc (raw 9)))
  (is-parsed (list (k :escape :alt)) (esc "^"))
  (is-parsed (list (k (code-char #xE9) :alt)) (esc (string (code-char #xE9))))
  (is-parsed (list (k #\x :alt) (k #\y)) (esc "xy")))

(test parser-alt-bracket-and-o-after-a-flush
  (let ((parser (make-input-parser)))
    (parser-feed parser (esc "["))
    (is (events= (list (k #\[ :alt)) (parser-flush parser)))
    (parser-feed parser (esc "O"))
    (is (events= (list (k #\O :alt)) (parser-flush parser)))
    (is (events= (list (k #\a)) (parser-feed parser "a")))))

(test parser-flush-drops-longer-incomplete-sequences
  (dolist (partial (list (esc "[1;5") (esc "[<0;1") (esc "[2")))
    (let ((parser (make-input-parser)))
      (parser-feed parser partial)
      (is (parser-pending-p parser))
      (is (null (parser-flush parser)))
      (is (events= (list (k #\a)) (parser-feed parser "a"))))))

;;; Cursor, editing and function keys

(test parser-csi-arrows-home-end
  (do-cases ((final code)
             ("A" :up) ("B" :down) ("C" :right) ("D" :left) ("H" :home) ("F" :end))
    (is-parsed (list (k code)) (esc "[" final))
    (is-parsed (list (k code)) (esc "O" final))
    (is-parsed (list (k code)) (esc "[1" final))))

(test parser-csi-modifier-parameters
  (do-cases ((parameter modifiers)
             (2 '(:shift)) (3 '(:alt)) (4 '(:shift :alt)) (5 '(:control)) (6 '(:shift :control))
             (7 '(:alt :control)) (8 '(:shift :alt :control)) (9 '(:super))
             (17 '(:hyper)) (33 '(:meta))
             (1 '()))
    (is-parsed (list (apply #'k :up modifiers)) (esc (format nil "[1;~DA" parameter)))))

(test parser-csi-modifiers-ignore-lock-bits
  ;; caps lock (64) and num lock (128) are not modifiers
  (is-parsed (list (k :up :control)) (esc (format nil "[1;~DA" (+ 5 64))))
  (is-parsed (list (k :up)) (esc (format nil "[1;~DA" (+ 1 64 128)))))

(test parser-tilde-keys
  (do-cases ((number code)
             (1 :home) (2 :insert) (3 :delete) (4 :end) (5 :page-up) (6 :page-down)
             (7 :home) (8 :end)
             (11 '(:f 1)) (12 '(:f 2)) (13 '(:f 3)) (14 '(:f 4)) (15 '(:f 5)) (17 '(:f 6))
             (18 '(:f 7)) (19 '(:f 8)) (20 '(:f 9)) (21 '(:f 10)) (23 '(:f 11)) (24 '(:f 12))
             (25 '(:f 13)) (26 '(:f 14)) (28 '(:f 15)) (29 '(:f 16)) (31 '(:f 17)) (32 '(:f 18))
             (33 '(:f 19)) (34 '(:f 20)))
    (is-parsed (list (k code)) (esc (format nil "[~D~~" number)))
    (is-parsed (list (k code :control :shift)) (esc (format nil "[~D;6~~" number)))))

(test parser-unknown-tilde-numbers-are-dropped
  (is-parsed (list (k #\a)) (esc "[9~a"))
  (is-parsed (list (k #\a)) (esc "[16~a"))
  (is-parsed (list (k #\a)) (esc "[99~a")))

(test parser-function-keys
  (do-cases ((final n) ("P" 1) ("Q" 2) ("R" 3) ("S" 4))
    (is-parsed (list (k (list :f n))) (esc "O" final))
    (is-parsed (list (k (list :f n))) (esc "[" final))
    (is-parsed (list (k (list :f n) :control)) (esc "[1;5" final))
    (is-parsed (list (k (list :f n) :shift :alt)) (esc "[1;4" final))))

(test parser-backtab
  (is-parsed (list (k :backtab :shift)) (esc "[Z"))
  (is-parsed (list (k :backtab :shift :alt)) (esc "[1;3Z")))

(test parser-ss3-keypad-enter
  (is-parsed (list (k :enter)) (esc "OM")))

(test parser-xterm-modify-other-keys
  (is-parsed (list (k :enter :control)) (esc "[27;5;13~"))
  (is-parsed (list (k :tab :shift)) (esc "[27;2;9~"))
  (is-parsed (list (k #\a :control :alt)) (esc "[27;7;97~"))
  (is-parsed (list (k #\1 :control)) (esc "[27;5;49~")))

;;; Kitty keyboard protocol

(test parser-kitty-basic
  (is-parsed (list (k #\a)) (esc "[97u"))
  (is-parsed (list (k #\a :control)) (esc "[97;5u"))
  (is-parsed (list (k #\A :shift)) (esc "[97;2u"))
  (is-parsed (list (k #\A :shift :control)) (esc "[97;6u"))
  (is-parsed (list (k #\1 :shift)) (esc "[49;2u"))
  (is-parsed (list (k #\a :alt :super)) (esc "[97;11u"))
  (is-parsed (list (k :enter)) (esc "[13u"))
  (is-parsed (list (k :tab)) (esc "[9u"))
  (is-parsed (list (k :escape)) (esc "[27u"))
  (is-parsed (list (k :backspace :alt)) (esc "[127;3u"))
  (is-parsed (list (k (code-char #xE9))) (esc "[233u"))
  (is-parsed (list (k (code-char #x4E16))) (esc "[19990u")))

(test parser-kitty-event-kinds
  (is-parsed (list (key-event #\a :modifiers :control :kind :press)) (esc "[97;5:1u"))
  (is-parsed (list (key-event #\a :modifiers :control :kind :repeat)) (esc "[97;5:2u"))
  (is-parsed (list (key-event #\a :modifiers :control :kind :release)) (esc "[97;5:3u"))
  (is-parsed (list (key-event :up :kind :release)) (esc "[1;1:3A"))
  (is-parsed (list (key-event :left :modifiers :shift :kind :repeat)) (esc "[1;2:2D"))
  (is-parsed (list (key-event '(:f 5) :kind :release)) (esc "[15;1:3~")))

(test parser-kitty-ignores-extra-fields
  ;; alternate keys after the code and text after the modifiers
  (is-parsed (list (k #\A :shift)) (esc "[97:65:97;2;65u"))
  (is-parsed (list (k #\a)) (esc "[97;1;97u"))
  (is-parsed (list (k #\a)) (esc "[97;;97u")))

(test parser-kitty-function-keys-above-f12
  (is-parsed (list (k '(:f 13))) (esc "[57376u"))
  (is-parsed (list (k '(:f 24) :control)) (esc "[57387;5u"))
  (is-parsed (list (k '(:f 35))) (esc "[57398u")))

(test parser-kitty-unrepresentable-codes-are-dropped
  (is-parsed (list (k #\a)) (esc "[57441ua"))     ; left shift
  (is-parsed (list (k #\a)) (esc "[0ua"))
  (is-parsed (list (k #\a)) (esc "[55296ua"))     ; a surrogate
  (is-parsed (list (k #\a)) (esc "[99999999999ua"))
  (is-parsed (list (k #\a)) (esc "[ua")))

;;; Mouse

(defun sgr (button column row final)
  (esc (format nil "[<~D;~D;~D~A" button column row final)))

(test parser-sgr-mouse-buttons
  (is-parsed (list (mouse-event :down :left 0 0)) (sgr 0 1 1 "M"))
  (is-parsed (list (mouse-event :down :middle 9 4)) (sgr 1 10 5 "M"))
  (is-parsed (list (mouse-event :down :right 79 23)) (sgr 2 80 24 "M"))
  (is-parsed (list (mouse-event :up :left 9 4)) (sgr 0 10 5 "m"))
  (is-parsed (list (mouse-event :up :middle 9 4)) (sgr 1 10 5 "m"))
  (is-parsed (list (mouse-event :up :right 9 4)) (sgr 2 10 5 "m"))
  (is-parsed (list (mouse-event :down :back 0 0)) (sgr 128 1 1 "M"))
  (is-parsed (list (mouse-event :down :forward 0 0)) (sgr 129 1 1 "M")))

(test parser-sgr-mouse-coordinates-are-zero-based
  (is-parsed (list (mouse-event :down :left 0 0)) (sgr 0 1 1 "M"))
  (is-parsed (list (mouse-event :down :left 0 0)) (sgr 0 0 0 "M"))
  (is-parsed (list (mouse-event :down :left 222 333)) (sgr 0 223 334 "M"))
  (is-parsed (list (mouse-event :down :left 12344 54320)) (sgr 0 12345 54321 "M")))

(test parser-sgr-mouse-modifiers
  (is-parsed (list (mouse-event :down :left 0 0 :modifiers :shift)) (sgr 4 1 1 "M"))
  (is-parsed (list (mouse-event :down :left 0 0 :modifiers :alt)) (sgr 8 1 1 "M"))
  (is-parsed (list (mouse-event :down :left 0 0 :modifiers :control)) (sgr 16 1 1 "M"))
  (is-parsed (list (mouse-event :up :right 0 0 :modifiers '(:shift :alt :control)))
             (sgr (+ 2 4 8 16) 1 1 "m")))

(test parser-sgr-mouse-drag-and-motion
  (is-parsed (list (mouse-event :drag :left 4 2)) (sgr 32 5 3 "M"))
  (is-parsed (list (mouse-event :drag :middle 4 2)) (sgr 33 5 3 "M"))
  (is-parsed (list (mouse-event :drag :right 4 2 :modifiers :control)) (sgr (+ 32 2 16) 5 3 "M"))
  (is-parsed (list (mouse-event :moved nil 4 2)) (sgr 35 5 3 "M"))
  (is-parsed (list (mouse-event :moved nil 4 2 :modifiers :shift)) (sgr (+ 35 4) 5 3 "M")))

(test parser-sgr-mouse-wheel
  (is-parsed (list (mouse-event :scroll-up nil 1 1)) (sgr 64 2 2 "M"))
  (is-parsed (list (mouse-event :scroll-down nil 1 1)) (sgr 65 2 2 "M"))
  (is-parsed (list (mouse-event :scroll-left nil 1 1)) (sgr 66 2 2 "M"))
  (is-parsed (list (mouse-event :scroll-right nil 1 1)) (sgr 67 2 2 "M"))
  (is-parsed (list (mouse-event :scroll-up nil 1 1 :modifiers :control)) (sgr (+ 64 16) 2 2 "M")))

(test parser-sgr-mouse-without-a-button-is-dropped
  (is-parsed (list (k #\a)) (concatenate 'string (sgr 3 1 1 "M") "a")))

(test parser-sgr-mouse-in-a-stream
  (is-parsed (list (k #\a) (mouse-event :down :left 0 0) (mouse-event :up :left 0 0) (k #\b))
             (concatenate 'string "a" (sgr 0 1 1 "M") (sgr 0 1 1 "m") "b")))

;;; Paste and focus

(test parser-bracketed-paste
  (is-parsed (list (paste-event "hello")) (esc "[200~hello^[201~"))
  (is-parsed (list (paste-event "")) (esc "[200~^[201~"))
  (is-parsed (list (k #\a) (paste-event "x y") (k #\b)) (seq "a^[200~x y^[201~b")))

(test parser-paste-keeps-escape-sequences-as-text
  (is-parsed (list (paste-event (esc "[A")))
             (esc "[200~^[A^[201~"))
  (is-parsed (list (paste-event (esc "[200~")))
             (esc "[200~^[200~^[201~"))
  (is-parsed (list (paste-event (esc "[20")))
             (esc "[200~^[20^[201~"))
  (is-parsed (list (paste-event (esc "[201")))
             (esc "[200~^[201^[201~")))

(test parser-paste-keeps-whitespace-and-unicode
  (let ((text (format nil "line one~C~Cline two~C~C~C" #\Return #\Newline #\Tab (code-char #xE9)
                      (code-char #x4E16))))
    (is-parsed (list (paste-event text)) (esc "[200~" text "^[201~"))))

(test parser-paste-survives-a-flush
  (let ((parser (make-input-parser)))
    (is (null (parser-feed parser (esc "[200~abc"))))
    (is (not (parser-pending-p parser)))
    (is (null (parser-flush parser)))
    (is (events= (list (paste-event "abcdef")) (parser-feed parser (seq "def^[201~"))))))

(test parser-stray-paste-end-is-dropped
  (is-parsed (list (k #\a)) (esc "[201~a")))

(test parser-focus-reports
  (is-parsed (list (focus-event t)) (esc "[I"))
  (is-parsed (list (focus-event nil)) (esc "[O"))
  (is-parsed (list (k #\a) (focus-event nil) (focus-event t) (k #\b)) (seq "a^[O^[Ib")))

;;; Garbage

(test parser-unknown-csi-sequences-are-dropped
  (do-cases ((sequence) ("[z") ("[99z") ("[1;2;3;4z") ("[?25;1$y") ("[?1;2c") ("[0 q") ("[>0;1;2c")
             ("[=1u") ("[<1;2;3x") ("[1;2;3t"))
    (is-parsed (list (k #\a)) (concatenate 'string (esc sequence) "a"))))

(test parser-unknown-ss3-sequences-are-dropped
  (is-parsed (list (k #\a)) (esc "Oza"))
  (is-parsed (list (k #\a)) (esc "O1a")))

(test parser-intermediate-bytes-cancel-a-sequence
  (is-parsed (list (k #\a)) (esc "[1 Aa")))

(test parser-bad-byte-inside-a-sequence-restarts-ground
  (is-parsed (list (k :enter) (k #\a)) (esc "[1;" (raw 13) "a"))
  (is-parsed (list (k :tab) (k #\a)) (esc "[" (raw 9) "a")))

(test parser-escape-inside-a-sequence-starts-a-new-one
  (is-parsed (list (k :up)) (esc "[1;^[A"))
  (is-parsed (list (k :up) (k :down)) (esc "[^[A^[B"))
  (is-parsed (list (k #\x :alt)) (esc "[1;^x"))
  (is-parsed (list (k :left)) (esc "O^[D")))

(test parser-overlong-sequences-are-dropped-and-parsing-goes-on
  (let ((junk (make-string 200 :initial-element #\1)))
    (is (events= (list (k #\a)) (parsed (esc "[" junk "~" "a")))
        "junk then final")
    (let ((parser (make-input-parser)))
      (parser-feed parser (esc "[" junk))
      (is (events= (list (k :up)) (parser-feed parser (esc "[A")))))))

(test parser-following-input-survives-every-garbage-prefix
  (dolist (garbage (list (esc "[999999999999999999999999z") (esc "[;;;;z") (esc "[:::z")
                         (esc "]0;title") (esc "P1$r") (esc "[?")))
    (let ((events (parsed (concatenate 'string garbage (esc "[A") "q"))))
      (is (and events (event= (k #\q) (car (last events))))
          "garbage ~S left ~S" garbage events)
      (is (find-if (lambda (event) (event= (k :up) event)) events)
          "garbage ~S lost the arrow key" garbage))))

(defun make-pseudo-random (seed)
  "A function of N that returns integers in [0, N) from a fixed sequence, so that a failing
run can be reproduced on every implementation."
  (let ((state seed))
    (lambda (n)
      (setf state (mod (+ (* state 1103515245) 12345) (expt 2 31)))
      (mod (ash state -8) n))))

(test parser-never-fails-on-random-input
  (let ((alphabet (concatenate 'string "[]<>;:~?AMmuOIZ0123456789 "
                               (raw 0 1 8 9 13 27 27 27 127 233)))
        (next (make-pseudo-random 12345)))
    (dotimes (round 300)
      (let ((string (make-string (funcall next 40))))
        (dotimes (i (length string))
          (setf (char string i) (char alphabet (funcall next (length alphabet)))))
        (let ((whole (parsed string))
              (pieces (parsed-in-pieces string 1)))
          (is (every #'event-p whole))
          (is (events= whole pieces) "random input ~S" string))))))

;;; Streams

(test parser-mixed-stream
  (is-parsed (list (k #\h) (k :up :control) (mouse-event :down :left 4 4) (k #\i :alt)
                   (paste-event "p") (k '(:f 5)) (focus-event t) (k :enter))
             (seq "h^[1;5A^[<0;5;5M^i^[200~p^[201~^[15~^[I" (raw 13))))

(test parser-feed-takes-characters-and-strings
  (let ((parser (make-input-parser)))
    (is (events= (list (k #\a)) (parser-feed parser #\a)))
    (is (events= (list (k #\a) (k #\b)) (parser-feed parser "ab")))
    (is (null (parser-feed parser "")))
    (is (input-parser-p parser))))

(test parser-state-is-per-parser
  (let ((a (make-input-parser))
        (b (make-input-parser)))
    (parser-feed a (esc "[1;"))
    (is (events= (list (k #\x)) (parser-feed b "x")))
    (is (events= (list (k :up :control)) (parser-feed a "5A")))))

(test parser-large-paste
  (let ((text (make-string 100000 :initial-element #\z)))
    (is (events= (list (paste-event text))
                 (parsed (concatenate 'string (esc "[200~") text (esc "[201~")))))))

;;; Input modes

(test input-mode-strings
  (is (string= (esc "[?2004h") (input-mode-string :paste t)))
  (is (string= (esc "[?2004l") (input-mode-string :paste nil)))
  (is (string= (esc "[?1004h") (input-mode-string :focus t)))
  (is (string= (esc "[?1004l") (input-mode-string :focus nil)))
  (is (string= (esc "[?1000;1002;1003;1006h") (input-mode-string :mouse t)))
  (is (string= (esc "[?1000;1002;1003;1006l") (input-mode-string :mouse nil)))
  (is (string= (concatenate 'string (esc "[?1000;1002;1003;1006h") (esc "[?2004h"))
               (input-mode-string '(:mouse :paste) t)))
  (is (string= (concatenate 'string (esc "[?2004l") (esc "[?1000;1002;1003;1006l"))
               (input-mode-string '(:mouse :paste) nil)))
  (is (string= "" (input-mode-string '() t)))
  (signals error (input-mode-string :keyboard t)))
