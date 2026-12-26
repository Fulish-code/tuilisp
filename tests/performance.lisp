;;;; tests/performance.lisp
;;;;
;;;; The diff and the ANSI writer are tuned for speed. These tests keep the plain versions, written
;;;; for clarity and copied from before the tuning, and check on random buffers that the fast ones
;;;; give exactly the same results: wide characters, skipped cells, forced widths and every kind
;;;; of style change included.

(in-package #:tuilisp/tests)

(def-suite performance :in tuilisp)
(in-suite performance)

;;; The straightforward diff

(defun reference-diff-cell= (a b)
  (and (string= (cell-symbol a) (cell-symbol b))
       (equalp (cell-fg a) (cell-fg b))
       (equalp (cell-bg a) (cell-bg b))
       (equalp (cell-underline-color a) (cell-underline-color b))
       (= (cell-modifier a) (cell-modifier b))
       (equal (cell-diff-option a) (cell-diff-option b))
       (eq (cell-skip a) (cell-skip b))))

(defun reference-buffer-diff (prev next)
  (let* ((prev-cells (buffer-content prev))
         (next-cells (buffer-content next))
         (area (buffer-area prev))
         (width (rect-width area))
         (len (min (length prev-cells) (length next-cells)))
         (pos 0)
         (changes '()))
    (flet ((emit (index)
             (multiple-value-bind (row column) (floor index width)
               (push (list (+ column (rect-x area)) (+ row (rect-y area)) (svref next-cells index))
                     changes)))
           (trailing (index end force)
             (loop while (< index end)
                   do (let* ((j index)
                             (cell (svref next-cells j)))
                        (incf index (max 1 (cell-width cell)))
                        (setf end (min len (max end index)))
                        (when (and (not (tuilisp::cell-skipped-p cell))
                                   (or force
                                       (string/= (cell-symbol (svref prev-cells j))
                                                 (cell-symbol cell))))
                          (multiple-value-bind (row column) (floor j width)
                            (push (list (+ column (rect-x area)) (+ row (rect-y area)) cell)
                                  changes)))))
             end))
      (loop while (< pos len)
            do (let* ((i pos)
                      (current (svref next-cells i))
                      (previous (svref prev-cells i))
                      (option (cell-diff-option current)))
                 (incf pos)
                 (cond
                   ((tuilisp::cell-skipped-p current))
                   ((consp option)
                    (incf pos (1- (second option)))
                    (unless (reference-diff-cell= current previous)
                      (emit i)))
                   (t
                    (let ((cell-width (cell-width current)))
                      (if (and (eq option :none) (reference-diff-cell= current previous))
                          (incf pos (max 0 (1- cell-width)))
                          (let ((previous-width (cell-width previous))
                                (trailing-end nil)
                                (force nil))
                            (cond
                              ((and (> cell-width 1) (tuilisp::cell-contains-vs16-p current))
                               (setf trailing-end (min (+ i cell-width) len)))
                              ((> cell-width 1)
                               (incf pos (1- cell-width)))
                              ((and (> previous-width cell-width)
                                    (or (not (eq (cell-bg previous) :reset))
                                        (logtest (cell-modifier previous)
                                                 tuilisp::*modifiers-visible-on-blank*)))
                               (setf trailing-end (min (+ i previous-width) len)
                                     force t)))
                            (emit i)
                            (when trailing-end
                              (setf pos (trailing (1+ i) trailing-end force)))))))))))
    (nreverse changes)))

;;; The straightforward ANSI writer

(defun reference-write-decimal (integer stream)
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

(defun reference-write-csi (stream final &rest params)
  (write-char (code-char 27) stream)
  (write-char #\[ stream)
  (loop for (param . more) on params
        do (reference-write-decimal param stream)
           (when more
             (write-char #\; stream)))
  (write-char final stream))

(defun reference-color-sgr-params (color kind)
  (let ((extended (ecase kind (:fg 38) (:bg 48) (:underline 58))))
    (etypecase color
      (keyword
       (if (eq color :reset)
           (list (ecase kind (:fg 39) (:bg 49) (:underline 59)))
           (let ((index (1- (position color tuilisp::*named-colors*))))
             (cond ((eq kind :underline) (list extended 5 index))
                   ((< index 8) (list (+ index (if (eq kind :fg) 30 40))))
                   (t (list (+ (- index 8) (if (eq kind :fg) 90 100))))))))
      (indexed (list extended 5 (indexed-index color)))
      (rgb (list extended 2 (rgb-r color) (rgb-g color) (rgb-b color))))))

(defun reference-modifier-sgr-params (from to)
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

(defun reference-ansi-draw (stream updates)
  "What the ANSI backend writes for UPDATES, and the position it leaves the cursor at."
  (let ((fg :reset) (bg :reset) (underline :reset) (modifier 0)
        (next-pos nil)
        (last nil))
    (loop for (x y cell) in updates
          do (unless (and next-pos (= x (car next-pos)) (= y (cdr next-pos)))
               (reference-write-csi stream #\H (1+ y) (1+ x)))
             (let ((params (and (/= modifier (cell-modifier cell))
                                (prog1 (reference-modifier-sgr-params modifier (cell-modifier cell))
                                  (setf modifier (cell-modifier cell))))))
               (unless (equalp fg (cell-fg cell))
                 (setf params (append params (reference-color-sgr-params (cell-fg cell) :fg))
                       fg (cell-fg cell)))
               (unless (equalp bg (cell-bg cell))
                 (setf params (append params (reference-color-sgr-params (cell-bg cell) :bg))
                       bg (cell-bg cell)))
               (unless (equalp underline (cell-underline-color cell))
                 (setf params (append params (reference-color-sgr-params
                                              (cell-underline-color cell) :underline))
                       underline (cell-underline-color cell)))
               (when params
                 (apply #'reference-write-csi stream #\m params)))
             (write-string (cell-symbol cell) stream)
             (let ((width (cell-width cell)))
               (setf next-pos (and (<= width 1) (cons (1+ x) y))
                     last (cons (+ x (max 1 width)) y))))
    (when last
      (when (or (not (eq fg :reset)) (not (eq bg :reset)) (not (eq underline :reset))
                (/= modifier 0))
        (reference-write-csi stream #\m 0)))
    (and last (pos (min (car last) tuilisp::+u16-max+) (cdr last)))))

;;; Random buffers

(defun code-string (&rest codes)
  (map 'string #'code-char codes))

(defparameter *random-symbols*
  (vector nil nil " " "a" "b" "c" "#"
          (code-string #x4E16) (code-string #x754C) ; wide
          (code-string #x1F600)                     ; wide emoji
          (code-string #xE9) "e"
          (code-string #x65 #x301)                  ; e and a combining accent
          (code-string #x2764 #xFE0F)               ; emoji with a variation selector
          (code-string #xFF9E)                      ; halfwidth dakuten
          (code-string #x2500) (code-string #x2502)))

(defparameter *random-colors*
  (vector :reset :reset :reset :red :green :light-blue :white (rgb 1 2 3) (rgb 255 0 128)
          (indexed 7) (indexed 200)))

(defparameter *random-diff-options*
  (vector :none :none :none :none :none :none :none :none :skip :always-update
          '(:forced-width 2) '(:forced-width 3)))

(defun pick (random vector)
  (svref vector (funcall random (length vector))))

(defun random-cell (random)
  (let ((cell (cell (pick random *random-symbols*))))
    (when (zerop (funcall random 2))
      (setf (cell-fg cell) (pick random *random-colors*)))
    (when (zerop (funcall random 3))
      (setf (cell-bg cell) (pick random *random-colors*)))
    (when (zerop (funcall random 6))
      (setf (cell-underline-color cell) (pick random *random-colors*)))
    (when (zerop (funcall random 2))
      (setf (cell-modifier cell) (funcall random 512)))
    (setf (cell-diff-option cell) (pick random *random-diff-options*))
    (when (zerop (funcall random 12))
      (setf (cell-skip cell) t))
    cell))

(defun random-buffer (random width height)
  (let ((buffer (buffer (rect 0 0 width height))))
    (dotimes (i (length (buffer-content buffer)) buffer)
      (setf (svref (buffer-content buffer) i) (random-cell random)))))

(defun mutated-buffer (random buffer rate)
  "A copy of BUFFER where about one cell in RATE is different."
  (let ((copy (copy-buffer buffer)))
    (dotimes (i (length (buffer-content copy)) copy)
      (when (zerop (funcall random rate))
        (setf (svref (buffer-content copy) i) (random-cell random))))))

(defun random-buffer-pairs (seed count)
  "COUNT pairs (PREV NEXT) of buffers, unrelated or close to each other, of random sizes."
  (let ((random (make-pseudo-random seed)))
    (loop repeat count
          collect (let* ((width (1+ (funcall random 14)))
                         (height (1+ (funcall random 5)))
                         (prev (random-buffer random width height)))
                    (list prev
                          (if (zerop (funcall random 4))
                              (random-buffer random width height)
                              (mutated-buffer random prev (+ 2 (funcall random 12)))))))))

(defun same-changes-p (expected actual)
  (and (= (length expected) (length actual))
       (every (lambda (e a)
                (and (= (first e) (first a)) (= (second e) (second a))
                     (eq (third e) (third a))))
              expected actual)))

(test optimized-diff-equals-the-reference
  (loop for (prev next) in (random-buffer-pairs 20240601 4000)
        do (let ((expected (reference-buffer-diff prev next))
                 (actual (buffer-diff prev next)))
             (is (same-changes-p expected actual)
                 "buffer-diff differs from the reference:~%prev: ~A~%next: ~A~%expected: ~S~%actual: ~S"
                 (buffer-debug-string prev) (buffer-debug-string next) expected actual))))

(test optimized-diff-equals-the-reference-on-identical-buffers
  (loop for (prev) in (random-buffer-pairs 77 500)
        do (let ((copy (copy-buffer prev)))
             (is (same-changes-p (reference-buffer-diff prev copy) (buffer-diff prev copy))))))

(test optimized-diff-equals-the-reference-with-different-heights
  (let ((random (make-pseudo-random 5)))
    (dotimes (i 200)
      (let* ((width (1+ (funcall random 8)))
             (prev (random-buffer random width (1+ (funcall random 4))))
             (next (random-buffer random width (1+ (funcall random 4)))))
        (is (same-changes-p (reference-buffer-diff prev next) (buffer-diff prev next)))))))

(defun ansi-draw-output (updates)
  "What the ANSI backend writes for UPDATES and the position it leaves the cursor at."
  (let* ((stream (make-string-output-stream))
         (backend (make-ansi-backend stream)))
    (backend-draw backend updates)
    (let ((text (get-output-stream-string stream)))
      (values text (cursor-position backend)))))

(defun reference-ansi-output (updates)
  (let ((stream (make-string-output-stream)))
    (let ((pos (reference-ansi-draw stream updates)))
      (values (get-output-stream-string stream) pos))))

(test optimized-ansi-writer-equals-the-reference
  (loop for (prev next) in (random-buffer-pairs 31337 3000)
        do (let ((diff (reference-buffer-diff prev next)))
             (multiple-value-bind (expected expected-pos) (reference-ansi-output diff)
               (multiple-value-bind (actual actual-pos) (ansi-draw-output diff)
                 (is (string= expected actual)
                     "ANSI output differs:~%expected: ~S~%actual:   ~S" expected actual)
                 (when expected-pos
                   (is (equalp expected-pos actual-pos))))))))

(test optimized-ansi-writer-equals-the-reference-with-random-cells-and-positions
  (let ((random (make-pseudo-random 99)))
    (dotimes (i 1000)
      (let ((updates (loop repeat (funcall random 40)
                           collect (list (funcall random 300) (funcall random 100)
                                         (random-cell random)))))
        (is (string= (reference-ansi-output updates) (ansi-draw-output updates)))))))

(test optimized-ansi-writer-handles-long-symbols-and-large-batches
  ;; more output than any internal buffer holds, and a symbol longer than it
  (let* ((long (make-string 20000 :initial-element #\x))
         (updates (append (loop for i below 3000
                                collect (list (mod i 200) (floor i 200)
                                              (cell-set-fg (cell "x") (rgb (mod i 256) 1 2))))
                          (list (list 0 40 (cell long)))
                          (loop for i below 100
                                collect (list i 41 (cell "y"))))))
    (is (string= (reference-ansi-output updates) (ansi-draw-output updates)))))

(test optimized-ansi-writer-does-not-depend-on-the-printer-variables
  (let ((updates (list (list 123 45 (cell-set-fg (cell "x") (rgb 200 100 5))))))
    (is (string= (reference-ansi-output updates)
                 (let ((*print-base* 16) (*print-radix* t) (*print-pretty* t))
                   (ansi-draw-output updates))))))

;;; Writing strings into a buffer

(defun reference-set-stringn (buffer x y string max-width style)
  "BUFFER-SET-STRINGN as it was before ASCII strings took a shortcut."
  (let ((remaining (min (tuilisp::sat- (rect-right (buffer-area buffer)) x) max-width tuilisp::+u16-max+))
        (style (ensure-style style)))
    (dolist (symbol (string-graphemes string))
      (unless (find-if #'tuilisp::rust-control-char-p symbol)
        (let ((width (tuilisp::string-cell-width symbol)))
          (when (plusp width)
            (when (< remaining width)
              (return))
            (decf remaining width)
            (cell-set-style (cell-set-symbol (buffer-ref buffer x y) symbol) style)
            (let ((next (+ x width)))
              (incf x)
              (loop while (< x next)
                    do (cell-reset (buffer-ref buffer x y))
                       (incf x)))))))
    (values x y)))

(defun random-string (random)
  (let ((pieces (vector "a" "b" "Z" " " "~" "0" "hello" (code-string 9) (code-string 10)
                        (code-string 127) (code-string #x4E16) (code-string #x1F600)
                        (code-string #x65 #x301) (code-string #x2764 #xFE0F) (code-string #xFF9E)
                        (code-string #x200B) (code-string #xE9))))
    (apply #'concatenate 'string
           (loop repeat (funcall random 12) collect (pick random pieces)))))

(test optimized-set-stringn-equals-the-reference
  (let ((random (make-pseudo-random 4242))
        (styles (vector nil :red (style :fg (rgb 1 2 3) :bg :blue :add-modifier :bold)
                        (style :sub-modifier :bold))))
    (dotimes (i 3000)
      (let* ((width (1+ (funcall random 20)))
             (height (1+ (funcall random 3)))
             (expected (random-buffer random width height))
             (actual (copy-buffer expected))
             (string (random-string random))
             (x (funcall random (+ width 2)))
             (y (funcall random height))
             (max-width (funcall random 30))
             (style (pick random styles)))
        (is (equal (multiple-value-list (reference-set-stringn expected x y string max-width style))
                   (multiple-value-list (buffer-set-stringn actual x y string max-width style))))
        (is (buffer= expected actual)
            "different buffers for ~S at ~D,~D:~%~A~%~A" string x y
            (buffer-debug-string expected) (buffer-debug-string actual))))))

(test set-stringn-takes-strings-that-are-not-simple
  (let ((fancy (make-array 3 :element-type 'character :adjustable t :fill-pointer 3
                             :initial-contents "abc"))
        (base (coerce "xyz" 'simple-base-string))
        (buffer (buffer (rect 0 0 6 1))))
    (buffer-set-stringn buffer 0 0 fancy 6 nil)
    (buffer-set-stringn buffer 3 0 base 6 nil)
    (is (equal '("abcxyz") (buffer-row-strings buffer)))))

(test set-stringn-outside-of-the-buffer-still-signals-an-error
  (let ((buffer (buffer (rect 0 0 4 2))))
    (signals buffer-index-error (buffer-set-stringn buffer 0 5 "ab" 4 nil))
    ;; nothing to write, nothing to signal
    (finishes (buffer-set-stringn buffer 0 5 "" 4 nil))
    (finishes (buffer-set-stringn buffer 4 5 "ab" 4 nil))))

;;; The shortcuts keep the checks that matter

(test cell-reset-and-cell-set-style-still-check-their-argument
  (signals type-error (cell-reset 5))
  (signals type-error (cell-set-style nil :red))
  (let ((cell (cell "x")))
    (cell-set-style cell (style :fg :red :bg (rgb 1 2 3) :underline-color (indexed 9)
                                :add-modifier :bold))
    (is (eq :red (cell-fg cell)))
    (is (equalp (rgb 1 2 3) (cell-bg cell)))
    (is (equalp (indexed 9) (cell-underline-color cell)))
    (cell-reset cell)
    (is (cell= cell (cell)))))

(test cell-width-and-string-cell-width-of-short-strings
  (is (= 1 (tuilisp::string-cell-width "a")))
  (is (= 1 (tuilisp::string-cell-width (code-string 7))))
  (is (= 2 (tuilisp::string-cell-width (code-string #x4E16))))
  (is (= 2 (cell-width (cell (code-string #x4E16)))))
  (is (= 3 (cell-width (cell-set-diff-option (cell "a") '(:forced-width 3))))))

(test the-characters-drawn-without-segmenting-are-one-column-graphemes
  (let ((wrong '()))
    (loop for symbol across tuilisp::*narrow-symbols*
          when symbol
            do (let* ((char (char symbol 0))
                      (pairs (list (list char char) (list char #\a) (list #\a char))))
                 (unless (and (= 1 (tuilisp::string-cell-width symbol))
                              (not (tuilisp::rust-control-char-p char))
                              (every (lambda (pair)
                                       (= 2 (length (string-graphemes (coerce pair 'string)))))
                                     pairs))
                   (push (char-code char) wrong))))
    (is (null wrong))))
