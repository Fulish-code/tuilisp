;;;; tests/terminal.lisp
;;;;
;;;; Tests for the terminal and the frame on a test backend, after ratatui-core/src/terminal/.

(in-package #:tuilisp/tests)

(def-suite terminal-tests :in tuilisp)
(in-suite terminal-tests)

(defstruct (recording-backend (:include test-backend)
                              (:constructor %make-recording-backend (buffer)))
  (draws '())
  (restored nil)
  (fail-show nil))

(defun make-recording-backend (width height)
  (%make-recording-backend (buffer (rect 0 0 width height))))

(defmethod backend-draw :before ((backend recording-backend) updates)
  (when updates
    (push (mapcar (lambda (update) (list (first update) (second update)
                                         (cell-symbol (third update))))
                  updates)
          (recording-backend-draws backend))))

(defmethod show-cursor :before ((backend recording-backend))
  (when (recording-backend-fail-show backend)
    (error "cannot show the cursor")))

(defmethod restore-terminal ((backend recording-backend))
  (setf (recording-backend-restored backend) t))

(defun last-draw (backend)
  (first (recording-backend-draws backend)))

(defstruct label
  text)

(defmethod render ((label label) area buffer)
  (buffer-set-string buffer (rect-x area) (rect-y area) (label-text label) (style)))

(defstruct counter
  (value 0))

(defmethod render-stateful ((label label) area buffer state)
  (incf (counter-value state))
  (render label area buffer))

(test a-frame-that-fails-leaves-nothing-behind
  (let ((terminal (make-terminal (make-recording-backend 10 1))))
    (signals simple-error
      (draw terminal (lambda (frame)
                       (buffer-set-string (frame-buffer frame) 0 0 "garbage" (style))
                       (error "boom"))))
    (draw terminal (lambda (frame)
                     (buffer-set-string (frame-buffer frame) 0 0 "ok" (style))))
    (is (equal '("ok        ")
               (buffer-row-strings (terminal-previous-buffer terminal))))))

(defun draw-label (terminal text)
  (draw terminal (lambda (frame) (render-widget frame (make-label :text text) (frame-area frame)))))

(test terminal-fullscreen-uses-the-whole-screen
  (let ((terminal (make-terminal (make-test-backend 5 3))))
    (is (equalp (rect 0 0 5 3) (terminal-viewport-area terminal)))
    (is (equalp (rect 0 0 5 3) (terminal-last-known-area terminal)))
    (is (eq :fullscreen (terminal-viewport terminal)))))

(test terminal-draw-renders-widgets-to-the-backend
  (let* ((backend (make-test-backend 5 2))
         (terminal (make-terminal backend)))
    (draw terminal (lambda (frame)
                     (render-widget frame (make-label :text "hi") (rect 1 0 4 1))
                     (let ((state (make-counter)))
                       (render-stateful-widget frame (make-label :text "yo") (rect 0 1 5 1) state)
                       (is (= 1 (counter-value state))))))
    (test-backend-assert-lines backend '(" hi  " "yo   "))))

(test terminal-draw-sends-only-what-changed
  (let* ((backend (make-recording-backend 5 1))
         (terminal (make-terminal backend)))
    (draw-label terminal "abc")
    (is (equal '((0 0 "a") (1 0 "b") (2 0 "c")) (last-draw backend)))
    (draw-label terminal "abd")
    (is (equal '((2 0 "d")) (last-draw backend)))
    (is (= 2 (length (recording-backend-draws backend))))
    (draw-label terminal "abd")
    (is (= 2 (length (recording-backend-draws backend))))
    (test-backend-assert-lines backend '("abd  "))))

(test terminal-draw-clears-what-the-callback-no-longer-draws
  (let* ((backend (make-test-backend 4 1))
         (terminal (make-terminal backend)))
    (draw-label terminal "abcd")
    (draw-label terminal "ab")
    (test-backend-assert-lines backend '("ab  "))))

(test terminal-frame-counts-frames
  (let ((terminal (make-terminal (make-test-backend 2 1)))
        (seen '()))
    (dotimes (i 3)
      (push (frame-count (let (frame)
                           (draw terminal (lambda (f) (setf frame f)))
                           frame))
            seen))
    (is (equal '(2 1 0) seen))
    (is (= 3 (terminal-frame-count terminal)))
    (let ((completed (draw terminal #'identity)))
      (is (= 3 (completed-frame-count completed)))
      (is (equalp (rect 0 0 2 1) (completed-frame-area completed))))))

(test terminal-draw-returns-the-buffer-that-was-drawn
  (let* ((terminal (make-terminal (make-test-backend 3 1)))
         (completed (draw-label terminal "abc")))
    (is (buffer= (buffer-from-lines '("abc")) (completed-frame-buffer completed)))))

(test terminal-cursor-is-hidden-unless-the-frame-sets-it
  (let* ((backend (make-test-backend 5 3))
         (terminal (make-terminal backend)))
    (draw terminal #'identity)
    (is (not (test-backend-cursor-visible backend)))
    (draw terminal (lambda (frame) (set-cursor-position frame 3 2)))
    (is (test-backend-cursor-visible backend))
    (test-backend-assert-cursor-position backend (pos 3 2))
    (draw terminal (lambda (frame) (set-cursor-position frame (pos 1 1))))
    (test-backend-assert-cursor-position backend (pos 1 1))
    (draw terminal #'identity)
    (is (not (test-backend-cursor-visible backend)))))

(test terminal-cursor-functions-pass-through-to-the-backend
  (let* ((backend (make-test-backend 5 3))
         (terminal (make-terminal backend)))
    (hide-cursor terminal)
    (is (not (test-backend-cursor-visible backend)))
    (show-cursor terminal)
    (is (test-backend-cursor-visible backend))
    (set-cursor-position terminal 2 1)
    (is (equalp (pos 2 1) (cursor-position terminal)))
    (is (equalp (pos 2 1) (cursor-position backend)))))

(test terminal-resizes-automatically
  (let* ((backend (make-test-backend 5 2))
         (terminal (make-terminal backend))
         (area nil))
    (draw-label terminal "abc")
    (test-backend-resize backend 3 3)
    (draw terminal (lambda (frame)
                     (setf area (frame-area frame))
                     (render-widget frame (make-label :text "xyz") (frame-area frame))))
    (is (equalp (rect 0 0 3 3) area))
    (is (equalp (rect 0 0 3 3) (terminal-last-known-area terminal)))
    (is (equalp (rect 0 0 3 3) (buffer-area (terminal-current-buffer terminal))))
    (test-backend-assert-lines backend '("xyz" "   " "   "))))

(test terminal-resize-clears-the-screen
  (let* ((backend (make-test-backend 5 2))
         (terminal (make-terminal backend)))
    (draw-label terminal "abcde")
    (test-backend-resize backend 4 2)
    (terminal-resize terminal (rect 0 0 4 2))
    (test-backend-assert-lines backend '("    " "    "))))

(test terminal-does-not-resize-when-the-size-is-the-same
  (let* ((backend (make-recording-backend 5 1))
         (terminal (make-terminal backend)))
    (draw-label terminal "abc")
    (draw-label terminal "abc")
    (test-backend-assert-lines backend '("abc  "))
    (is (= 1 (length (recording-backend-draws backend))))))

(test terminal-clear-redraws-everything-on-the-next-draw
  (let* ((backend (make-recording-backend 3 1))
         (terminal (make-terminal backend)))
    (draw-label terminal "abc")
    (clear terminal)
    (test-backend-assert-lines backend '("   "))
    (draw-label terminal "abc")
    (is (= 3 (length (last-draw backend))))
    (test-backend-assert-lines backend '("abc"))))

(test terminal-clear-keeps-the-cursor
  (let* ((backend (make-test-backend 3 2))
         (terminal (make-terminal backend)))
    (set-cursor-position backend 2 1)
    (clear terminal)
    (test-backend-assert-cursor-position backend (pos 2 1))))

;;; Fixed viewport

(test terminal-fixed-viewport-draws-inside-its-area
  (let* ((backend (backend-with-rows 6 "......" "......" "......" "......"))
         (terminal (make-terminal backend :viewport (list :fixed (rect 2 1 3 2))))
         (area nil))
    (is (equalp (rect 2 1 3 2) (terminal-viewport-area terminal)))
    (draw terminal (lambda (frame)
                     (setf area (frame-area frame))
                     (render-widget frame (make-label :text "ab") (rect 2 1 3 1))
                     (render-widget frame (make-label :text "cde") (rect 2 2 3 1))))
    (is (equalp (rect 2 1 3 2) area))
    (test-backend-assert-lines backend '("......" "..ab.." "..cde." "......"))))

(test terminal-fixed-viewport-does-not-follow-the-screen-size
  (let* ((backend (make-test-backend 6 4))
         (terminal (make-terminal backend :viewport (list :fixed (rect 1 1 2 2)))))
    (test-backend-resize backend 8 6)
    (draw terminal #'identity)
    (is (equalp (rect 1 1 2 2) (terminal-viewport-area terminal)))))

(test terminal-fixed-viewport-clear-only-touches-its-area
  (let ((cases '((:full-width-at-bottom (0 1 4 2)
                  ("AAAA" "    " "    "))
                 (:full-width (0 0 4 2)
                  ("    " "    " "CCCC"))
                 (:partial (1 0 2 2)
                  ("A  A" "B  B" "CCCC")))))
    (dolist (case cases)
      (destructuring-bind (name (x y width height) expected) case
        (declare (ignorable name))
        (let* ((backend (backend-with-rows 4 "AAAA" "BBBB" "CCCC"))
               (terminal (make-terminal backend :viewport (list :fixed (rect x y width height)))))
          ;; the bottom case needs the viewport to end at the last row
          (when (eq name :full-width-at-bottom)
            (setf terminal (make-terminal backend :viewport (list :fixed (rect 0 1 4 2)))))
          (clear terminal)
          (is (equal expected (test-backend-lines backend)) "~S" name))))))

;;; Inline viewport

(test terminal-inline-viewport-starts-at-the-cursor
  (let* ((backend (make-test-backend 10 6))
         (terminal (progn (set-cursor-position backend 0 2)
                          (make-terminal backend :viewport '(:inline 3)))))
    (is (equalp (rect 0 2 10 3) (terminal-viewport-area terminal)))
    (is (equalp (rect 0 0 10 6) (terminal-last-known-area terminal)))))

(test terminal-inline-viewport-moves-up-when-it-does-not-fit
  (let* ((backend (make-test-backend 10 6))
         (terminal (progn (set-cursor-position backend 0 5)
                          (make-terminal backend :viewport '(:inline 3)))))
    (is (equalp (rect 0 3 10 3) (terminal-viewport-area terminal)))))

(test terminal-inline-viewport-is-as-high-as-the-screen-at-most
  (let ((terminal (make-terminal (make-test-backend 10 2) :viewport '(:inline 5))))
    (is (equalp (rect 0 0 10 2) (terminal-viewport-area terminal)))))

(test terminal-inline-viewport-draws-in-its-area
  (let* ((backend (make-test-backend 6 5))
         (terminal (progn (set-cursor-position backend 0 2)
                          (make-terminal backend :viewport '(:inline 2)))))
    (draw terminal (lambda (frame)
                     (render-widget frame (make-label :text "top") (frame-area frame))
                     (render-widget frame (make-label :text "bottom")
                                    (rect 0 3 6 1))))
    (test-backend-assert-lines backend '("      " "      " "top   " "bottom" "      "))))

(test terminal-insert-before-pushes-the-viewport-down
  (let* ((backend (make-test-backend 8 6))
         (terminal (make-terminal backend :viewport '(:inline 2))))
    (draw-label terminal "view")
    (insert-before terminal 1 (lambda (buffer) (buffer-set-string buffer 0 0 "log 1" (style))))
    (is (equalp (rect 0 1 8 2) (terminal-viewport-area terminal)))
    (draw-label terminal "view")
    (test-backend-assert-lines backend '("log 1   " "view    " "        " "        " "        " "        "))
    (insert-before terminal 2 (lambda (buffer)
                                (buffer-set-string buffer 0 0 "log 2" (style))
                                (buffer-set-string buffer 0 1 "log 3" (style))))
    (draw-label terminal "view")
    (test-backend-assert-lines backend '("log 1   " "log 2   " "log 3   " "view    " "        " "        "))))

(test terminal-insert-before-scrolls-the-screen-at-the-bottom
  (let* ((backend (backend-with-rows 6 "row0" "row1" "row2" "row3"))
         (terminal (progn (set-cursor-position backend 0 3)
                          (make-terminal backend :viewport '(:inline 1)))))
    (is (equalp (rect 0 3 6 1) (terminal-viewport-area terminal)))
    (insert-before terminal 2 (lambda (buffer)
                                (buffer-set-string buffer 0 0 "ins1" (style))
                                (buffer-set-string buffer 0 1 "ins2" (style))))
    (draw-label terminal "view")
    (is (equalp (rect 0 3 6 1) (terminal-viewport-area terminal)))
    (test-backend-assert-lines backend '("row2  " "ins1  " "ins2  " "view  "))
    (test-backend-assert-scrollback-lines backend '("row0  " "row1  "))))

(test terminal-insert-before-more-lines-than-fit
  (let* ((backend (make-test-backend 4 3))
         (terminal (make-terminal backend :viewport '(:inline 1))))
    (insert-before terminal 5 (lambda (buffer)
                                (dotimes (y 5)
                                  (buffer-set-string buffer 0 y (format nil "l~D" y) (style)))))
    (draw-label terminal "view")
    (test-backend-assert-lines backend '("l3  " "l4  " "view"))
    (test-backend-assert-scrollback-lines backend '("l0  " "l1  " "l2  "))))

(test terminal-insert-before-does-nothing-without-an-inline-viewport
  (let* ((backend (make-recording-backend 4 2))
         (terminal (make-terminal backend))
         (called nil))
    (insert-before terminal 1 (lambda (buffer) (declare (ignore buffer)) (setf called t)))
    (is (not called))
    (is (null (recording-backend-draws backend)))))

;;; Leaving

(test with-terminal-restores-on-normal-exit
  (let ((backend (make-recording-backend 3 1)))
    (is (= 7 (with-terminal (terminal backend)
               (draw-label terminal "abc")
               7)))
    (is (recording-backend-restored backend))
    (is (test-backend-cursor-visible backend))))

(test with-terminal-restores-after-an-error
  (let ((backend (make-recording-backend 3 1)))
    (signals error
      (with-terminal (terminal backend)
        (draw-label terminal "abc")
        (error "boom")))
    (is (recording-backend-restored backend))
    (is (test-backend-cursor-visible backend))))

(test with-terminal-restores-on-a-non-local-exit
  (let ((backend (make-recording-backend 3 1)))
    (block escape
      (with-terminal (terminal backend)
        (draw-label terminal "abc")
        (return-from escape nil)))
    (is (recording-backend-restored backend))
    (is (test-backend-cursor-visible backend))))

(test with-terminal-passes-the-viewport
  (let ((backend (make-test-backend 6 4)))
    (with-terminal (terminal backend :viewport (list :fixed (rect 1 1 2 2)))
      (is (equalp (rect 1 1 2 2) (terminal-viewport-area terminal))))))

(test with-terminal-restores-when-the-draw-callback-fails
  (let ((backend (make-recording-backend 3 1)))
    (signals error
      (with-terminal (terminal backend)
        (draw terminal (lambda (frame) (declare (ignore frame)) (error "boom")))))
    (is (recording-backend-restored backend))))

(test with-terminal-restores-the-backend-even-if-showing-the-cursor-fails
  (let ((backend (make-recording-backend 3 1)))
    (with-terminal (terminal backend)
      (hide-cursor terminal)
      (setf (recording-backend-fail-show backend) t))
    (is (recording-backend-restored backend))))
