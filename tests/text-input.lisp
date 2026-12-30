;;;; tests/text-input.lisp

(in-package #:tuilisp/tests)

(def-suite text-input :in tuilisp)
(in-suite text-input)

(defun feed (state &rest events)
  (dolist (event events)
    (input-handle-event state (if (event-p event) event (key-event event)))))

(defun type-into (state string)
  (loop for char across string do (feed state char)))


(test input-editing
  (let ((state (make-input-state)))
    (type-into state "select 1")
    (feed state :home :right :delete)
    (is (string= "slect 1" (input-state-text state)))
    (feed state #\e :end :backspace #\2)
    (is (string= "select 2" (input-state-text state)))
    (feed state (key-event :left :modifiers '(:control)))
    (is (= 7 (input-state-cursor state)))
    (feed state (key-event #\k :modifiers '(:control)))
    (is (string= "select " (input-state-text state)))
    (feed state (key-event #\w :modifiers '(:control)))
    (is (string= "" (input-state-text state)))))

(test input-clusters-and-paste
  (let ((state (make-input-state))
        (accented (coerce (list #\e (code-char #x301)) 'string)))
    (input-insert state accented)
    (input-insert state (string (code-char #x4E2D)))
    (is (= 2 (input-state-cursor state)))
    (feed state :left :left :delete)
    (is (= 1 (length (input-state-text state))))
    (input-handle-event state (paste-event (format nil "a~%b~Cc" (code-char 9))))
    (is (string= "a b c" (subseq (input-state-text state) 0 5)))))

(test input-history
  (let ((state (make-input-state)))
    (type-into state "one")
    (is (eq :submit (input-handle-event state (key-event :enter))))
    (input-set-text state "two")
    (input-handle-event state (key-event :enter))
    (input-set-text state "draft")
    (feed state :up)
    (is (string= "two" (input-state-text state)))
    (feed state :up :up)
    (is (string= "one" (input-state-text state)))
    (feed state :down :down)
    (is (string= "draft" (input-state-text state)))))

(test input-horizontal-scroll-with-wide-characters
  (let* ((state (make-input-state :text "abc中中中"))
         (backend (make-test-backend 5 1))
         (terminal (make-terminal backend)))
    (flet ((show ()
             (draw terminal (lambda (frame)
                              (render-widget frame (make-text-input :state state) (frame-area frame))))
             (first (test-backend-lines backend))))
      ;; only two wide characters and the cursor fit
      (is (search "中中" (show)))
      (is (= 4 (input-cursor-column state)))
      (feed state :home)
      (is (string= "abc中" (show)))
      (is (= 0 (input-cursor-column state))))))

;;; Reading sqlite3's output, and checking statements

(test a-placeholder-is-shown-until-something-is-typed
  (let ((state (make-input-state))
        (buffer (buffer (rect 0 0 12 1))))
    (flet ((row ()
             (buffer-reset buffer)
             (render (make-text-input :state state :placeholder "your name") (buffer-area buffer) buffer)
             (first (buffer-row-strings buffer))))
      (is (equal "your name   " (row)))
      (type-into state "Ann")
      (is (equal "Ann         " (row))))))

(test a-mask-hides-the-text-and-keeps-the-cursor-right
  (let ((state (make-input-state))
        (buffer (buffer (rect 0 0 8 1))))
    (type-into state "a中b")
    (render (make-text-input :state state :mask #\*) (buffer-area buffer) buffer)
    (is (equal "***     " (first (buffer-row-strings buffer))))
    (is (= 3 (input-cursor-column state #\*)))
    (is (= 4 (input-cursor-column state)))))

(test a-maximum-length-stops-typing-and-pasting
  (let ((state (make-input-state :text "abcdef" :max-length 4)))
    (is (equal "abcd" (input-state-text state)))
    (type-into state "z")
    (is (equal "abcd" (input-state-text state)))
    (feed state :backspace :home)
    (input-insert state "xyz")
    (is (equal "xabc" (input-state-text state)))
    (is (= 1 (input-state-cursor state)))))

(test a-click-puts-the-cursor-under-the-pointer
  (let ((state (make-input-state :text "a中bc"))
        (buffer (buffer (rect 0 0 12 3))))
    (flet ((click (column row)
             (input-handle-event state (mouse-event :down :left column row))))
      (is (null (click 2 1)))
      (render (make-text-input :state state) (rect 2 1 8 1) buffer)
      (is (click 3 1))
      (is (= 1 (input-state-cursor state)))
      (is (click 5 1))
      (is (= 2 (input-state-cursor state)))
      (is (click 9 1))
      (is (= 4 (input-state-cursor state)))
      (is (null (click 2 0))))))

(test a-long-line-shows-its-end-and-then-its-start
  (let ((state (make-input-state :text (concatenate 'string "ab" (make-string 20000 :initial-element #\x) "yz")))
        (buffer (buffer (rect 0 0 6 1))))
    (render (make-text-input :state state) (buffer-area buffer) buffer)
    (is (equal '("xxxyz ") (buffer-row-strings buffer)))
    (is (= 5 (input-cursor-column state)))
    (input-handle-event state (key-event :home))
    (render (make-text-input :state state) (buffer-area buffer) buffer)
    (is (equal '("abxxxx") (buffer-row-strings buffer)))))
