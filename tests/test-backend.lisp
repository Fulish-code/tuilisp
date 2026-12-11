;;;; tests/test-backend.lisp
;;;;
;;;; Tests for the backend protocol on TEST-BACKEND, after ratatui-core/src/backend/test.rs.

(in-package #:tuilisp/tests)

(def-suite test-backend-tests :in tuilisp)
(in-suite test-backend-tests)

(defun padded (string width)
  ;; not (format nil "~VA" ...): some implementations ignore the column count
  (concatenate 'string string (make-string (- width (length string)) :initial-element #\Space)))

(defun backend-with-rows (width &rest rows)
  "A test backend WIDTH columns wide that shows ROWS."
  (let ((backend (make-test-backend width (length rows))))
    (loop for row in rows
          for y from 0
          do (buffer-set-string (test-backend-buffer backend) 0 y row (style)))
    backend))

(test test-backend-starts-blank-with-a-visible-cursor
  (let ((backend (make-test-backend 4 2)))
    (is (equal '("    " "    ") (test-backend-lines backend)))
    (is (test-backend-cursor-visible backend))
    (is (equalp (size 4 2) (backend-size backend)))
    (test-backend-assert-cursor-position backend (pos 0 0))))

(test test-backend-from-lines
  (is (equal '("ab" "cd") (test-backend-lines (test-backend-from-lines '("ab" "cd"))))))

(test test-backend-draw-copies-cells
  (let ((backend (make-test-backend 10 2))
        (cell (cell "a")))
    (backend-draw backend (list (list 0 0 cell) (list 0 1 cell)))
    (cell-set-symbol cell "z")
    (test-backend-assert-lines backend (list (padded "a" 10) (padded "a" 10)))))

(test test-backend-draw-outside-of-the-screen-is-an-error
  (signals buffer-index-error (backend-draw (make-test-backend 2 2) (list (list 2 0 (cell "a"))))))

(test test-backend-draw-keeps-styles
  (let ((backend (make-test-backend 2 1))
        (expected (buffer-from-lines '("ab"))))
    (backend-draw backend (list (list 0 0 (cell-set-fg (cell "a") :red))
                                (list 1 0 (cell "b"))))
    (buffer-set-style expected (rect 0 0 1 1) (style :fg :red))
    (test-backend-assert-buffer backend expected)))

(test test-backend-cursor
  (let ((backend (make-test-backend 10 10)))
    (hide-cursor backend)
    (is (not (test-backend-cursor-visible backend)))
    (show-cursor backend)
    (is (test-backend-cursor-visible backend))
    (set-cursor-position backend 5 6)
    (is (equalp (pos 5 6) (cursor-position backend)))
    (set-cursor-position backend (pos 1 2))
    (test-backend-assert-cursor-position backend (pos 1 2))))

(test test-backend-clear
  (let ((backend (backend-with-rows 4 "aaaa" "aaaa")))
    (clear backend)
    (test-backend-assert-lines backend '("    " "    "))))

(defun cleared-rows (clear-type x y)
  (let ((backend (backend-with-rows 5 "aaaaa" "aaaaa" "aaaaa")))
    (set-cursor-position backend x y)
    (clear-region backend clear-type)
    (test-backend-lines backend)))

(test test-backend-clear-region
  (is (equal '("     " "     " "     ") (cleared-rows :all 2 1)))
  (is (equal '("aaaaa" "aa   " "     ") (cleared-rows :after-cursor 2 1)))
  (is (equal '("     " "   aa" "aaaaa") (cleared-rows :before-cursor 2 1)))
  (is (equal '("aaaaa" "     " "aaaaa") (cleared-rows :current-line 2 1)))
  (is (equal '("aaaaa" "aa   " "aaaaa") (cleared-rows :until-new-line 2 1))))

(test test-backend-window-size
  (multiple-value-bind (columns-rows pixels) (window-size (make-test-backend 10 3))
    (is (equalp (size 10 3) columns-rows))
    (is (equalp (size 640 480) pixels))))

(test test-backend-resize
  (let ((backend (make-test-backend 4 2)))
    (test-backend-resize backend 3 3)
    (is (equalp (size 3 3) (backend-size backend)))
    (is (equal '("   " "   " "   ") (test-backend-lines backend)))))

(test test-backend-append-lines-moves-the-cursor
  (let ((backend (make-test-backend 5 4)))
    (append-lines backend 2)
    (test-backend-assert-cursor-position backend (pos 1 2))
    (append-lines backend 9)
    (test-backend-assert-cursor-position backend (pos 2 3))
    (test-backend-assert-scrollback-lines backend '("     " "     " "     " "     " "     "
                                                    "     " "     " "     "))))

(test test-backend-append-lines-scrolls-into-the-scrollback
  (let ((backend (backend-with-rows 3 "aaa" "bbb" "ccc")))
    (set-cursor-position backend 0 2)
    (append-lines backend 2)
    (test-backend-assert-lines backend '("ccc" "   " "   "))
    (test-backend-assert-scrollback-lines backend '("aaa" "bbb"))
    (test-backend-assert-cursor-position backend (pos 1 2))))

(test test-backend-append-lines-without-scrolling
  (let ((backend (backend-with-rows 3 "aaa" "bbb" "ccc")))
    (append-lines backend 1)
    (test-backend-assert-lines backend '("aaa" "bbb" "ccc"))
    (is (null (test-backend-scrollback-lines backend)))))

(test test-backend-text-skips-cells-hidden-by-wide-characters
  (let ((backend (make-test-backend 4 1)))
    (buffer-set-string (test-backend-buffer backend) 0 0 (concatenate 'string (string (code-char #x4E16)) "a") (style))
    (is (equal (list (concatenate 'string (string (code-char #x4E16)) "a ")) (test-backend-lines backend)))))

(test test-backend-assertions-signal-errors
  (let ((backend (make-test-backend 2 1)))
    (signals test-backend-assertion-error (test-backend-assert-lines backend '("ab")))
    (signals test-backend-assertion-error (test-backend-assert-buffer backend (buffer-from-lines '("ab"))))
    (signals test-backend-assertion-error (test-backend-assert-scrollback-lines backend '("x")))
    (signals test-backend-assertion-error
      (test-backend-assert-cursor-position backend (pos 1 0)))
    (is (search "expected" (handler-case (test-backend-assert-lines backend '("ab"))
                             (test-backend-assertion-error (e)
                               (test-backend-assertion-error-message e)))))))
