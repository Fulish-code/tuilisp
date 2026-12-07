;;;; tests/assert.lisp
;;;;
;;;; Buffer comparison for tests, and the tests ported from ratatui-core/src/buffer/assert.rs.
;;;; Rust's assert_buffer_eq! is deprecated in favour of assert_eq! on the buffers, whose Debug
;;;; output shows the differences; ASSERT-BUFFER= does the same with BUFFER-DEBUG-STRING and
;;;; the list of changed cells.

(in-package #:tuilisp/tests)

(def-suite buffer-assert :in tuilisp)
(in-suite buffer-assert)

(defun buffer-mismatch (expected actual)
  "NIL if the buffers EXPECTED and ACTUAL are equal, otherwise a text that says how they differ."
  (cond
    ((not (equalp (buffer-area expected) (buffer-area actual)))
     (format nil "buffer areas not equal~%expected: ~A~%actual:   ~A"
             (buffer-debug-string expected) (buffer-debug-string actual)))
    ((buffer= expected actual) nil)
    (t
     (let ((changes (buffer-diff expected actual)))
       (if changes
           (format nil "buffer contents not equal~%expected: ~A~%actual:   ~A~%diff:~%~{~A~^~%~}"
                   (buffer-debug-string expected) (buffer-debug-string actual)
                   (loop for (x y cell) in changes
                         for i from 0
                         collect (format nil "~D: at (~D, ~D)~%  expected: ~S~%  actual:   ~S"
                                         i x y (buffer-ref expected x y) cell)))
           ;; the diff leaves out cells that are skipped or hidden by wide characters
           "buffers are not equal in an unexpected way")))))

(defun assert-buffer= (expected actual)
  "Check that the buffer ACTUAL equals EXPECTED. When it does not, the failure shows both
buffers and the cells that changed."
  (let ((mismatch (buffer-mismatch expected actual)))
    (is (null mismatch) "~A" mismatch)))

(test assert-buffer-does-not-fail-on-equal-buffers
  (let ((buffer (buffer (rect 0 0 5 1)))
        (other (buffer (rect 0 0 5 1))))
    (is (null (buffer-mismatch buffer other)))
    (assert-buffer= buffer other)))

(test assert-buffer-fails-on-unequal-area
  (let ((buffer (buffer (rect 0 0 5 1)))
        (other (buffer (rect 0 0 6 1))))
    (is (search "buffer areas not equal" (buffer-mismatch buffer other)))))

(test assert-buffer-fails-on-unequal-style
  (let ((buffer (buffer (rect 0 0 5 1)))
        (other (buffer (rect 0 0 5 1))))
    (buffer-set-string other 0 0 " " (style :fg :red))
    (let ((mismatch (buffer-mismatch buffer other)))
      (is (search "buffer contents not equal" mismatch))
      (is (search "0: at (0, 0)" mismatch))
      (is (search "actual:   #<CELL \" \" :FG :RED>" mismatch)))))

(test assert-buffer-fails-on-differences-the-diff-leaves-out
  (let ((buffer (buffer-from-lines '("abc")))
        (other (buffer-from-lines '("abc"))))
    (cell-set-diff-option (buffer-ref other 1 0) :skip)
    (is (search "buffers are not equal in an unexpected way" (buffer-mismatch buffer other)))))
