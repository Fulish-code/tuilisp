;;;; tests/diff.lisp
;;;;
;;;; Ported from ratatui-core/src/buffer/diff.rs. Ratatui's BufferDiff is a lazy iterator; here
;;;; BUFFER-DIFF returns the list of changes, so the tests compare lists.

(in-package #:tuilisp/tests)

(def-suite diff :in tuilisp)
(in-suite diff)

(defun diff-symbols (diff)
  (apply #'concatenate 'string (mapcar (lambda (change) (cell-symbol (third change))) diff)))

(test diff-empty-buffers-yield-no-diffs
  (let ((buffer (buffer (rect 0 0 5 1))))
    (is (null (buffer-diff buffer buffer)))))

(test diff-identical-buffers-yield-no-diffs
  (let ((buffer (buffer-from-lines (list "hello"))))
    (is (null (buffer-diff buffer buffer)))))

(test diff-single-cell-change
  (let ((diff (buffer-diff (buffer-from-lines (list "hello")) (buffer-from-lines (list "hallo")))))
    (is (= 1 (length diff)))
    (is (= 1 (first (first diff))))
    (is (= 0 (second (first diff))))
    (is (string= "a" (cell-symbol (third (first diff)))))))

(test diff-all-cells-changed
  (is (= 3 (length (buffer-diff (buffer-from-lines (list "aaa")) (buffer-from-lines (list "bbb")))))))

(test diff-skip-cells-are-skipped
  (let ((prev (buffer-from-lines (list "abc")))
        (next (buffer-from-lines (list "xyz"))))
    (cell-set-diff-option (buffer-ref next 1 0) :skip)
    (let ((diff (buffer-diff prev next)))
      (is (= 2 (length diff)))
      (is (string= "x" (cell-symbol (third (first diff)))))
      (is (string= "z" (cell-symbol (third (second diff))))))))

(test diff-always-update-cells-are-emitted-even-when-identical
  (let ((prev (buffer-from-lines (list "abc")))
        (next (buffer-from-lines (list "abc"))))
    (cell-set-diff-option (buffer-ref prev 1 0) :always-update)
    (cell-set-diff-option (buffer-ref next 1 0) :always-update)
    (let ((diff (buffer-diff prev next)))
      (is (= 1 (length diff)))
      (is (= 1 (first (first diff))))
      (is (= 0 (second (first diff))))
      (is (string= "b" (cell-symbol (third (first diff))))))))

(test diff-forced-width-skips-trailing
  (let ((prev (buffer-from-lines (list "abcd")))
        (next (buffer-from-lines (list "xbcd"))))
    (cell-set-diff-option (buffer-ref next 0 0) '(:forced-width 2))
    (let ((diff (buffer-diff prev next)))
      (is (= 1 (length diff)))
      (is (string= "x" (cell-symbol (third (first diff))))))))

(test diff-vs16-trailing-cell-unchanged
  (let ((prev (buffer (rect 0 0 4 1)))
        (next (buffer (rect 0 0 4 1))))
    (buffer-set-string prev 0 0 (u #x2328 #xFE0F) (style))
    (buffer-set-string prev 2 0 "ab" (style))
    (buffer-set-string next 0 0 (u #x2328 #xFE0F) (style :fg :red))
    (buffer-set-string next 2 0 "ab" (style))
    ;; only the emoji cell differs (in its style); the trailing cell is the same in both
    (let ((diff (buffer-diff prev next)))
      (is (= 1 (length diff)))
      (is (= 0 (first (first diff))))
      (is (= 0 (second (first diff)))))))

(test diff-deprecated-skip-flag-is-respected
  (let ((prev (buffer-from-lines (list "abc")))
        (next (buffer-from-lines (list "xyz"))))
    (cell-set-skip (buffer-ref next 1 0) t)
    (is (string= "xz" (diff-symbols (buffer-diff prev next))))))

(test diff-forced-width-takes-precedence-over-deprecated-skip
  (let ((prev (buffer-from-lines (list "abcd")))
        (next (buffer-from-lines (list "xbcd"))))
    (cell-set-skip (buffer-ref next 0 0) t)
    (cell-set-diff-option (buffer-ref next 0 0) '(:forced-width 2))
    ;; the forced width wins over the flag, so the cell is diffed with its forced width
    (is (string= "x" (diff-symbols (buffer-diff prev next))))))

(test diff-uncovered-trailing-cells-emitted-when-wide-char-style-changes
  ;; Regression test for the uncovered trailing cell bug. When a wide character with a
  ;; background is replaced by a narrow one, its trailing cell was reset in the buffer and has
  ;; the default style in both buffers, so the diff would skip it. But the terminal painted
  ;; both columns with the background, so the trailing cell has to be drawn.
  ;; The width 12 fits six wide characters. Columns 5, 7, 9 and 11 are the trailing cells of the
  ;; wide characters that Hello does not cover.
  (let ((prev (buffer (rect 0 0 12 1)))
        (next (buffer (rect 0 0 12 1))))
    (buffer-set-string prev 0 0 (u #x4F60 #x597D #xFF0C #x4E16 #x754C #xFF01) (style :bg :blue))
    (buffer-set-string next 0 0 "Hello" (style))
    (let ((diff (buffer-diff prev next)))
      (dolist (x '(5 7 9 11))
        (is (diff-has-p diff x 0)
            "expected an update for the trailing cell at x=~D" x)))))

(test diff-uncovered-trailing-cells-emitted-when-wide-chars-partially-replaced
  ;; The character at columns 6 and 7 is replaced by a w with the same background, so
  ;; comparing backgrounds would not draw column 7, but the terminal painted it blue.
  (let ((prev (buffer (rect 0 0 12 1)))
        (next (buffer (rect 0 0 12 1))))
    (buffer-set-string prev 0 0 (u #x4F60 #x597D #xFF0C #x4E16 #x754C #xFF01) (style :bg :blue))
    (buffer-set-string next 0 0 (u #x55B5 #x545C "www") (style :bg :blue))
    (is (diff-has-p (buffer-diff prev next) 7 0))))

(test diff-no-force-update-when-wide-char-has-default-style
  ;; the replaced wide characters had the default style, so nothing is drawn on their
  ;; trailing cells
  (let ((prev (buffer (rect 0 0 12 1)))
        (next (buffer (rect 0 0 12 1))))
    (buffer-set-string prev 0 0 (u #x4F60 #x597D #xFF0C #x4E16 #x754C #xFF01) (style))
    (buffer-set-string next 0 0 "Hello" (style))
    (let ((diff (buffer-diff prev next)))
      (dolist (x '(5 7 9 11))
        (is (not (diff-has-p diff x 0))
            "expected no update for the trailing cell at x=~D" x)))))

(test diff-shrinking-wide-glyph-clears-trailing-cell
  ;; Regression for ratatui issue 2585: a wide glyph (the fullwidth plus sign) is replaced by
  ;; narrower content. The trailing cell is blank in both buffers, so only the width of the
  ;; previous glyph can force it to be drawn.
  (let ((prev (buffer (rect 0 0 2 1)))
        (next (buffer (rect 0 0 2 1))))
    (buffer-set-string prev 0 0 (u #xFF0B) (style))
    ;; a style that would leave artifacts (anything except the foreground color)
    (cell-set-bg (buffer-ref prev 0 0) :red)
    (is (string= (u #xFF0B) (symbol-at prev 0)))
    ;; the trailing cell is reset to a blank when the wide glyph is written
    (is (string= " " (symbol-at prev 1)))
    (is (cell= (svref (buffer-content next) 1) (svref (buffer-content prev) 1)))
    (let ((diff (buffer-diff prev next)))
      (is (= 2 (length diff)))
      (is (equal '(0 0) (list (first (first diff)) (second (first diff)))))
      (is (string= " " (cell-symbol (third (first diff)))))
      ;; the trailing cell is drawn although it is identical in both buffers, or the right half
      ;; of the old glyph and its background would stay on the screen
      (is (equal '(1 0) (list (first (second diff)) (second (second diff)))))
      (is (string= " " (cell-symbol (third (second diff))))))))

(test diff-shrinking-wide-glyph-clears-trailing-background
  (let ((prev (buffer (rect 0 0 2 1)))
        (next (buffer (rect 0 0 2 1))))
    (buffer-set-string prev 0 0 (u #xFF0B) (style :bg :blue))
    (is (diff-has-p (buffer-diff prev next) 1 0))))

(test diff-trailing-range-cell-style-change-is-emitted
  ;; A cell with content inside the trailing range, whose style changes between frames, must be
  ;; drawn. Widget A draws a wide character with a blue background at column 0, then widget B
  ;; writes an X over its trailing cell at column 1. In the next frame widget A writes a narrow
  ;; a and widget B an X with another foreground. The symbol at column 1 is the same, but the
  ;; previous wide character has a background that shows on blanks, so the cell is drawn.
  (let ((prev (buffer (rect 0 0 3 1)))
        (next (buffer (rect 0 0 3 1))))
    (buffer-set-string prev 0 0 (u #x4F60) (style :bg :blue))
    (cell-set-bg (cell-set-fg (cell-set-symbol (svref (buffer-content prev) 1) "X") :red) :reset)
    (buffer-set-string next 0 0 "a" (style))
    (cell-set-bg (cell-set-fg (cell-set-symbol (svref (buffer-content next) 1) "X") :green) :reset)
    (is (diff-has-p (buffer-diff prev next) 1 0))))

(test diff-trailing-range-wide-char-trailing-not-corrupted
  ;; When the trailing loop draws a wide character, its own trailing column has to be skipped, or
  ;; the main loop would draw a blank over the right half of it. Here a replaces the first wide
  ;; character and the second one is drawn from the trailing range.
  (let ((prev (buffer (rect 0 0 4 1)))
        (next (buffer (rect 0 0 4 1))))
    (buffer-set-string prev 0 0 (u #x4F60 #x597D) (style :bg :blue))
    (buffer-set-string next 0 0 "a" (style :bg :blue))
    (buffer-set-string next 1 0 (u #x597D) (style :bg :blue))
    (let ((diff (buffer-diff prev next)))
      (is (not (diff-has-p diff 2 0)))
      (is (find-if (lambda (change)
                     (and (= 1 (first change)) (= 0 (second change))
                          (string= (u #x597D) (cell-symbol (third change)))))
                   diff)))))

(test diff-mismatched-widths-signals-an-error
  (let ((prev (buffer (rect 0 0 5 1)))
        (next (buffer (rect 0 0 10 1))))
    (is (search "buffer areas must have the same x, y, and width"
                (error-text (lambda () (buffer-diff prev next)))))))

(test diff-different-heights-compares-the-shared-rows
  (let ((prev (buffer-from-lines (list "ab" "cd" "ef")))
        (next (buffer-from-lines (list "ab" "xd"))))
    (is (diff= (list (list 0 1 (cell "x"))) (buffer-diff prev next)))
    (is (diff= (list (list 0 1 (cell "c"))) (buffer-diff next prev)))))
