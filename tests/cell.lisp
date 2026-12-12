;;;; tests/cell.lisp
;;;;
;;;; Ported from ratatui-core/src/buffer/{cell,cell_width}.rs. Cell::merge_symbol has no unit
;;;; tests in Ratatui, only the examples of its documentation, which are ported here.

(in-package #:tuilisp/tests)

(def-suite cell :in tuilisp)
(in-suite cell)

(test cell-new
  (let ((cell (cell (u #x3042))))
    (is (string= (u #x3042) (cell-symbol cell)))
    (is (eq :reset (cell-fg cell)))
    (is (eq :reset (cell-bg cell)))
    (is (eq :reset (cell-underline-color cell)))
    (is (zerop (cell-modifier cell)))
    (is (eq :none (cell-diff-option cell)))
    (is (null (cell-skip cell)))))

(test cell-empty
  (is (string= " " (cell-symbol (cell)))))

(test cell-set-symbol
  (let ((cell (cell)))
    (cell-set-symbol cell (u #x3042))
    (is (string= (u #x3042) (cell-symbol cell)))
    ;; several code points joined with ZWJ
    (cell-set-symbol cell (u #x1F468 #x200D #x1F469 #x200D #x1F467 #x200D #x1F466))
    (is (string= (u #x1F468 #x200D #x1F469 #x200D #x1F467 #x200D #x1F466) (cell-symbol cell)))))

(test cell-append-symbol
  (let ((cell (cell)))
    (cell-set-symbol cell (u #x3042))
    (tuilisp::cell-append-symbol cell (u #x200B))
    (is (string= (u (u #x3042) #x200B) (cell-symbol cell)))))

(test cell-append-symbol-to-empty-cell
  ;; appending to a cell without a symbol starts from nothing, not from the blank
  (let ((cell (cell)))
    (tuilisp::cell-append-symbol cell (u #x200B))
    (is (string= (u #x200B) (cell-symbol cell)))))

(test cell-set-char
  (let ((cell (cell)))
    (cell-set-char cell (code-char #x3042))
    (is (string= (u #x3042) (cell-symbol cell)))))

(test cell-set-fg
  (let ((cell (cell)))
    (cell-set-fg cell :red)
    (is (eq :red (cell-fg cell)))))

(test cell-set-bg
  (let ((cell (cell)))
    (cell-set-bg cell :red)
    (is (eq :red (cell-bg cell)))))

(test cell-set-style
  (let ((cell (cell)))
    (cell-set-style cell (style :fg :red :bg :blue))
    (is (eq :red (cell-fg cell)))
    (is (eq :blue (cell-bg cell)))))

(test cell-set-style-modifiers
  (let ((cell (cell)))
    (cell-set-style cell (style :add-modifier '(:bold :italic) :underline-color :green))
    (is (= (modifier :bold :italic) (cell-modifier cell)))
    (is (eq :green (cell-underline-color cell)))
    ;; colors that are not set stay, modifiers are added and removed
    (cell-set-style cell (style :sub-modifier :bold :add-modifier :dim))
    (is (= (modifier :italic :dim) (cell-modifier cell)))
    (is (eq :green (cell-underline-color cell)))))

(test cell-set-skip
  (let ((cell (cell)))
    (cell-set-diff-option cell :skip)
    (is (eq :skip (cell-diff-option cell)))))

(test cell-set-always-update
  (let ((cell (cell)))
    (cell-set-diff-option cell :always-update)
    (is (eq :always-update (cell-diff-option cell)))))

(test cell-set-diff-option-rejects-bad-options
  (signals type-error (cell-set-diff-option (cell) :forced-width))
  (signals type-error (cell-set-diff-option (cell) '(:forced-width 0))))

(test cell-reset
  (let ((cell (cell)))
    (cell-set-symbol cell (u #x3042))
    (cell-set-fg cell :red)
    (cell-set-bg cell :blue)
    (cell-set-diff-option cell :skip)
    (cell-reset cell)
    (is (string= " " (cell-symbol cell)))
    (is (eq :reset (cell-fg cell)))
    (is (eq :reset (cell-bg cell)))
    (is (eq :none (cell-diff-option cell)))))

(test cell-style
  (is (equalp (style :fg :reset :bg :reset :underline-color :reset)
              (cell-style (cell)))))

(test cell-style-has-the-modifiers-of-the-cell
  (let ((cell (cell)))
    (cell-set-style cell (style :fg :red :add-modifier :bold))
    (is (equalp (style :fg :red :bg :reset :underline-color :reset :add-modifier :bold)
                (cell-style cell)))))

(test cell-default
  (is (string= " " (cell-symbol (cell)))))

(test cell-from-char
  (is (cell= (cell "a") (cell #\a))))

(test cell-eq
  (is (cell= (cell (u #x3042)) (cell (u #x3042)))))

(test cell-ne
  (is (not (cell= (cell (u #x3042)) (cell (u #x3044))))))

(test cell-ne-on-any-field
  (let ((base (cell "a")))
    (is (not (cell= base (cell-set-fg (cell "a") :red))))
    (is (not (cell= base (cell-set-bg (cell "a") :red))))
    (is (not (cell= base (let ((cell (cell "a")))
                           (setf (cell-underline-color cell) :red)
                           cell))))
    (is (not (cell= base (cell-set-style (cell "a") (bold (style))))))
    (is (not (cell= base (cell-set-diff-option (cell "a") :skip))))
    (is (not (cell= base (cell-set-skip (cell "a") t))))))

(test cell-without-symbol-equals-blank
  (is (cell= (cell) (cell " ")))
  (is (not (cell= (cell) (cell "")))))

(test cell-copy
  (let* ((cell (cell-set-fg (cell "a") :red))
         (copy (copy-cell cell)))
    (cell-set-symbol copy "b")
    (is (string= "a" (cell-symbol cell)))
    (is (eq :red (cell-fg copy)))))

(test cell-width
  (is (= 1 (cell-width (cell "a"))))
  (is (= 2 (cell-width (cell (u #x3042)))))
  (is (= 1 (cell-width (cell))))
  (is (= 0 (cell-width (cell ""))))
  (is (= 2 (cell-width (cell (u #xFF76 #xFF9E))))))

(test cell-forced-width
  (is (= 4 (cell-width (cell-set-diff-option (cell "ab") '(:forced-width 4)))))
  (is (= 1 (cell-width (cell-set-diff-option (cell (u #x3042)) '(:forced-width 1)))))
  (is (= 2 (cell-width (cell-set-diff-option (cell (u #x3042)) :always-update)))))

(test cell-print
  (is (string= "#<CELL \" \">" (prin1-to-string (cell))))
  (is (string= "#<CELL \"a\" :FG :RED :BG (RGB 1 2 3) :MODIFIER '(:BOLD :ITALIC) :DIFF-OPTION :SKIP>"
               (prin1-to-string
                (cell-set-diff-option
                 (cell-set-style (cell "a") (style :fg :red :bg (rgb 1 2 3)
                                                   :add-modifier '(:bold :italic)))
                 :skip)))))

;;; Cell width (cell_width.rs)

(test cell-width-wide-char
  (is (= 2 (string-cell-width (u #x3042)))))

(test cell-width-empty
  (is (= 0 (string-cell-width ""))))

(test cell-width-ascii-control-counts-as-one
  (is (= 1 (string-cell-width (u 27))))
  (is (= 1 (string-cell-width (u 0)))))

(test cell-width-halfwidth-dakuten-alone
  (is (= 1 (string-cell-width (u #xFF9E)))))

(test cell-width-halfwidth-handakuten-alone
  (is (= 1 (string-cell-width (u #xFF9F)))))

(test cell-width-halfwidth-katakana-with-dakuten
  ;; halfwidth katakana and a non-combining dakuten
  (is (= 2 (string-cell-width (u #xFF76 #xFF9E))))
  (is (= 2 (string-cell-width (u #xFF7B #xFF9E)))))

(test cell-width-halfwidth-katakana-with-handakuten
  (is (= 2 (string-cell-width (u #xFF8A #xFF9F))))
  (is (= 2 (string-cell-width (u #xFF8B #xFF9F)))))

(test cell-width-non-katakana-with-halfwidth-dakuten
  ;; linguistically wrong, but the mark still takes one column
  (is (= 2 (string-cell-width (u "a" #xFF9E))))
  (is (= 2 (string-cell-width (u "1" #xFF9F))))
  (is (= 3 (string-cell-width (u #x3042 #xFF9E))))
  (is (= 3 (string-cell-width (u #x7D05 #xFF9E)))))

(test cell-width-combining-dakuten-no-special-handling
  ;; U+3099 follows unicode-width
  (is (= 1 (string-cell-width (u #xFF76 #x3099))))
  (is (= 2 (string-cell-width (u #x30AB #x3099)))))

(test cell-width-combining-handakuten-no-special-handling
  (is (= 1 (string-cell-width (u #xFF8A #x309A))))
  (is (= 2 (string-cell-width (u #x30CF #x309A)))))

(test cell-width-mixed-text-unchanged
  (is (= 1 (string-cell-width "a")))
  (is (= 2 (string-cell-width (u #x3042))))
  (is (= 1 (string-cell-width (u #xFF76))))
  (is (= 2 (string-cell-width (u #x30AB))))
  (is (= 4 (string-cell-width (u "a" #xFF76 #xFF9E "b"))))
  (is (= 4 (string-cell-width (u #x3042 #xFF76 #xFF9E)))))

;;; Cell::merge_symbol

(test cell-merge-symbol-doc-examples
  (is (string= (u #x2546) (cell-symbol (cell-merge-symbol (cell (u #x2518)) (u #x250F) :exact))))
  (is (string= (u #x253C) (cell-symbol (cell-merge-symbol (cell (u #x256D)) (u #x2518) :fuzzy)))))

(test cell-merge-symbol-replaces-with-the-replace-strategy
  (is (string= (u #x250F) (cell-symbol (cell-merge-symbol (cell (u #x2518)) (u #x250F) :replace)))))

(test cell-merge-symbol-on-a-cell-with-no-symbol-sets-the-symbol
  (dolist (strategy '(:replace :exact :fuzzy))
    (is (string= (u #x250F) (cell-symbol (cell-merge-symbol (cell) (u #x250F) strategy))))))

(test cell-merge-symbol-returns-the-cell
  (let ((cell (cell (u #x2502))))
    (is (eq cell (cell-merge-symbol cell (u #x2500) :exact)))
    (is (string= (u #x253C) (cell-symbol cell)))))

(test cell-merge-symbol-keeps-the-style-and-checks-the-symbol
  (let ((cell (cell-set-fg (cell (u #x2502)) :red)))
    (cell-merge-symbol cell (u #x2500) :exact)
    (is (eq :red (cell-fg cell))))
  (signals type-error (cell-merge-symbol (cell) :not-a-string :exact)))
