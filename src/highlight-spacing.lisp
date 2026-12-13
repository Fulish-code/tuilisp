;;;; src/highlight-spacing.lisp
;;;;
;;;; When a list or a table leaves room for the highlight symbol.
;;;; Port of ratatui-widgets/src/table/highlight_spacing.rs.

(in-package #:tuilisp)

(deftype highlight-spacing ()
  "When the rows of a list or a table are moved to the right to leave room for the highlight
symbol: :ALWAYS, :WHEN-SELECTED (when a row is selected, the default) or :NEVER. Ratatui's
HighlightSpacing."
  '(member :always :when-selected :never))

(defparameter *highlight-spacing-names*
  '((:always . "Always") (:when-selected . "WhenSelected") (:never . "Never"))
  "The names of the highlight spacings as Rust's strum prints and parses them.")

(defun highlight-spacing-string (spacing)
  "The name of SPACING as Ratatui's Display shows it: \"Always\", \"WhenSelected\" or \"Never\"."
  (check-type spacing highlight-spacing)
  (cdr (assoc spacing *highlight-spacing-names*)))

(defun parse-highlight-spacing (string)
  "The highlight spacing named STRING (as HIGHLIGHT-SPACING-STRING prints it), or NIL if there
is none."
  (car (rassoc string *highlight-spacing-names* :test #'string=)))

(defun highlight-spacing-should-add-p (spacing has-selection)
  "True if SPACING asks for room for the highlight symbol, when HAS-SELECTION says whether a row
is selected. Ratatui's HighlightSpacing::should_add."
  (ecase spacing
    (:always t)
    (:when-selected (and has-selection t))
    (:never nil)))
