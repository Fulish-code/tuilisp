;;;; tests/highlight-spacing.lisp
;;;;
;;;; Ported from ratatui-widgets/src/table/highlight_spacing.rs.

(in-package #:tuilisp/tests)

(def-suite highlight-spacing :in tuilisp)
(in-suite highlight-spacing)

(test highlight-spacing-to-string
  (is (string= "Always" (highlight-spacing-string :always)))
  (is (string= "WhenSelected" (highlight-spacing-string :when-selected)))
  (is (string= "Never" (highlight-spacing-string :never))))

(test highlight-spacing-from-string
  (is (eq :always (parse-highlight-spacing "Always")))
  (is (eq :when-selected (parse-highlight-spacing "WhenSelected")))
  (is (eq :never (parse-highlight-spacing "Never")))
  (is (null (parse-highlight-spacing ""))))

(test highlight-spacing-should-add
  (is (highlight-spacing-should-add-p :always t))
  (is (highlight-spacing-should-add-p :always nil))
  (is (highlight-spacing-should-add-p :when-selected t))
  (is (not (highlight-spacing-should-add-p :when-selected nil)))
  (is (not (highlight-spacing-should-add-p :never t)))
  (is (not (highlight-spacing-should-add-p :never nil))))
