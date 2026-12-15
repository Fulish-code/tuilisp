;;;; tests/style-macros.lisp
;;;;
;;;; Tests for COMPOSE-STYLE, WITH-STYLES, DEFINE-STYLE and STYLED.

(in-package #:tuilisp/tests)

(def-suite style-macros-tests :in tuilisp)
(in-suite style-macros-tests)

(test compose-style-parts
  (is (equalp (style) (compose-style)))
  (is (equalp (style :fg :red) (compose-style :red)))
  (is (equalp (style :fg :red) (compose-style :fg :red)))
  (is (equalp (style :bg :blue) (compose-style :on :blue)))
  (is (equalp (style :bg :blue) (compose-style :bg :blue)))
  (is (equalp (style :add-modifier :bold) (compose-style :bold)))
  (is (equalp (style :fg :red :bg :black :add-modifier '(:bold :italic))
              (compose-style :red :on :black :bold :italic)))
  (is (equalp (style :fg :red :add-modifier :bold) (compose-style '(:fg :red :add-modifier :bold))))
  (is (equalp (style :underline-color :green) (compose-style :underline-color :green)))
  (is (equalp (style :fg :red) (compose-style nil :red nil))))

(test compose-style-later-parts-win
  (is (equalp (style :fg :blue) (compose-style :red :blue)))
  (is (equalp (compose-style :red :bold :not :bold)
              (style-remove-modifiers (style :fg :red) :bold)))
  (is (equalp (style-add-modifiers (style :fg :green) :bold)
              (compose-style (style :fg :red) :fg :green :bold))))

(test compose-style-accepts-styles
  (let ((base (style :fg :red :add-modifier :italic)))
    (is (equalp (style :fg :red :bg :white :add-modifier :italic) (compose-style base :on :white)))))

(test compose-style-errors
  (signals error (compose-style :fg))
  (signals error (compose-style :not)))

(test with-styles-builds-on-earlier-bindings
  (with-styles ((title :yellow :bold)
                (alert title :on :red))
    (is (equalp (style :fg :yellow :add-modifier :bold) title))
    (is (equalp (style :fg :yellow :bg :red :add-modifier :bold) alert))))

(test with-styles-evaluates-expressions
  (let ((color :magenta))
    (with-styles ((s :fg color))
      (is (equalp (style :fg :magenta) s)))))

(define-style *test-heading* "A heading." :cyan :underlined)

(test define-style-is-redefinable
  (is (equalp (style :fg :cyan :add-modifier :underlined) *test-heading*))
  (is (equal "A heading." (documentation '*test-heading* 'variable)))
  (eval '(define-style *test-heading* :red))
  (is (equalp (style :fg :red) *test-heading*)))

(test styled-makes-a-span
  (is (span= (span "ok" (style :fg :green :add-modifier :bold)) (styled "ok" :green :bold)))
  (is (span= (span "plain") (styled "plain"))))
