;;;; tests/style.lisp
;;;;
;;;; Ported from ratatui-core/src/style.rs and style/stylize.rs. The stylize tests on strings
;;;; and numbers (which produce spans) wait for phase 2; serde is not ported.

(in-package #:tuilisp/tests)

(def-suite style :in tuilisp)
(in-suite style)

(defparameter *modifier-names*
  '(:bold :dim :italic :underlined :slow-blink :rapid-blink :reversed :hidden :crossed-out))

(test style-form
  ;; Ratatui tests the Debug output; the Lisp equivalent is the form that rebuilds the style
  (do-cases ((s expected)
             ((style) '(style))
             ((red (style)) '(style :fg :red))
             ((on-blue (style)) '(style :bg :blue))
             ((bold (style)) '(style :add-modifier :bold))
             ((not-italic (style)) '(style :sub-modifier :italic))
             ((not-hidden (not-dim (italic (bold (on-blue (red (style)))))))
              '(style :fg :red :bg :blue :add-modifier '(:bold :italic)
                      :sub-modifier '(:dim :hidden)))
             ((fg (style) (indexed 10)) '(style :fg (indexed 10)))
             ((bg (style) (rgb 255 0 0)) '(style :bg (rgb 255 0 0)))
             ((underline-color (style) :red) '(style :underline-color :red)))
    (is (equal expected (style-form s)))
    (is (equalp s (eval (style-form s))))))

(test style-printing
  (is (string= "#<STYLE :FG :RED :ADD-MODIFIER '(:BOLD :ITALIC)>"
               (prin1-to-string (italic (bold (red (style))))))))

(test combined-patch-gives-same-result-as-individual-patch
  (let ((styles (list (style)
                      (style :fg :yellow)
                      (style :bg :yellow)
                      (style :add-modifier :bold)
                      (style :sub-modifier :bold)
                      (style :add-modifier :italic)
                      (style :sub-modifier :italic)
                      (style :add-modifier '(:italic :bold))
                      (style :sub-modifier '(:italic :bold)))))
    (dolist (a styles)
      (dolist (b styles)
        (dolist (c styles)
          (dolist (d styles)
            (is (equalp (patch-style (patch-style (patch-style (patch-style (style) a) b) c) d)
                        (patch-style (style)
                                     (patch-style a (patch-style b (patch-style c d))))))))))))

(test combine-individual-modifiers
  ;; Ratatui runs this on a buffer cell; patching a reset style is what the cell does
  (dolist (m *modifier-names*)
    (let ((s (patch-style (style-reset) (style :add-modifier m))))
      (is (logtest (modifier m) (style-add-modifier s)))
      (is (not (logtest (modifier m) (style-sub-modifier s)))))))

(test modifier-string
  (do-cases ((m expected)
             (0 "NONE")
             ((modifier :bold) "BOLD")
             ((modifier :dim) "DIM")
             ((modifier :italic) "ITALIC")
             ((modifier :underlined) "UNDERLINED")
             ((modifier :slow-blink) "SLOW_BLINK")
             ((modifier :rapid-blink) "RAPID_BLINK")
             ((modifier :reversed) "REVERSED")
             ((modifier :hidden) "HIDDEN")
             ((modifier :crossed-out) "CROSSED_OUT")
             ((modifier :bold :dim) "BOLD | DIM")
             (+all-modifiers+
              "BOLD | DIM | ITALIC | UNDERLINED | SLOW_BLINK | RAPID_BLINK | REVERSED | HIDDEN | CROSSED_OUT"))
    (is (string= expected (modifier-string m)))))

(test modifier-designators
  (is (= (modifier :bold :italic) (ensure-modifier '(:bold :italic))))
  (is (= (modifier :bold) (ensure-modifier :bold)))
  (is (= +all-modifiers+ (apply #'modifier *modifier-names*)))
  (is (equal *modifier-names* (modifier-names +all-modifiers+)))
  (signals error (modifier :not-a-modifier)))

(test style-all-ways-agree
  (let ((all (style :fg :red :bg :black :add-modifier :bold :sub-modifier :italic)))
    (is (equalp all (remove-modifier (add-modifier (bg (fg (style) :red) :black) :bold)
                                     :italic)))
    (is (equalp all (not-italic (bold (on-black (red (style)))))))))

(test has-modifier-checks
  ;; basic presence
  (let ((s (style :add-modifier '(:bold :italic))))
    (is (style-has-modifier-p s :bold))
    (is (style-has-modifier-p s :italic))
    (is (not (style-has-modifier-p s :underlined))))
  ;; removal prevents the modifier from being reported as present
  (let ((s (remove-modifier (style :add-modifier '(:bold :italic)) :italic)))
    (is (style-has-modifier-p s :bold))
    (is (not (style-has-modifier-p s :italic))))
  ;; patching with a style that removes a modifier clears it
  (let ((s (patch-style (style :add-modifier '(:bold :italic)) (style :sub-modifier :italic))))
    (is (style-has-modifier-p s :bold))
    (is (not (style-has-modifier-p s :italic)))))

(test fg-can-be-stylized
  (do-cases ((f expected)
             (#'black :black) (#'red :red) (#'green :green) (#'yellow :yellow)
             (#'blue :blue) (#'magenta :magenta) (#'cyan :cyan) (#'white :white)
             (#'gray :gray) (#'dark-gray :dark-gray) (#'light-red :light-red)
             (#'light-green :light-green) (#'light-yellow :light-yellow)
             (#'light-blue :light-blue) (#'light-magenta :light-magenta)
             (#'light-cyan :light-cyan))
    (is (equalp (style :fg expected) (funcall f (style))))))

(test bg-can-be-stylized
  (do-cases ((f expected)
             (#'on-black :black) (#'on-red :red) (#'on-green :green) (#'on-yellow :yellow)
             (#'on-blue :blue) (#'on-magenta :magenta) (#'on-cyan :cyan) (#'on-white :white)
             (#'on-gray :gray) (#'on-dark-gray :dark-gray) (#'on-light-red :light-red)
             (#'on-light-green :light-green) (#'on-light-yellow :light-yellow)
             (#'on-light-blue :light-blue) (#'on-light-magenta :light-magenta)
             (#'on-light-cyan :light-cyan))
    (is (equalp (style :bg expected) (funcall f (style))))))

(test add-modifier-can-be-stylized
  (do-cases ((f expected)
             (#'bold :bold) (#'dim :dim) (#'italic :italic) (#'underlined :underlined)
             (#'slow-blink :slow-blink) (#'rapid-blink :rapid-blink) (#'reversed :reversed)
             (#'hidden :hidden) (#'crossed-out :crossed-out))
    (is (equalp (style :add-modifier expected) (funcall f (style))))))

(test remove-modifier-can-be-stylized
  (do-cases ((f expected)
             (#'not-bold :bold) (#'not-dim :dim) (#'not-italic :italic)
             (#'not-underlined :underlined) (#'not-slow-blink :slow-blink)
             (#'not-rapid-blink :rapid-blink) (#'not-reversed :reversed)
             (#'not-hidden :hidden) (#'not-crossed-out :crossed-out))
    (is (equalp (style :sub-modifier expected) (funcall f (style))))))

(test style-designators
  ;; Ratatui's From<Color>, From<(Color, Color)>, From<Modifier>... for Style
  (is (equalp (style :fg :red) (ensure-style :red)))
  (is (equalp (style :fg (rgb 1 2 3)) (ensure-style '(1 2 3))))
  (is (equalp (style :add-modifier :bold) (ensure-style :bold)))
  (is (equalp (style :add-modifier '(:bold :italic)) (ensure-style '(:bold :italic))))
  (is (equalp (add-modifier (add-modifier (style) :bold) :italic)
              (ensure-style '(:add-modifier (:bold :italic)))))
  (is (equalp (remove-modifier (add-modifier (style) :bold :italic) :dim)
              (ensure-style '(:add-modifier (:bold :italic) :sub-modifier :dim))))
  (is (equalp (bg (fg (style) :red) :blue) (ensure-style '(:fg :red :bg :blue))))
  (is (equalp (style) (ensure-style nil))))

(test reset
  (is (equalp (style-reset)
              (reset-style (underlined (bold (light-red (on-cyan (style)))))))))

(test repeated-attributes
  ;; the last one set wins
  (is (equalp (style :bg :cyan) (on-cyan (on-red (style)))))
  (is (equalp (style :fg :cyan) (cyan (red (style))))))

(test all-chained
  (is (equalp (style :bg :black :fg :black
                     :add-modifier '(:underlined :bold :dim :slow-blink :reversed :crossed-out))
              (reversed (crossed-out (slow-blink (dim (underlined (bold (black (on-black (style))))))))))))
