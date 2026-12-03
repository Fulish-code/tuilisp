;;;; src/stylize.lisp
;;;;
;;;; The styling protocol and its shorthand functions.
;;;; Port of ratatui-core/src/style/stylize.rs (the Styled and Stylize traits).
;;;;
;;;; Anything with a style takes part by having methods on STYLE-OF and RESTYLE. Then every
;;;; shorthand works on it, and returns a new object instead of changing the old one:
;;;;
;;;;   (bold (fg (style) :red))            ; a style
;;;;   (on-blue (red (style)))             ; the same with color shorthands
;;;;
;;;; Strings, numbers and characters turn into spans when styled (see text.lisp).

(in-package #:tuilisp)

(defgeneric style-of (object)
  (:documentation "The style of OBJECT. Ratatui's Styled::style."))

(defgeneric restyle (object style)
  (:documentation "A copy of OBJECT with STYLE (a style designator) as its style.
For plain values such as strings, the result is a new styled object.
Ratatui's Styled::set_style."))

(defmethod style-of ((object style)) object)

(defmethod restyle ((object style) style)
  (ensure-style style))

(defun fg (object color)
  "OBJECT with COLOR (a color designator) as its foreground color."
  (restyle object (style-with (style-of object) :fg color)))

(defun bg (object color)
  "OBJECT with COLOR (a color designator) as its background color."
  (restyle object (style-with (style-of object) :bg color)))

(defun underline-color (object color)
  "OBJECT with COLOR (a color designator) as its underline color."
  (restyle object (style-with (style-of object) :underline-color color)))

(defun add-modifier (object &rest modifiers)
  "OBJECT with MODIFIERS added: (ADD-MODIFIER x :BOLD :ITALIC)."
  (restyle object (style-add-modifiers (style-of object) modifiers)))

(defun remove-modifier (object &rest modifiers)
  "OBJECT with MODIFIERS removed: (REMOVE-MODIFIER x :BOLD :ITALIC)."
  (restyle object (style-remove-modifiers (style-of object) modifiers)))

(defun reset-style (object)
  "OBJECT with a style that resets every color and modifier."
  (restyle object (style-reset)))

(defmacro define-color-shorthands (&rest colors)
  `(progn
     ,@(loop for color in colors
             for name = (symbol-name color)
             for fg-name = (intern name '#:tuilisp)
             for bg-name = (intern (concatenate 'string "ON-" name) '#:tuilisp)
             collect `(defun ,fg-name (object)
                        ,(format nil "OBJECT with ~(~A~) as its foreground color." name)
                        (fg object ,color))
             collect `(defun ,bg-name (object)
                        ,(format nil "OBJECT with ~(~A~) as its background color." name)
                        (bg object ,color)))))

(define-color-shorthands
  :black :red :green :yellow :blue :magenta :cyan :gray :dark-gray
  :light-red :light-green :light-yellow :light-blue :light-magenta :light-cyan :white)

(defmacro define-modifier-shorthands (&rest modifiers)
  `(progn
     ,@(loop for modifier in modifiers
             for name = (symbol-name modifier)
             for add-name = (intern name '#:tuilisp)
             for remove-name = (intern (concatenate 'string "NOT-" name) '#:tuilisp)
             collect `(defun ,add-name (object)
                        ,(format nil "OBJECT with the ~(~A~) modifier added." name)
                        (add-modifier object ,modifier))
             collect `(defun ,remove-name (object)
                        ,(format nil "OBJECT with the ~(~A~) modifier removed." name)
                        (remove-modifier object ,modifier)))))

(define-modifier-shorthands
  :bold :dim :italic :underlined :slow-blink :rapid-blink :reversed :hidden :crossed-out)
