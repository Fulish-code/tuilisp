;;;; src/key-hints.lisp
;;;;
;;;; The line at the bottom of an application that says which keys do what.

(in-package #:tuilisp)

(define-widget key-hints
    ((hints '() :doc "A list of (KEY DESCRIPTION), both strings, the most useful first.")
     (key-style (style :add-modifier :bold) :doc "The style of the keys.")
     (style (style :fg :dark-gray) :doc "The style of the descriptions.")
     (separator "  " :doc "What separates two hints."))
  (:documentation "Keys and what they do, on one line. A hint that does not fit whole is left out,
with those after it.")
  (:render (area buffer)
    (unless (rect-empty-p area)
      (let ((x (rect-x area))
            (end (+ (rect-x area) (rect-width area)))
            (y (rect-y area)))
        (loop for (key description) in hints
              for gap = "" then separator
              for width = (+ (string-width gap) (string-width key) 1 (string-width description))
              while (<= (+ x width) end)
              do (incf x (string-width gap))
                 (buffer-set-stringn buffer x y key (- end x) key-style)
                 (incf x (1+ (string-width key)))
                 (buffer-set-stringn buffer x y description (- end x) style)
                 (incf x (string-width description)))))))

(setf (documentation 'key-hints-hints 'function) "The (KEY DESCRIPTION) pairs of a KEY-HINTS."
      (documentation 'key-hints-key-style 'function) "The style of the keys of a KEY-HINTS."
      (documentation 'key-hints-style 'function) "The style of the descriptions of a KEY-HINTS."
      (documentation 'key-hints-separator 'function) "What separates the hints of a KEY-HINTS.")
