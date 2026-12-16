;;;; src/style.lisp
;;;;
;;;; Colors, modifiers and styles.
;;;; Port of ratatui-core/src/style.rs, style/color.rs and style/palette/*.rs.
;;;;
;;;; A color is one of:
;;;;   - a keyword naming a terminal color: :RESET, :BLACK, :RED, :GREEN, :YELLOW, :BLUE,
;;;;     :MAGENTA, :CYAN, :GRAY, :DARK-GRAY, :LIGHT-RED, :LIGHT-GREEN, :LIGHT-YELLOW,
;;;;     :LIGHT-BLUE, :LIGHT-MAGENTA, :LIGHT-CYAN, :WHITE;
;;;;   - an RGB color, made with (RGB r g b);
;;;;   - an entry of the 256-color palette, made with (INDEXED i).
;;;;
;;;; A modifier set is an integer bit mask, built with (MODIFIER :BOLD :ITALIC ...).

(in-package #:tuilisp)

;;; Colors

(defparameter *named-colors*
  '(:reset :black :red :green :yellow :blue :magenta :cyan :gray :dark-gray
    :light-red :light-green :light-yellow :light-blue :light-magenta :light-cyan :white)
  "The named terminal colors, in Ratatui's order.")

(deftype u8 () '(unsigned-byte 8))

(defstruct (rgb (:constructor rgb (r g b))
                (:copier nil)
                (:predicate rgb-p))
  "A 24-bit RGB color."
  (r 0 :type u8 :read-only t)
  (g 0 :type u8 :read-only t)
  (b 0 :type u8 :read-only t))

(defstruct (indexed (:constructor indexed (index))
                    (:copier nil)
                    (:predicate indexed-p))
  "An entry of the terminal's 256-color palette."
  (index 0 :type u8 :read-only t))

(defun named-color-p (object)
  (and (keywordp object) (member object *named-colors*) t))

(defun color-p (object)
  "True if OBJECT is a color."
  (or (named-color-p object) (rgb-p object) (indexed-p object)))

(deftype color ()
  "A color: a named color (a keyword), an RGB or an INDEXED."
  '(satisfies color-p))

(defun color-from-u32 (u)
  "The RGB color #xRRGGBB."
  (rgb (ldb (byte 8 16) u) (ldb (byte 8 8) u) (ldb (byte 8 0) u)))

(defun named-color-string (keyword)
  "Ratatui's display name for a named color: :DARK-GRAY -> \"DarkGray\"."
  (remove #\- (string-capitalize (symbol-name keyword))))

(defun color-string (color)
  "The color as Ratatui displays it: \"Red\", \"DarkGray\", \"#FF0000\" or \"10\"."
  (etypecase color
    (keyword (named-color-string color))
    (rgb (format nil "#~2,'0X~2,'0X~2,'0X" (rgb-r color) (rgb-g color) (rgb-b color)))
    (indexed (format nil "~D" (indexed-index color)))))

(defun color-form (color)
  "A Lisp form that evaluates to COLOR."
  (etypecase color
    (keyword color)
    (rgb `(rgb ,(rgb-r color) ,(rgb-g color) ,(rgb-b color)))
    (indexed `(indexed ,(indexed-index color)))))

(defmethod print-object ((color rgb) stream)
  (if *print-escape*
      (with-debug-output (color stream)
        (write-string (color-string color) stream))
      (write-string (color-string color) stream)))

(defmethod print-object ((color indexed) stream)
  (if *print-escape*
      (with-debug-output (color stream)
        (write-string (color-string color) stream))
      (write-string (color-string color) stream)))

(defun replace-all (string old new)
  (with-output-to-string (out)
    (loop with start = 0
          for hit = (search old string :start2 start)
          do (write-string string out :start start :end (or hit (length string)))
          while hit
          do (write-string new out)
             (setf start (+ hit (length old))))))

(defun parse-u8 (string)
  "Parse a decimal u8 as Rust's str::parse::<u8> does, or return NIL."
  (let ((digits (if (and (plusp (length string)) (char= (char string 0) #\+))
                    (subseq string 1)
                    string)))
    (when (and (plusp (length digits)) (every (lambda (c) (digit-char-p c 10)) digits))
      (let ((value (parse-integer digits)))
        (when (<= value 255) value)))))

(defun parse-hex-color (string)
  "Parse \"#RRGGBB\" into an RGB color, or return NIL."
  (when (and (= (length string) 7)
             (char= (char string 0) #\#)
             (every (lambda (c) (digit-char-p c 16)) (subseq string 1)))
    (rgb (parse-integer string :start 1 :end 3 :radix 16)
         (parse-integer string :start 3 :end 5 :radix 16)
         (parse-integer string :start 5 :end 7 :radix 16))))

(defun parse-color (string)
  "Parse STRING into a color, or return NIL if it is not one.
Accepts color names in many spellings (\"dark gray\", \"bright-black\", \"grey\"...), a
palette index (\"10\") or an RGB color (\"#FF8800\"), like Ratatui's Color::from_str."
  (let* ((normalized (string-downcase string))
         (normalized (remove-if (lambda (c) (member c '(#\Space #\- #\_))) normalized)))
    (loop for (old new) in '(("bright" "light") ("grey" "gray") ("silver" "gray")
                             ("lightblack" "darkgray") ("lightwhite" "white")
                             ("lightgray" "white"))
          do (setf normalized (replace-all normalized old new)))
    (or (find normalized *named-colors*
              :key (lambda (k) (string-downcase (named-color-string k)))
              :test #'string=)
        (let ((index (parse-u8 string)))
          (and index (indexed index)))
        (parse-hex-color string))))

(define-condition color-parse-error (error)
  ((input :initarg :input :reader color-parse-error-input))
  (:report (lambda (condition stream)
             (format stream "Failed to parse ~S as a color."
                     (color-parse-error-input condition))))
  (:documentation "Signalled when a string is not a color name, an index or a hexadecimal color. The string is
  COLOR-PARSE-ERROR-INPUT."))

(defun ensure-color (designator)
  "Turn a color designator into a color: a color, a string accepted by PARSE-COLOR,
a list (r g b) or (r g b a), or a vector of 3 or 4 bytes (the alpha is ignored)."
  (cond ((color-p designator) designator)
        ((stringp designator)
         (or (parse-color designator)
             (error 'color-parse-error :input designator)))
        ((and (typep designator 'sequence)
              (member (length designator) '(3 4))
              (every (lambda (c) (typep c 'u8)) designator))
         (rgb (elt designator 0) (elt designator 1) (elt designator 2)))
        (t (error 'type-error :datum designator :expected-type 'color))))

;;; Modifiers

(defparameter *modifier-bits*
  '((:bold . #b000000001)
    (:dim . #b000000010)
    (:italic . #b000000100)
    (:underlined . #b000001000)
    (:slow-blink . #b000010000)
    (:rapid-blink . #b000100000)
    (:reversed . #b001000000)
    (:hidden . #b010000000)
    (:crossed-out . #b100000000))
  "Modifier names and their bits, as in Ratatui's Modifier.")

(defconstant +all-modifiers+ #b111111111
  "The bit mask with the bits of every style modifier set.")

(defun modifier-bit (name)
  (or (cdr (assoc name *modifier-bits*))
      (error "Unknown modifier ~S. Known modifiers: ~{~S~^ ~}."
             name (mapcar #'car *modifier-bits*))))

(defun ensure-modifier (designator)
  "Turn a modifier designator into a bit mask: an integer, a modifier keyword or a list of them."
  (etypecase designator
    (integer designator)
    (keyword (modifier-bit designator))
    (list (reduce #'logior designator :key #'ensure-modifier :initial-value 0))))

(defun modifier-designator-p (object)
  "True if OBJECT is a modifier keyword or a non-empty list of them."
  (flet ((name-p (x) (and (keywordp x) (assoc x *modifier-bits*) t)))
    (or (name-p object)
        (and (consp object) (every #'name-p object)))))

(defun modifier (&rest designators)
  "The modifier set containing every modifier in DESIGNATORS: (MODIFIER :BOLD :ITALIC)."
  (ensure-modifier designators))

(defun modifier-names (modifier)
  "List of the modifier keywords set in the bit mask MODIFIER."
  (loop for (name . bit) in *modifier-bits*
        when (logtest bit modifier) collect name))

(defun modifier-string (modifier)
  "The modifier set as Ratatui prints it: \"NONE\" or \"BOLD | DIM\"."
  (if (zerop modifier)
      "NONE"
      (format nil "~{~A~^ | ~}"
              (mapcar (lambda (name) (substitute #\_ #\- (symbol-name name)))
                      (modifier-names modifier)))))

;;; Style

(defstruct (style (:constructor %style (fg bg underline-color add-modifier sub-modifier))
                  (:copier nil)
                  (:predicate style-p))
  "Foreground, background and underline colors (NIL means unchanged) and the modifiers to add
and to remove. A style is applied on top of what is already there: see PATCH-STYLE."
  (fg nil :type (or null color) :read-only t)
  (bg nil :type (or null color) :read-only t)
  (underline-color nil :type (or null color) :read-only t)
  (add-modifier 0 :type (unsigned-byte 16) :read-only t)
  (sub-modifier 0 :type (unsigned-byte 16) :read-only t))

(defun style (&key fg bg underline-color add-modifier sub-modifier)
  "Make a style. Colors are color designators (see ENSURE-COLOR); modifiers are modifier
designators (see ENSURE-MODIFIER). Modifiers in both lists end up removed."
  (let ((add (if add-modifier (ensure-modifier add-modifier) 0))
        (sub (if sub-modifier (ensure-modifier sub-modifier) 0)))
    (%style (and fg (ensure-color fg))
            (and bg (ensure-color bg))
            (and underline-color (ensure-color underline-color))
            (logandc2 add sub)
            sub)))

(defun style-reset ()
  "A style that resets every color and removes every modifier."
  (%style :reset :reset :reset 0 +all-modifiers+))

(defun modifier-form (modifier)
  "A Lisp form that evaluates to a designator of MODIFIER: :BOLD or '(:BOLD :ITALIC)."
  (let ((names (modifier-names modifier)))
    (if (rest names) `(quote ,names) (first names))))

(defun style-form (style)
  "A Lisp form that evaluates to STYLE."
  (let ((form (list 'style)))
    (flet ((add (key value) (setf form (append form (list key value)))))
      (when (style-fg style) (add :fg (color-form (style-fg style))))
      (when (style-bg style) (add :bg (color-form (style-bg style))))
      (when (style-underline-color style)
        (add :underline-color (color-form (style-underline-color style))))
      (unless (zerop (style-add-modifier style))
        (add :add-modifier (modifier-form (style-add-modifier style))))
      (unless (zerop (style-sub-modifier style))
        (add :sub-modifier (modifier-form (style-sub-modifier style)))))
    form))

(defmethod print-object ((style style) stream)
  (if *print-escape*
      (with-debug-output (style stream)
        (format stream "~{~S~^ ~}" (rest (style-form style))))
      (format stream "~S" (style-form style))))

(defun ensure-style (designator)
  "Turn a style designator into a style:
NIL (the empty style), a style, a color designator (the foreground), a modifier keyword
or a list of them (added), or a property list of arguments for STYLE, such as (:FG :RED :ADD-MODIFIER :BOLD)."
  (cond ((null designator) (style))
        ((style-p designator) designator)
        ((modifier-designator-p designator)
         (style :add-modifier designator))
        ((and (consp designator) (keywordp (first designator)))
         (apply #'style designator))
        (t (style :fg designator))))

(defun style-has-modifier-p (style modifier)
  "True if STYLE adds every modifier in MODIFIER and removes none of them."
  (let ((bits (ensure-modifier modifier)))
    (and (= bits (logand bits (style-add-modifier style)))
         (/= bits (logand bits (style-sub-modifier style))))))

(defun style-with (style &key (fg nil fg-p) (bg nil bg-p)
                              (underline-color nil underline-color-p))
  "STYLE with some of its colors replaced."
  (%style (if fg-p (and fg (ensure-color fg)) (style-fg style))
          (if bg-p (and bg (ensure-color bg)) (style-bg style))
          (if underline-color-p
              (and underline-color (ensure-color underline-color))
              (style-underline-color style))
          (style-add-modifier style)
          (style-sub-modifier style)))

(defun style-add-modifiers (style modifier)
  "STYLE with the modifiers in MODIFIER added (and no longer removed)."
  (let ((bits (ensure-modifier modifier)))
    (%style (style-fg style) (style-bg style) (style-underline-color style)
            (logior (style-add-modifier style) bits)
            (logandc2 (style-sub-modifier style) bits))))

(defun style-remove-modifiers (style modifier)
  "STYLE with the modifiers in MODIFIER removed (and no longer added)."
  (let ((bits (ensure-modifier modifier)))
    (%style (style-fg style) (style-bg style) (style-underline-color style)
            (logandc2 (style-add-modifier style) bits)
            (logior (style-sub-modifier style) bits))))

(defgeneric patch-style (object other)
  (:documentation "Apply OTHER (a style designator) on top of the style of OBJECT: colors set
in OTHER win, and its modifiers are added or removed. For a style, Ratatui's Style::patch and
the result is a style; spans, lines and texts have methods that return a copy of themselves
with the patched style (Ratatui's Span::patch_style and friends)."))

(defmethod patch-style ((style style) other)
  (let ((other (ensure-style other)))
    (%style (or (style-fg other) (style-fg style))
            (or (style-bg other) (style-bg style))
            (or (style-underline-color other) (style-underline-color style))
            (logior (logandc2 (style-add-modifier style) (style-sub-modifier other))
                    (style-add-modifier other))
            (logior (logandc2 (style-sub-modifier style) (style-add-modifier other))
                    (style-sub-modifier other)))))

;;; Palettes

(defun palette-color (palettes name shade)
  (let ((entry (rest (assoc name palettes))))
    (unless entry
      (error "Unknown palette ~S. Known palettes: ~{~S~^ ~}." name (mapcar #'first palettes)))
    (let ((rgb (getf entry shade)))
      (unless rgb
        (error "Palette ~S has no shade ~S. Shades: ~{~S~^ ~}."
               name shade (loop for key in entry by #'cddr collect key)))
      (apply #'rgb rgb))))

(defun tailwind (name &optional (shade 500))
  "A color from the Tailwind palettes: (TAILWIND :SLATE 500).
Shades are 50, 100, 200 ... 900 and 950. :BLACK and :WHITE take no shade."
  (case name
    (:black (rgb 0 0 0))
    (:white (rgb 255 255 255))
    (t (palette-color *tailwind-palettes* name shade))))

(defun material (name &optional (shade 500))
  "A color from the Material Design palettes: (MATERIAL :RED 500) or (MATERIAL :RED :A200).
Shades are 50, 100, 200 ... 900, plus the accents :A100, :A200, :A400 and :A700 for the
palettes that have them. :BLACK and :WHITE take no shade."
  (case name
    (:black (rgb 0 0 0))
    (:white (rgb 255 255 255))
    (t (palette-color *material-palettes* name shade))))
