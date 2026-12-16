;;;; src/borders.lisp
;;;;
;;;; Which sides of a block have a border, and the types of border.
;;;; Port of ratatui-widgets/src/borders.rs.
;;;;
;;;; A set of borders is a bit mask, like a modifier: (BORDERS :TOP :LEFT), +BORDERS-ALL+. Wherever a
;;;; set of borders is expected, a keyword (:TOP, :RIGHT, :BOTTOM, :LEFT, :ALL or :NONE), or a
;;;; list of them, works too (see ENSURE-BORDERS).

(in-package #:tuilisp)

(deftype borders ()
  "A set of borders: an integer with the bits of +BORDERS-TOP+, +BORDERS-RIGHT+,
+BORDERS-BOTTOM+ and +BORDERS-LEFT+."
  '(unsigned-byte 4))

(defconstant +borders-none+ #b0000
  "The set of borders with no side.")
(defconstant +borders-top+ #b0001
  "The set of borders with the top side only; combine sets with LOGIOR.")
(defconstant +borders-right+ #b0010
  "The set of borders with the right side only; combine sets with LOGIOR.")
(defconstant +borders-bottom+ #b0100
  "The set of borders with the bottom side only; combine sets with LOGIOR.")
(defconstant +borders-left+ #b1000
  "The set of borders with the left side only; combine sets with LOGIOR.")
(defconstant +borders-all+ #b1111
  "The set of borders with all four sides.")

(defun ensure-borders (designator)
  "The set of borders for DESIGNATOR: a set of borders, one of the keywords :TOP, :RIGHT,
:BOTTOM, :LEFT, :ALL or :NONE, or a list of them (NIL is no borders)."
  (etypecase designator
    (borders designator)
    (null +borders-none+)
    (keyword (ecase designator
               (:none +borders-none+)
               (:top +borders-top+)
               (:right +borders-right+)
               (:bottom +borders-bottom+)
               (:left +borders-left+)
               (:all +borders-all+)))
    (list (reduce #'logior designator :key #'ensure-borders :initial-value 0))))

(defun borders (&rest designators)
  "The set of borders made of the keywords in DESIGNATORS: (BORDERS :TOP :BOTTOM).
(BORDERS) is no borders. Ratatui's Borders::TOP | Borders::BOTTOM and the border! macro."
  (ensure-borders designators))

(defun borders-contains-p (borders other)
  "True if the set BORDERS has all the sides of the set OTHER."
  (= (logand (ensure-borders borders) (ensure-borders other)) (ensure-borders other)))

(defun borders-intersects-p (borders other)
  "True if the sets BORDERS and OTHER have a side in common."
  (not (zerop (logand (ensure-borders borders) (ensure-borders other)))))

(defun borders-string (borders)
  "The names of the sides in BORDERS as Ratatui's Debug shows them: \"NONE\", \"ALL\" or the
sides joined with \" | \", as in \"TOP | BOTTOM\"."
  (let ((borders (ensure-borders borders)))
    (cond ((= borders +borders-none+) "NONE")
          ((= borders +borders-all+) "ALL")
          (t (format nil "~{~A~^ | ~}"
                     (loop for (name . bit) in `(("TOP" . ,+borders-top+)
                                                 ("RIGHT" . ,+borders-right+)
                                                 ("BOTTOM" . ,+borders-bottom+)
                                                 ("LEFT" . ,+borders-left+))
                           when (logtest borders bit) collect name))))))

;;; Border types

(deftype border-type ()
  "The look of the border of a block: one of :PLAIN, :ROUNDED, :DOUBLE, :THICK,
:LIGHT-DOUBLE-DASHED, :HEAVY-DOUBLE-DASHED, :LIGHT-TRIPLE-DASHED, :HEAVY-TRIPLE-DASHED,
:LIGHT-QUADRUPLE-DASHED, :HEAVY-QUADRUPLE-DASHED, :QUADRANT-INSIDE or :QUADRANT-OUTSIDE."
  '(member :plain :rounded :double :thick :light-double-dashed :heavy-double-dashed
    :light-triple-dashed :heavy-triple-dashed :light-quadruple-dashed :heavy-quadruple-dashed
    :quadrant-inside :quadrant-outside))

(defun border-type-set (border-type)
  "The border set that draws BORDER-TYPE. Ratatui's BorderType::to_border_set."
  (ecase border-type
    (:plain +border-plain+)
    (:rounded +border-rounded+)
    (:double +border-double+)
    (:thick +border-thick+)
    (:light-double-dashed +border-light-double-dashed+)
    (:heavy-double-dashed +border-heavy-double-dashed+)
    (:light-triple-dashed +border-light-triple-dashed+)
    (:heavy-triple-dashed +border-heavy-triple-dashed+)
    (:light-quadruple-dashed +border-light-quadruple-dashed+)
    (:heavy-quadruple-dashed +border-heavy-quadruple-dashed+)
    (:quadrant-inside +border-quadrant-inside+)
    (:quadrant-outside +border-quadrant-outside+)))

(defparameter *border-type-names*
  '((:plain . "Plain") (:rounded . "Rounded") (:double . "Double") (:thick . "Thick")
    (:light-double-dashed . "LightDoubleDashed") (:heavy-double-dashed . "HeavyDoubleDashed")
    (:light-triple-dashed . "LightTripleDashed") (:heavy-triple-dashed . "HeavyTripleDashed")
    (:light-quadruple-dashed . "LightQuadrupleDashed")
    (:heavy-quadruple-dashed . "HeavyQuadrupleDashed")
    (:quadrant-inside . "QuadrantInside") (:quadrant-outside . "QuadrantOutside"))
  "The names of the border types as Rust's strum prints and parses them.")

(defun border-type-string (border-type)
  "The name of BORDER-TYPE as Ratatui's Display shows it: \"Plain\", \"LightDoubleDashed\"..."
  (check-type border-type border-type)
  (cdr (assoc border-type *border-type-names*)))

(defun parse-border-type (string)
  "The border type named STRING (as BORDER-TYPE-STRING prints it), or NIL if there is none."
  (car (rassoc string *border-type-names* :test #'string=)))
