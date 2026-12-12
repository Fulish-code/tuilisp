;;;; tests/borders.lisp
;;;;
;;;; Ported from ratatui-widgets/src/borders.rs and block/padding.rs, and the tests of
;;;; BorderType's strings from block.rs. Rust's `Borders::from_bits`, `can_be_const` and
;;;; `border_type_can_be_const` have no counterpart here.

(in-package #:tuilisp/tests)

(def-suite borders :in tuilisp)
(in-suite borders)

;;; Borders

(test borders-debug
  (is (string= "NONE" (borders-string (borders))))
  (is (string= "NONE" (borders-string +borders-none+)))
  (is (string= "TOP" (borders-string +borders-top+)))
  (is (string= "BOTTOM" (borders-string +borders-bottom+)))
  (is (string= "LEFT" (borders-string +borders-left+)))
  (is (string= "RIGHT" (borders-string +borders-right+)))
  (is (string= "ALL" (borders-string +borders-all+)))
  (is (string= "ALL" (borders-string (borders :top :right :bottom :left))))
  (is (string= "TOP | BOTTOM" (borders-string (logior +borders-top+ +borders-bottom+))))
  (is (string= "TOP | RIGHT | LEFT" (borders-string (borders :left :right :top)))))

(test borders-can-be-built-from-keywords
  (is (= +borders-none+ (borders)))
  (is (= +borders-top+ (borders :top)))
  (is (= (logior +borders-top+ +borders-bottom+) (borders :top :bottom)))
  (is (= (logior +borders-top+ +borders-left+ +borders-bottom+) (borders :top :left :bottom))))

(test border-empty
  (is (= +borders-none+ (borders)))
  (is (= +borders-none+ (ensure-borders nil)))
  (is (= +borders-none+ (ensure-borders :none))))

(test border-all
  (is (= +borders-all+ (ensure-borders :all)))
  (is (= +borders-all+ (borders :top :bottom :left :right))))

(test border-left-right
  (is (= (logior +borders-left+ +borders-right+) (borders :right :left)))
  (is (= #b1010 (borders :left :right))))

(test borders-designators
  (is (= +borders-top+ (ensure-borders +borders-top+)))
  (is (= (borders :top :left) (ensure-borders '(:top :left))))
  (signals error (ensure-borders :middle))
  (signals error (ensure-borders 16)))

(test borders-contains-and-intersects
  (is (borders-contains-p :all :top))
  (is (borders-contains-p '(:top :left) '(:left)))
  (is (not (borders-contains-p :top '(:top :left))))
  (is (borders-contains-p :top :none))
  (is (borders-intersects-p '(:top :left) '(:left :right)))
  (is (not (borders-intersects-p :top :bottom)))
  (is (not (borders-intersects-p :none :all))))

;;; Border types

(test border-type-to-string
  (is (string= "Plain" (border-type-string :plain)))
  (is (string= "Rounded" (border-type-string :rounded)))
  (is (string= "Double" (border-type-string :double)))
  (is (string= "Thick" (border-type-string :thick)))
  (is (string= "LightDoubleDashed" (border-type-string :light-double-dashed)))
  (is (string= "HeavyDoubleDashed" (border-type-string :heavy-double-dashed)))
  (is (string= "LightTripleDashed" (border-type-string :light-triple-dashed)))
  (is (string= "HeavyTripleDashed" (border-type-string :heavy-triple-dashed)))
  (is (string= "LightQuadrupleDashed" (border-type-string :light-quadruple-dashed)))
  (is (string= "HeavyQuadrupleDashed" (border-type-string :heavy-quadruple-dashed)))
  (is (string= "QuadrantInside" (border-type-string :quadrant-inside)))
  (is (string= "QuadrantOutside" (border-type-string :quadrant-outside))))

(test border-type-from-str
  (is (eq :plain (parse-border-type "Plain")))
  (is (eq :rounded (parse-border-type "Rounded")))
  (is (eq :double (parse-border-type "Double")))
  (is (eq :thick (parse-border-type "Thick")))
  (is (eq :light-double-dashed (parse-border-type "LightDoubleDashed")))
  (is (eq :heavy-double-dashed (parse-border-type "HeavyDoubleDashed")))
  (is (eq :light-triple-dashed (parse-border-type "LightTripleDashed")))
  (is (eq :heavy-triple-dashed (parse-border-type "HeavyTripleDashed")))
  (is (eq :light-quadruple-dashed (parse-border-type "LightQuadrupleDashed")))
  (is (eq :heavy-quadruple-dashed (parse-border-type "HeavyQuadrupleDashed")))
  (is (eq :quadrant-outside (parse-border-type "QuadrantOutside")))
  (is (null (parse-border-type ""))))

(test border-type-sets
  (is (eq +border-plain+ (border-type-set :plain)))
  (is (eq +border-rounded+ (border-type-set :rounded)))
  (is (eq +border-quadrant-inside+ (border-type-set :quadrant-inside)))
  (is (eq +border-heavy-quadruple-dashed+ (border-type-set :heavy-quadruple-dashed)))
  (signals error (border-type-set :wavy)))

;;; Padding

(test padding-new
  (let ((padding (padding 1 2 3 4)))
    (is (= 1 (padding-left padding)))
    (is (= 2 (padding-right padding)))
    (is (= 3 (padding-top padding)))
    (is (= 4 (padding-bottom padding)))))

(test padding-constructors
  (is (equalp (padding 1 1 0 0) (padding-horizontal 1)))
  (is (equalp (padding 0 0 1 1) (padding-vertical 1)))
  (is (equalp (padding 1 1 1 1) (padding-uniform 1)))
  (is (equalp (padding 2 2 1 1) (padding-proportional 1)))
  (is (equalp (padding 1 1 2 2) (padding-symmetric 1 2)))
  (is (equalp (padding 1 0 0 0) (padding-side :left 1)))
  (is (equalp (padding 0 1 0 0) (padding-side :right 1)))
  (is (equalp (padding 0 0 1 0) (padding-side :top 1)))
  (is (equalp (padding 0 0 0 1) (padding-side :bottom 1)))
  (is (equalp (padding 0 0 0 0) (padding-zero))))

(test padding-from-u16
  (is (equalp (padding-uniform 5) (ensure-padding 5)))
  (is (equalp (padding 1 2 3 4) (ensure-padding (padding 1 2 3 4))))
  (signals error (ensure-padding -1)))

(test padding-print-object
  (is (string= "#<PADDING 1 2 3 4>" (prin1-to-string (padding 1 2 3 4)))))
