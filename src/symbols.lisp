;;;; src/symbols.lisp
;;;;
;;;; The symbols widgets are drawn with: line sets, border sets, bars, blocks, braille and
;;;; other pixel characters, markers and scrollbar sets, and the merging of box-drawing
;;;; characters used to collapse borders.
;;;; Port of ratatui-core/src/symbols/{bar,block,border,braille,half_block,line,marker,merge,
;;;; pixel,scrollbar,shade}.rs.
;;;;
;;;; A symbol is a string with one grapheme. The sets are immutable structures that are shared:
;;;; derive a new set with LINE-SET-WITH, BORDER-SET or BORDER-SET-FROM-LINE-SET.
;;;; The source has no Unicode literals, so that it loads the same on every implementation;
;;;; USTRING builds the strings from character codes.

(in-package #:tuilisp)

;;; Line sets

(defstruct (line-set (:constructor make-line-set (vertical horizontal top-right top-left
                                                  bottom-right bottom-left vertical-left
                                                  vertical-right horizontal-down horizontal-up
                                                  cross))
                     (:copier nil)
                     (:predicate line-set-p))
  "The box-drawing characters of one style of line: straight lines, corners, tees and the
cross. Ratatui's symbols::line::Set."
  (vertical "" :type string :read-only t)
  (horizontal "" :type string :read-only t)
  (top-right "" :type string :read-only t)
  (top-left "" :type string :read-only t)
  (bottom-right "" :type string :read-only t)
  (bottom-left "" :type string :read-only t)
  (vertical-left "" :type string :read-only t)
  (vertical-right "" :type string :read-only t)
  (horizontal-down "" :type string :read-only t)
  (horizontal-up "" :type string :read-only t)
  (cross "" :type string :read-only t))

(defun line-set-with (base &key (vertical (line-set-vertical base))
                             (horizontal (line-set-horizontal base))
                             (top-right (line-set-top-right base))
                             (top-left (line-set-top-left base))
                             (bottom-right (line-set-bottom-right base))
                             (bottom-left (line-set-bottom-left base))
                             (vertical-left (line-set-vertical-left base))
                             (vertical-right (line-set-vertical-right base))
                             (horizontal-down (line-set-horizontal-down base))
                             (horizontal-up (line-set-horizontal-up base))
                             (cross (line-set-cross base)))
  "The line set BASE with the symbols that are given in place of its own."
  (make-line-set vertical horizontal top-right top-left bottom-right bottom-left vertical-left
                 vertical-right horizontal-down horizontal-up cross))

(defparameter +line-normal+
  (make-line-set (ustring #x2502) (ustring #x2500) (ustring #x2510) (ustring #x250C) (ustring #x2518) (ustring #x2514) (ustring #x2524) (ustring #x251C) (ustring #x252C) (ustring #x2534) (ustring #x253C))
  "The LINE-SET of thin lines.")

(defparameter +line-rounded+
  (line-set-with +line-normal+ :top-right (ustring #x256E) :top-left (ustring #x256D) :bottom-right (ustring #x256F) :bottom-left (ustring #x2570))
  "The LINE-SET of thin lines with rounded corners.")

(defparameter +line-double+
  (make-line-set (ustring #x2551) (ustring #x2550) (ustring #x2557) (ustring #x2554) (ustring #x255D) (ustring #x255A) (ustring #x2563) (ustring #x2560) (ustring #x2566) (ustring #x2569) (ustring #x256C))
  "The LINE-SET of double lines.")

(defparameter +line-thick+
  (make-line-set (ustring #x2503) (ustring #x2501) (ustring #x2513) (ustring #x250F) (ustring #x251B) (ustring #x2517) (ustring #x252B) (ustring #x2523) (ustring #x2533) (ustring #x253B) (ustring #x254B))
  "The LINE-SET of thick lines.")

(defparameter +line-light-double-dashed+
  (line-set-with +line-normal+ :vertical (ustring #x254E) :horizontal (ustring #x254C))
  "The LINE-SET of thin lines with two dashes per segment.")

(defparameter +line-heavy-double-dashed+
  (line-set-with +line-thick+ :vertical (ustring #x254F) :horizontal (ustring #x254D))
  "The LINE-SET of thick lines with two dashes per segment.")

(defparameter +line-light-triple-dashed+
  (line-set-with +line-normal+ :vertical (ustring #x2506) :horizontal (ustring #x2504))
  "The LINE-SET of thin lines with three dashes per segment.")

(defparameter +line-heavy-triple-dashed+
  (line-set-with +line-thick+ :vertical (ustring #x2507) :horizontal (ustring #x2505))
  "The LINE-SET of thick lines with three dashes per segment.")

(defparameter +line-light-quadruple-dashed+
  (line-set-with +line-normal+ :vertical (ustring #x250A) :horizontal (ustring #x2508))
  "The LINE-SET of thin lines with four dashes per segment.")

(defparameter +line-heavy-quadruple-dashed+
  (line-set-with +line-thick+ :vertical (ustring #x250B) :horizontal (ustring #x2509))
  "The LINE-SET of thick lines with four dashes per segment.")

;;; Border sets

(defstruct (border-set (:constructor %border-set (top-left top-right bottom-left bottom-right
                                                  vertical-left vertical-right horizontal-top
                                                  horizontal-bottom))
                       (:copier nil)
                       (:predicate border-set-p))
  "The eight symbols that draw the border of a block: four corners and the four sides. The two
vertical sides and the two horizontal sides can differ. Ratatui's symbols::border::Set."
  (top-left "" :type string :read-only t)
  (top-right "" :type string :read-only t)
  (bottom-left "" :type string :read-only t)
  (bottom-right "" :type string :read-only t)
  (vertical-left "" :type string :read-only t)
  (vertical-right "" :type string :read-only t)
  (horizontal-top "" :type string :read-only t)
  (horizontal-bottom "" :type string :read-only t))

(defun border-set-from-line-set (line-set)
  "The border set that draws LINE-SET: both vertical sides use its vertical line and both
horizontal sides its horizontal line."
  (%border-set (line-set-top-left line-set) (line-set-top-right line-set)
               (line-set-bottom-left line-set) (line-set-bottom-right line-set)
               (line-set-vertical line-set) (line-set-vertical line-set)
               (line-set-horizontal line-set) (line-set-horizontal line-set)))

(defparameter +border-plain+ (border-set-from-line-set +line-normal+)
  "The BORDER-SET of thin lines.")
(defparameter +border-rounded+ (border-set-from-line-set +line-rounded+)
  "The BORDER-SET of thin lines with rounded corners.")
(defparameter +border-double+ (border-set-from-line-set +line-double+)
  "The BORDER-SET of double lines.")
(defparameter +border-thick+ (border-set-from-line-set +line-thick+)
  "The BORDER-SET of thick lines.")
(defparameter +border-light-double-dashed+ (border-set-from-line-set +line-light-double-dashed+)
  "The BORDER-SET of thin lines with two dashes per segment.")
(defparameter +border-heavy-double-dashed+ (border-set-from-line-set +line-heavy-double-dashed+)
  "The BORDER-SET of thick lines with two dashes per segment.")
(defparameter +border-light-triple-dashed+ (border-set-from-line-set +line-light-triple-dashed+)
  "The BORDER-SET of thin lines with three dashes per segment.")
(defparameter +border-heavy-triple-dashed+ (border-set-from-line-set +line-heavy-triple-dashed+)
  "The BORDER-SET of thick lines with three dashes per segment.")
(defparameter +border-light-quadruple-dashed+
  (border-set-from-line-set +line-light-quadruple-dashed+)
  "The BORDER-SET of thin lines with four dashes per segment.")
(defparameter +border-heavy-quadruple-dashed+
  (border-set-from-line-set +line-heavy-quadruple-dashed+)
  "The BORDER-SET of thick lines with four dashes per segment.")

(defun border-set (&key (top-left (border-set-top-left +border-plain+))
                     (top-right (border-set-top-right +border-plain+))
                     (bottom-left (border-set-bottom-left +border-plain+))
                     (bottom-right (border-set-bottom-right +border-plain+))
                     (vertical-left (border-set-vertical-left +border-plain+))
                     (vertical-right (border-set-vertical-right +border-plain+))
                     (horizontal-top (border-set-horizontal-top +border-plain+))
                     (horizontal-bottom (border-set-horizontal-bottom +border-plain+)))
  "A border set made of the given symbols (strings). The ones left out are those of
+BORDER-PLAIN+."
  (%border-set top-left top-right bottom-left bottom-right vertical-left vertical-right
               horizontal-top horizontal-bottom))

(defparameter +quadrant-top-left+ (ustring #x2598))
(defparameter +quadrant-top-right+ (ustring #x259D))
(defparameter +quadrant-bottom-left+ (ustring #x2596))
(defparameter +quadrant-bottom-right+ (ustring #x2597))
(defparameter +quadrant-top-half+ (ustring #x2580))
(defparameter +quadrant-bottom-half+ (ustring #x2584))
(defparameter +quadrant-left-half+ (ustring #x258C))
(defparameter +quadrant-right-half+ (ustring #x2590))
(defparameter +quadrant-top-left-bottom-left-bottom-right+ (ustring #x2599))
(defparameter +quadrant-top-left-top-right-bottom-left+ (ustring #x259B))
(defparameter +quadrant-top-left-top-right-bottom-right+ (ustring #x259C))
(defparameter +quadrant-top-right-bottom-left-bottom-right+ (ustring #x259F))
(defparameter +quadrant-top-left-bottom-right+ (ustring #x259A))
(defparameter +quadrant-top-right-bottom-left+ (ustring #x259E))
(defparameter +quadrant-block+ (ustring #x2588))

(defparameter +border-quadrant-outside+
  (%border-set +quadrant-top-left-top-right-bottom-left+
               +quadrant-top-left-top-right-bottom-right+
               +quadrant-top-left-bottom-left-bottom-right+
               +quadrant-top-right-bottom-left-bottom-right+
               +quadrant-left-half+ +quadrant-right-half+
               +quadrant-top-half+ +quadrant-bottom-half+)
  "The BORDER-SET of quadrant blocks whose corners are filled on the outer side of the border.")

(defparameter +border-quadrant-inside+
  (%border-set +quadrant-bottom-right+ +quadrant-bottom-left+
               +quadrant-top-right+ +quadrant-top-left+
               +quadrant-right-half+ +quadrant-left-half+
               +quadrant-bottom-half+ +quadrant-top-half+)
  "The BORDER-SET of quadrant blocks whose corners are filled on the inner side of the border.")

(defparameter +one-eighth-top-eight+ (ustring #x2594))
(defparameter +one-eighth-bottom-eight+ (ustring #x2581))
(defparameter +one-eighth-left-eight+ (ustring #x258F))
(defparameter +one-eighth-right-eight+ (ustring #x2595))

(defparameter +border-one-eighth-wide+
  (%border-set +one-eighth-bottom-eight+ +one-eighth-bottom-eight+
               +one-eighth-top-eight+ +one-eighth-top-eight+
               +one-eighth-left-eight+ +one-eighth-right-eight+
               +one-eighth-bottom-eight+ +one-eighth-top-eight+)
  "The BORDER-SET of one-eighth blocks that draws a thin border outside the area, wider than
  tall.")

(defparameter +border-one-eighth-tall+
  (%border-set +one-eighth-right-eight+ +one-eighth-left-eight+
               +one-eighth-right-eight+ +one-eighth-left-eight+
               +one-eighth-right-eight+ +one-eighth-left-eight+
               +one-eighth-top-eight+ +one-eighth-bottom-eight+)
  "The BORDER-SET of one-eighth blocks that draws a thin border outside the area, taller than
  wide.")

(defparameter +border-proportional-wide+
  (%border-set +quadrant-bottom-half+ +quadrant-bottom-half+
               +quadrant-top-half+ +quadrant-top-half+
               +quadrant-block+ +quadrant-block+
               +quadrant-bottom-half+ +quadrant-top-half+)
  "The BORDER-SET of blocks that draws a border of the same visual thickness on every side, with
  the top and bottom made of half blocks.")

(defparameter +border-proportional-tall+
  (%border-set +quadrant-block+ +quadrant-block+ +quadrant-block+ +quadrant-block+
               +quadrant-block+ +quadrant-block+
               +quadrant-top-half+ +quadrant-bottom-half+)
  "The BORDER-SET of blocks that draws a border of the same visual thickness on every side, with
  full blocks on the left and right.")

(defparameter +border-full+
  (%border-set +quadrant-block+ +quadrant-block+ +quadrant-block+ +quadrant-block+
               +quadrant-block+ +quadrant-block+ +quadrant-block+ +quadrant-block+)
  "The BORDER-SET made of full blocks.")

(defparameter +border-empty+
  (%border-set " " " " " " " " " " " " " " " ")
  "The BORDER-SET made of spaces.")

;;; Bars and blocks: nine levels of fill, vertical for bars and horizontal for blocks

(defstruct (level-set (:constructor make-level-set (full seven-eighths three-quarters
                                                    five-eighths half three-eighths one-quarter
                                                    one-eighth empty))
                      (:copier nil)
                      (:predicate level-set-p))
  "The symbols that fill a cell by 8/8, 7/8 ... 1/8 and 0. Ratatui's symbols::bar::Set and
symbols::block::Set, which have the same shape."
  (full "" :type string :read-only t)
  (seven-eighths "" :type string :read-only t)
  (three-quarters "" :type string :read-only t)
  (five-eighths "" :type string :read-only t)
  (half "" :type string :read-only t)
  (three-eighths "" :type string :read-only t)
  (one-quarter "" :type string :read-only t)
  (one-eighth "" :type string :read-only t)
  (empty "" :type string :read-only t))

(defparameter +bar-full+ (ustring #x2588))
(defparameter +bar-seven-eighths+ (ustring #x2587))
(defparameter +bar-three-quarters+ (ustring #x2586))
(defparameter +bar-five-eighths+ (ustring #x2585))
(defparameter +bar-half+ (ustring #x2584))
(defparameter +bar-three-eighths+ (ustring #x2583))
(defparameter +bar-one-quarter+ (ustring #x2582))
(defparameter +bar-one-eighth+ (ustring #x2581))

(defparameter +bar-three-levels+
  (make-level-set +bar-full+ +bar-full+ +bar-half+ +bar-half+ +bar-half+ +bar-half+
                  +bar-half+ " " " ")
  "The LEVEL-SET of vertical bars with three levels: full, half and empty.")

(defparameter +bar-nine-levels+
  (make-level-set +bar-full+ +bar-seven-eighths+ +bar-three-quarters+ +bar-five-eighths+
                  +bar-half+ +bar-three-eighths+ +bar-one-quarter+ +bar-one-eighth+ " ")
  "The LEVEL-SET of vertical bars with nine levels, from full to empty in steps of an eighth.")

(defparameter +block-full+ (ustring #x2588))
(defparameter +block-seven-eighths+ (ustring #x2589))
(defparameter +block-three-quarters+ (ustring #x258A))
(defparameter +block-five-eighths+ (ustring #x258B))
(defparameter +block-half+ (ustring #x258C))
(defparameter +block-three-eighths+ (ustring #x258D))
(defparameter +block-one-quarter+ (ustring #x258E))
(defparameter +block-one-eighth+ (ustring #x258F))

(defparameter +block-three-levels+
  (make-level-set +block-full+ +block-full+ +block-half+ +block-half+ +block-half+
                  +block-half+ +block-half+ " " " ")
  "The LEVEL-SET of horizontal blocks with three levels: full, half and empty.")

(defparameter +block-nine-levels+
  (make-level-set +block-full+ +block-seven-eighths+ +block-three-quarters+
                  +block-five-eighths+ +block-half+ +block-three-eighths+
                  +block-one-quarter+ +block-one-eighth+ " ")
  "The LEVEL-SET of horizontal blocks with nine levels, from full to empty in steps of an eighth.")

;;; Shades, half blocks and dots

(defparameter +shade-empty+ " "
  "The shade symbol for an empty cell: a space.")
(defparameter +shade-light+ (ustring #x2591)
  "The light shade symbol.")
(defparameter +shade-medium+ (ustring #x2592)
  "The medium shade symbol.")
(defparameter +shade-dark+ (ustring #x2593)
  "The dark shade symbol.")
(defparameter +shade-full+ (ustring #x2588)
  "The full block symbol, the last of the shades.")

(defparameter +half-block-upper+ (code-char #x2580)
  "The upper half block character.")
(defparameter +half-block-lower+ (code-char #x2584)
  "The lower half block character.")
(defparameter +half-block-full+ (code-char #x2588)
  "The full block character.")

(defparameter +dot+ (ustring #x2022)
  "The bullet symbol, used as a marker.")

;;; Scrollbar sets

(defstruct (scrollbar-set (:constructor scrollbar-set (track thumb begin end))
                          (:copier nil)
                          (:predicate scrollbar-set-p))
  "The symbols of a scrollbar: its track, the thumb and the arrows at both ends. Ratatui's
symbols::scrollbar::Set."
  (track "" :type string :read-only t)
  (thumb "" :type string :read-only t)
  (begin "" :type string :read-only t)
  (end "" :type string :read-only t))

(defparameter +scrollbar-double-vertical+
  (scrollbar-set (line-set-vertical +line-double+) +block-full+ (ustring #x25B2) (ustring #x25BC))
  "The SCROLLBAR-SET of a vertical scrollbar with a double-line track and triangle arrows.")
(defparameter +scrollbar-double-horizontal+
  (scrollbar-set (line-set-horizontal +line-double+) +block-full+ (ustring #x25C4) (ustring #x25BA))
  "The SCROLLBAR-SET of a horizontal scrollbar with a double-line track and triangle arrows.")
(defparameter +scrollbar-vertical+
  (scrollbar-set (line-set-vertical +line-normal+) +block-full+ (ustring #x2191) (ustring #x2193))
  "The SCROLLBAR-SET of a vertical scrollbar with a thin-line track and arrow symbols.")
(defparameter +scrollbar-horizontal+
  (scrollbar-set (line-set-horizontal +line-normal+) +block-full+ (ustring #x2190) (ustring #x2192))
  "The SCROLLBAR-SET of a horizontal scrollbar with a thin-line track and arrow symbols.")

;;; Markers

(deftype marker ()
  "How a canvas or chart draws a point: :DOT, :BLOCK, :BAR, :BRAILLE, :HALF-BLOCK, :QUADRANT,
:SEXTANT, :OCTANT, or (:CUSTOM character)."
  '(or (member :dot :block :bar :braille :half-block :quadrant :sextant :octant)
    (cons (eql :custom) (cons character null))))

(defparameter *marker-names*
  '((:dot . "Dot") (:block . "Block") (:bar . "Bar") (:braille . "Braille")
    (:half-block . "HalfBlock") (:quadrant . "Quadrant") (:sextant . "Sextant")
    (:octant . "Octant"))
  "The names of the markers as Rust's strum prints and parses them.")

(defun marker-string (marker)
  "The name of MARKER as Ratatui's Display shows it: \"Dot\", \"HalfBlock\", \"Custom\"..."
  (check-type marker marker)
  (if (consp marker)
      "Custom"
      (cdr (assoc marker *marker-names*))))

(defun parse-marker (string)
  "The marker named STRING (as MARKER-STRING prints it), or NIL if there is none. \"Custom\"
is not accepted, as it needs a character."
  (car (rassoc string *marker-names* :test #'string=)))

;;; Pixel characters: braille, quadrants, sextants and octants (see symbols-data.lisp)

;;; Merging box-drawing characters

(deftype merge-strategy ()
  "How a symbol is drawn over another one: :REPLACE (the new one wins), :EXACT (merge box
drawing characters when the result exists) or :FUZZY (also merge the nearest line styles when
it does not)."
  '(member :replace :exact :fuzzy))

(defun build-border-symbol-tables ()
  "The tables that translate box-drawing characters to the line styles of their four arms
(right, up, left, down) and back."
  (let ((by-symbol (make-hash-table :test 'equal))
        (by-arms (make-hash-table :test 'equal)))
    (dolist (entry *border-symbol-table*)
      (let ((symbol (string (code-char (first entry))))
            (arms (rest entry)))
        (setf (gethash symbol by-symbol) arms
              (gethash arms by-arms) symbol)))
    (values by-symbol by-arms)))

(defvar *border-symbol-arms*)
(defvar *border-arms-symbol*)
(multiple-value-setq (*border-symbol-arms* *border-arms-symbol*) (build-border-symbol-tables))

(defun border-symbol-arms (symbol)
  "The line styles of the arms (right up left down) of the box-drawing character SYMBOL, or NIL
if it is not one."
  (values (gethash symbol *border-symbol-arms*)))

(defun arms-border-symbol (arms)
  "The box-drawing character with the arms (right up left down), or NIL if there is none."
  (values (gethash arms *border-arms-symbol*)))

(defun replace-arms (arms from to)
  (mapcar (lambda (style) (if (eq style from) to style)) arms))

(defun straight-arms-p (arms)
  (destructuring-bind (right up left down) arms
    (and (eq up down) (eq left right)
         (or (eq up :nothing) (eq left :nothing)))))

(defun corner-arms-p (arms)
  (destructuring-bind (right up left down) arms
    (cond ((and (eq down :nothing) (eq left :nothing)) (eq up right))
          ((and (eq up :nothing) (eq left :nothing)) (eq right down))
          ((and (eq up :nothing) (eq right :nothing)) (eq down left))
          ((and (eq right :nothing) (eq down :nothing)) (eq up left)))))

(defun fuzzy-arms (arms other)
  "ARMS, the exact merge of two symbols, changed to the nearest arms that make up a symbol.
OTHER is the symbol that was merged in last, and wins the ties."
  ;; Dashes only include vertical and horizontal lines.
  (unless (straight-arms-p arms)
    (dolist (change '((:double-dash . :plain) (:triple-dash . :plain) (:quadruple-dash . :plain)
                      (:double-dash-thick . :thick) (:triple-dash-thick . :thick)
                      (:quadruple-dash-thick . :thick)))
      (setf arms (replace-arms arms (car change) (cdr change)))))
  ;; Rounded has only corner variants.
  (unless (corner-arms-p arms)
    (setf arms (replace-arms arms :rounded :plain)))
  ;; There are no double + thick variants.
  (when (and (member :double arms) (member :thick arms))
    (setf arms (if (member :double other)
                   (replace-arms arms :thick :double)
                   (replace-arms arms :double :thick))))
  ;; Some plain + double variants do not exist.
  (unless (arms-border-symbol arms)
    (setf arms (if (member :double other)
                   (replace-arms arms :plain :double)
                   (replace-arms arms :double :plain))))
  arms)

(defun merge-arms (prev next strategy)
  (let ((exact (mapcar (lambda (a b) (if (eq b :nothing) a b)) prev next)))
    (ecase strategy
      (:replace next)
      (:exact exact)
      (:fuzzy (fuzzy-arms exact next)))))

(defun merge-symbols (strategy prev next)
  "The symbol that results from drawing the symbol NEXT over PREV with STRATEGY (see
MERGE-STRATEGY). With :REPLACE it is NEXT. Otherwise two box-drawing characters merge into the
character that has the lines of both, or NEXT if there is none; a symbol that is not a
box-drawing character is never changed by one. Ratatui's MergeStrategy::merge."
  (check-type strategy merge-strategy)
  (if (eq strategy :replace)
      next
      (let ((prev-arms (border-symbol-arms prev))
            (next-arms (border-symbol-arms next)))
        (cond ((and prev-arms next-arms)
               (or (arms-border-symbol (merge-arms prev-arms next-arms strategy)) next))
              (next-arms prev)
              (t next)))))
