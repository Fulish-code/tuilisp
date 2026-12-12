;;;; tests/block.lisp
;;;;
;;;; Ported from ratatui-widgets/src/block.rs. The `merge_*.txt` files of the merged borders test
;;;; (ratatui-widgets/tests/block/) are in tests/data/block/. The tests of the shadow are in
;;;; tests/shadow.lisp. Not ported: `block_can_be_const` and `border_type_can_be_const` (Rust
;;;; consts), and `style_into_works_from_user_view`, which tries the `From` conversions to
;;;; Style: it is replaced by a test of the style designators Lisp has.

(in-package #:tuilisp/tests)

(def-suite block :in tuilisp)
(in-suite block)

(defun render-block (block width height)
  "A buffer of WIDTH by HEIGHT with BLOCK rendered in all of it."
  (rendered block width height))

(defun block-lines (block width height)
  (render-block block width height))

(defun vertical-space (block)
  (multiple-value-list (block-vertical-space block)))

(defun horizontal-space (block)
  (multiple-value-list (block-horizontal-space block)))

(test create-with-all-borders
  (is (= +borders-all+ (block-borders (bordered-block)))))

(test inner-takes-into-account-the-borders
  (do-cases ((borders area expected)
             (:none (rect-zero) (rect-zero))
             (:none (rect 0 0 1 1) (rect 0 0 1 1))
             (:left (rect-zero) (rect-zero))
             (:left (rect 0 0 0 1) (rect 0 0 0 1))
             (:left (rect 0 0 1 1) (rect 1 0 0 1))
             (:left (rect 0 0 2 1) (rect 1 0 1 1))
             (:top (rect-zero) (rect-zero))
             (:top (rect 0 0 1 0) (rect 0 0 1 0))
             (:top (rect 0 0 1 1) (rect 0 1 1 0))
             (:top (rect 0 0 1 2) (rect 0 1 1 1))
             (:right (rect-zero) (rect-zero))
             (:right (rect 0 0 0 1) (rect 0 0 0 1))
             (:right (rect 0 0 1 1) (rect 0 0 0 1))
             (:right (rect 0 0 2 1) (rect 0 0 1 1))
             (:bottom (rect-zero) (rect-zero))
             (:bottom (rect 0 0 1 0) (rect 0 0 1 0))
             (:bottom (rect 0 0 1 1) (rect 0 0 1 0))
             (:bottom (rect 0 0 1 2) (rect 0 0 1 1))
             (:all (rect-zero) (rect-zero))
             (:all (rect 0 0 1 1) (rect 1 1 0 0))
             (:all (rect 0 0 2 2) (rect 1 1 0 0))
             (:all (rect 0 0 3 3) (rect 1 1 1 1)))
    (is (equalp expected (block-inner (make-block :borders borders) area)))))

(test inner-of-no-block-is-the-area
  (is (equalp (rect 1 2 3 4) (block-inner nil (rect 1 2 3 4)))))

(test inner-takes-into-account-the-title
  (dolist (alignment '(:left :center :right))
    (let ((block (make-block :titles (list (line "Test" :alignment alignment)))))
      (is (equalp (rect 0 1 0 0) (block-inner block (rect 0 0 0 1)))))))

(test inner-takes-into-account-border-and-title
  (do-cases ((block expected)
             ((make-block :titles '((:top "Test")) :borders :top) (rect 0 1 0 1))
             ((make-block :titles '((:top "Test")) :borders :bottom) (rect 0 1 0 0))
             ((make-block :titles '((:bottom "Test")) :borders :top) (rect 0 1 0 0))
             ((make-block :titles '((:bottom "Test")) :borders :bottom) (rect 0 0 0 1)))
    (is (equalp expected (block-inner block (rect 0 0 0 2))))))

(test has-title-at-position-takes-into-account-all-positioning-declarations
  (let ((block (make-block)))
    (is (not (block-has-title-at-position-p block :top)))
    (is (not (block-has-title-at-position-p block :bottom))))
  (let ((block (make-block :titles '((:top "test")))))
    (is (block-has-title-at-position-p block :top))
    (is (not (block-has-title-at-position-p block :bottom))))
  (let ((block (make-block :titles '((:bottom "test")))))
    (is (not (block-has-title-at-position-p block :top)))
    (is (block-has-title-at-position-p block :bottom)))
  (let ((block (make-block :titles '((:top "test") (:bottom "test")))))
    (is (block-has-title-at-position-p block :top))
    (is (block-has-title-at-position-p block :bottom))))

(test vertical-space-takes-into-account-borders
  (do-cases ((borders vertical-space)
             (:none '(0 0))
             (:top '(1 0))
             (:right '(0 0))
             (:bottom '(0 1))
             (:left '(0 0))
             ('(:top :right) '(1 0))
             ('(:top :bottom) '(1 1))
             ('(:top :left) '(1 0))
             ('(:bottom :right) '(0 1))
             ('(:bottom :left) '(0 1))
             ('(:left :right) '(0 0)))
    (is (equal vertical-space (vertical-space (make-block :borders borders))))))

(test vertical-space-takes-into-account-padding
  (do-cases ((borders padding vertical-space)
             (:top (padding 0 0 1 0) '(2 0))
             (:right (padding 0 0 1 0) '(1 0))
             (:bottom (padding 0 0 1 0) '(1 1))
             (:left (padding 0 0 1 0) '(1 0))
             ('(:top :bottom) (padding 100 100 4 5) '(5 6))
             (:none (padding 100 100 10 13) '(10 13))
             (:all (padding 100 100 1 3) '(2 4)))
    (is (equal vertical-space
               (vertical-space (make-block :borders borders :padding padding))))))

(test vertical-space-takes-into-account-titles
  (is (equal '(1 0) (vertical-space (make-block :titles '((:top "Test"))))))
  (is (equal '(0 1) (vertical-space (make-block :titles '((:bottom "Test")))))))

(test vertical-space-takes-into-account-borders-and-title
  (do-cases ((borders position vertical-space)
             (:top :top '(1 0))
             (:right :top '(1 0))
             (:bottom :top '(1 1))
             (:left :top '(1 0))
             (:top :bottom '(1 1))
             (:right :bottom '(0 1))
             (:bottom :bottom '(0 1))
             (:left :bottom '(0 1)))
    (let ((block (make-block :borders borders :titles-position position :titles '("Test"))))
      (is (equal vertical-space (vertical-space block))))))

(test horizontal-space-takes-into-account-borders
  (is (equal '(1 1) (horizontal-space (bordered-block))))
  (is (equal '(1 0) (horizontal-space (make-block :borders :left))))
  (is (equal '(0 1) (horizontal-space (make-block :borders :right)))))

(test horizontal-space-takes-into-account-padding
  (is (equal '(1 1) (horizontal-space (make-block :padding (padding 1 1 100 100)))))
  (is (equal '(3 5) (horizontal-space (make-block :padding (padding 3 5 0 0)))))
  (is (equal '(0 1) (horizontal-space (make-block :padding (padding 0 1 100 100)))))
  (is (equal '(1 0) (horizontal-space (make-block :padding (padding 1 0 100 100))))))

(test horizontal-space-takes-into-account-borders-and-padding
  (do-cases ((borders padding horizontal-space)
             (:all (padding 1 1 1 1) '(2 2))
             (:all (padding 1 0 0 0) '(2 1))
             (:all (padding 0 1 0 0) '(1 2))
             (:all (padding 0 0 1 0) '(1 1))
             (:all (padding 0 0 0 1) '(1 1))
             (:left (padding 1 0 0 0) '(2 0))
             (:left (padding 0 1 0 0) '(1 1))
             (:right (padding 0 1 0 0) '(0 2))
             (:right (padding 1 0 0 0) '(1 1)))
    (is (equal horizontal-space
               (horizontal-space (make-block :borders borders :padding padding))))))

(test block-new
  (let ((block (make-block)))
    (is (null (block-titles block)))
    (is (equalp (style) (block-titles-style block)))
    (is (eq :left (block-titles-alignment block)))
    (is (eq :top (block-titles-position block)))
    (is (= +borders-none+ (block-borders block)))
    (is (equalp (style) (block-border-style block)))
    (is (equalp (border-type-set :plain) (block-border-set block)))
    (is (equalp (style) (block-style block)))
    (is (equalp (padding-zero) (block-padding block)))
    (is (eq :replace (block-merge-borders block)))
    (is (null (block-shadow block)))))

(test block-with-replaces-only-the-parts-given
  (let* ((block (make-block :borders :top :style (style :fg :red)))
         (other (block-with block :borders :all :border-type :double)))
    (is (= +borders-all+ (block-borders other)))
    (is (= +borders-top+ (block-borders block)))
    (is (eq +border-double+ (block-border-set other)))
    (is (equalp (style :fg :red) (block-style other)))
    (is (eq +border-thick+ (block-border-set (block-with other :border-set +border-thick+))))
    (is (= 1 (length (block-titles (block-with-title (block-with block) "a")))))
    (is (= 1 (length (block-titles (block-with-title block "a")))))
    (is (= 2 (length (block-titles (block-with-title (block-with-title block "a" :bottom)
                                                     "b" :top)))))
    (is (null (block-titles (block-with (block-with-title block "a") :titles nil))))))

(test style-designators
  ;; the closest thing to `style_into_works_from_user_view`
  (is (equalp (style :fg :red) (block-style (make-block :style (style :fg :red)))))
  (is (equalp (style :fg :red) (block-style (make-block :style :red))))
  (is (equalp (style :add-modifier '(:bold :italic))
              (block-style (make-block :style '(:bold :italic)))))
  (is (equalp (style :fg :red :bg :blue :add-modifier :bold)
              (block-style (make-block :style '(:fg :red :bg :blue :add-modifier :bold))))))

(test can-be-stylized
  (let ((block (not-dim (bold (on-white (black (make-block)))))))
    (is (equalp (style :fg :black :bg :white :add-modifier :bold :sub-modifier :dim)
                (block-style block)))))

(test title-top-bottom
  (let ((buffer (buffer (rect 0 0 11 3))))
    (render (bordered-block
             :titles (list (list :top (line "A" :alignment :left))
                           (list :top (line "B" :alignment :center))
                           (list :top (line "C" :alignment :right))
                           (list :bottom (line "D" :alignment :left))
                           (list :bottom (line "E" :alignment :center))
                           (list :bottom (line "F" :alignment :right))))
            (buffer-area buffer) buffer)
    (assert-buffer= (buffer-from-lines (list (u #x250C "A" (rep #x2500 3) "B" (rep #x2500 3) "C" #x2510) (u #x2502 "         " #x2502) (u #x2514 "D" (rep #x2500 3) "E" (rep #x2500 3) "F" #x2518))) buffer)))

(test title-alignment
  (do-cases ((alignment expected)
             (:left "test    ")
             (:center "  test  ")
             (:right "    test"))
    (assert-buffer= (buffer-from-lines (list expected))
                    (render-block (make-block :titles-alignment alignment :titles '("test")) 8 1))))

(test title-alignment-overrides-block-title-alignment
  (do-cases ((block-title-alignment alignment expected)
             (:right :left "test    ")
             (:left :center "  test  ")
             (:center :right "    test"))
    (assert-buffer= (buffer-from-lines (list expected))
                    (render-block (make-block :titles-alignment block-title-alignment
                                              :titles (list (line "test" :alignment alignment)))
                                  8 1))))

(test render-right-aligned-empty-title
  ;; regression test for ratatui issue 929
  (assert-buffer= (buffer-from-lines (make-list 3 :initial-element "               "))
                  (render-block (make-block :titles-alignment :right :titles '("")) 15 3)))

(test title-position
  (assert-buffer= (buffer-from-lines '("    " "test"))
                  (render-block (make-block :titles-position :bottom :titles '("test")) 4 2)))

(test title-content-style
  (dolist (alignment '(:left :center :right))
    (assert-buffer= (buffer-from-lines (list (yellow "test")))
                    (render-block (make-block :titles-alignment alignment
                                              :titles (list (yellow "test")))
                                  4 1))))

(test block-title-style
  (dolist (alignment '(:left :center :right))
    (assert-buffer= (buffer-from-lines (list (yellow "test")))
                    (render-block (make-block :titles-alignment alignment
                                              :titles-style (style :fg :yellow)
                                              :titles '("test"))
                                  4 1))))

(test title-style-overrides-block-title-style
  (dolist (alignment '(:left :center :right))
    (assert-buffer= (buffer-from-lines (list (on-red (yellow "test"))))
                    (render-block (make-block :titles-alignment alignment
                                              :titles-style (style :fg :green :bg :red)
                                              :titles (list (yellow "test")))
                                  4 1))))

(test title-border-style
  (let ((buffer (render-block (bordered-block :titles '("test")
                                              :border-style (style :fg :yellow))
                              10 3))
        (expected (buffer-from-lines (list (u #x250C "test" (rep #x2500 4) #x2510) (u #x2502 "        " #x2502) (u #x2514 (rep #x2500 8) #x2518)))))
    (buffer-set-style expected (rect 0 0 10 3) (style :fg :yellow))
    (buffer-set-style expected (rect 1 1 8 1) (style-reset))
    (assert-buffer= expected buffer)))

(defmacro define-border-render-test (name border-type &rest picture)
  `(test ,name
     (assert-buffer= (buffer-from-lines (list ,@picture))
                     (render-block (bordered-block :border-type ,border-type) 10 3))))

(define-border-render-test render-plain-border :plain
  (u #x250C (rep #x2500 8) #x2510) (u #x2502 "        " #x2502) (u #x2514 (rep #x2500 8) #x2518))
(define-border-render-test render-rounded-border :rounded
  (u #x256D (rep #x2500 8) #x256E) (u #x2502 "        " #x2502) (u #x2570 (rep #x2500 8) #x256F))
(define-border-render-test render-double-border :double
  (u #x2554 (rep #x2550 8) #x2557) (u #x2551 "        " #x2551) (u #x255A (rep #x2550 8) #x255D))
(define-border-render-test render-quadrant-inside :quadrant-inside
  (u #x2597 (rep #x2584 8) #x2596) (u #x2590 "        " #x258C) (u #x259D (rep #x2580 8) #x2598))
(define-border-render-test render-border-quadrant-outside :quadrant-outside
  (u #x259B (rep #x2580 8) #x259C) (u #x258C "        " #x2590) (u #x2599 (rep #x2584 8) #x259F))
(define-border-render-test render-solid-border :thick
  (u #x250F (rep #x2501 8) #x2513) (u #x2503 "        " #x2503) (u #x2517 (rep #x2501 8) #x251B))
(define-border-render-test render-light-double-dashed-border :light-double-dashed
  (u #x250C (rep #x254C 8) #x2510) (u #x254E "        " #x254E) (u #x2514 (rep #x254C 8) #x2518))
(define-border-render-test render-heavy-double-dashed-border :heavy-double-dashed
  (u #x250F (rep #x254D 8) #x2513) (u #x254F "        " #x254F) (u #x2517 (rep #x254D 8) #x251B))
(define-border-render-test render-light-triple-dashed-border :light-triple-dashed
  (u #x250C (rep #x2504 8) #x2510) (u #x2506 "        " #x2506) (u #x2514 (rep #x2504 8) #x2518))
(define-border-render-test render-heavy-triple-dashed-border :heavy-triple-dashed
  (u #x250F (rep #x2505 8) #x2513) (u #x2507 "        " #x2507) (u #x2517 (rep #x2505 8) #x251B))
(define-border-render-test render-light-quadruple-dashed-border :light-quadruple-dashed
  (u #x250C (rep #x2508 8) #x2510) (u #x250A "        " #x250A) (u #x2514 (rep #x2508 8) #x2518))
(define-border-render-test render-heavy-quadruple-dashed-border :heavy-quadruple-dashed
  (u #x250F (rep #x2509 8) #x2513) (u #x250B "        " #x250B) (u #x2517 (rep #x2509 8) #x251B))

(test render-custom-border-set
  (assert-buffer= (buffer-from-lines '("1TTTTTTTT2" "L        R" "3BBBBBBBB4"))
                  (render-block (bordered-block
                                 :border-set (border-set :top-left "1" :top-right "2"
                                                         :bottom-left "3" :bottom-right "4"
                                                         :vertical-left "L" :vertical-right "R"
                                                         :horizontal-top "T"
                                                         :horizontal-bottom "B"))
                                10 3)))

(test render-partial-borders
  (dolist (strategy '(:replace :exact :fuzzy))
    (flet ((check (borders lines)
             (assert-buffer= (buffer-from-lines lines)
                             (render-block (make-block :borders borders :merge-borders strategy)
                                           10 3))))
      (check '(:top :left :right :bottom) (list (u #x250C (rep #x2500 8) #x2510) (u #x2502 "        " #x2502) (u #x2514 (rep #x2500 8) #x2518)))
      (check '(:top :left) (list (u #x250C (rep #x2500 9)) (u #x2502 "         ") (u #x2502 "         ")))
      (check '(:top :right) (list (u (rep #x2500 9) #x2510) (u "         " #x2502) (u "         " #x2502)))
      (check '(:bottom :left) (list (u #x2502 "         ") (u #x2502 "         ") (u #x2514 (rep #x2500 9))))
      (check '(:bottom :right) (list (u "         " #x2502) (u "         " #x2502) (u (rep #x2500 9) #x2518)))
      (check '(:top :bottom) (list (u (rep #x2500 10)) "          " (u (rep #x2500 10))))
      (check '(:left :right) (list (u #x2502 "        " #x2502) (u #x2502 "        " #x2502) (u #x2502 "        " #x2502))))))

(defun block-data-directory ()
  "The directory with the expected outputs of the merged borders test, or NIL if ASDF cannot
tell where the sources are (for example on a system that does not have it)."
  (let ((package (find-package "ASDF")))
    (when package
      (ignore-errors
       (funcall (intern "SYSTEM-RELATIVE-PATHNAME" package) "tuilisp/tests" "tests/data/block/")))))

(defun read-data-lines (name)
  "The lines of the UTF-8 data file NAME of the merged borders test, or NIL if there is none."
  (let* ((directory (block-data-directory))
         (path (and directory (merge-pathnames name directory))))
    (when (and path (probe-file path))
      (with-open-file (in path :external-format :utf-8)
        (loop for line = (read-line in nil)
              while line
              collect (string-right-trim '(#\Return) line))))))

(defun merged-borders-buffer (strategy)
  "Every pair of border types drawn as two overlapping blocks, in four layouts, merged with
STRATEGY, as in Ratatui's render_merged_borders."
  (let* ((border-types '(:plain :rounded :thick :double :light-double-dashed :heavy-double-dashed
                         :light-triple-dashed :heavy-triple-dashed :light-quadruple-dashed
                         :heavy-quadruple-dashed))
         (rects (list (list (rect 0 0 5 5) (rect 4 4 5 5)) ; touching at corners
                      (list (rect 10 0 5 5) (rect 12 2 5 5)) ; overlapping
                      (list (rect 18 0 5 5) (rect 22 0 5 5)) ; touching vertical edges
                      (list (rect 28 0 5 5) (rect 28 4 5 5)))) ; touching horizontal edges
         (buffer (buffer (rect 0 0 43 1000)))
         (y 0))
    (dolist (border-type-1 border-types)
      (dolist (border-type-2 border-types)
        (render (format nil "~A + ~A" (border-type-string border-type-1)
                        (border-type-string border-type-2))
                (rect-offset (rect 0 0 43 1) (offset 0 y)) buffer)
        (incf y)
        (dolist (pair rects)
          (destructuring-bind (rect-1 rect-2) pair
            (render (bordered-block :border-type border-type-1 :merge-borders strategy)
                    (rect-offset rect-1 (offset 0 y)) buffer)
            (render (bordered-block :border-type border-type-2 :merge-borders strategy)
                    (rect-offset rect-2 (offset 0 y)) buffer)))
        (incf y 9)))
    buffer))

(test render-merged-borders
  (dolist (case '((:replace "merge_replace.txt") (:exact "merge_exact.txt")
                  (:fuzzy "merge_fuzzy.txt")))
    (destructuring-bind (strategy file) case
      (let ((lines (read-data-lines file)))
        (if (null lines)
            (skip "the data file ~A is missing" file)
            (assert-buffer= (buffer-from-lines lines) (merged-borders-buffer strategy)))))))

(test merged-titles-bottom-first
  (do-cases ((strategy expected)
             (:replace (list (u #x250F "block top" #x2501 #x2501 #x2513) (u #x2503 "           " #x2503) (u #x2517 (rep #x2501 11) #x251B) (u #x2502 "           " #x2502)
                         (u #x2514 (rep #x2500 11) #x2518)))
             (:exact (list (u #x250F "block top" #x2501 #x2501 #x2513) (u #x2503 "           " #x2503) (u #x2521 "block btm" #x2501 #x2501 #x2529) (u #x2502 "           " #x2502)
                       (u #x2514 (rep #x2500 11) #x2518)))
             (:fuzzy (list (u #x250F "block top" #x2501 #x2501 #x2513) (u #x2503 "           " #x2503) (u #x2521 "block btm" #x2501 #x2501 #x2529) (u #x2502 "           " #x2502)
                       (u #x2514 (rep #x2500 11) #x2518))))
    (let ((buffer (buffer (rect 0 0 13 5))))
      (render (bordered-block :titles '("block btm")) (rect 0 2 13 3) buffer)
      (render (bordered-block :titles '("block top") :border-type :thick :merge-borders strategy)
              (rect 0 0 13 3) buffer)
      (assert-buffer= (buffer-from-lines expected) buffer))))

(test merged-titles-top-first
  (do-cases ((strategy expected)
             (:replace (list (u #x250F "block top" #x2501 #x2501 #x2513) (u #x2503 "           " #x2503) (u #x250C "block btm" #x2500 #x2500 #x2510) (u #x2502 "           " #x2502)
                         (u #x2514 (rep #x2500 11) #x2518)))
             (:exact (list (u #x250F "block top" #x2501 #x2501 #x2513) (u #x2503 "           " #x2503) (u #x251E "block btm" #x2500 #x2500 #x2526) (u #x2502 "           " #x2502)
                       (u #x2514 (rep #x2500 11) #x2518)))
             (:fuzzy (list (u #x250F "block top" #x2501 #x2501 #x2513) (u #x2503 "           " #x2503) (u #x251E "block btm" #x2500 #x2500 #x2526) (u #x2502 "           " #x2502)
                       (u #x2514 (rep #x2500 11) #x2518))))
    (let ((buffer (buffer (rect 0 0 13 5))))
      (render (bordered-block :titles '("block top") :border-type :thick) (rect 0 0 13 3) buffer)
      (render (bordered-block :titles '("block btm") :merge-borders strategy)
              (rect 0 2 13 3) buffer)
      (assert-buffer= (buffer-from-lines expected) buffer))))

(test left-titles
  (assert-buffer= (buffer-from-lines '("L12 L34   "))
                  (render-block (make-block :titles '("L12" "L34")) 10 1)))

(test left-titles-truncated
  (assert-buffer= (buffer-from-lines '("L12345 L67"))
                  (render-block (make-block :titles '("L12345" "L67890")) 10 1)))

(test center-titles
  (assert-buffer= (buffer-from-lines '(" C12 C34  "))
                  (render-block (make-block :titles (list (centered (line "C12"))
                                                          (centered (line "C34"))))
                                10 1)))

(test center-titles-truncated
  (assert-buffer= (buffer-from-lines '("12345 C678"))
                  (render-block (make-block :titles (list (centered (line "C12345"))
                                                          (centered (line "C67890"))))
                                10 1)))

(test right-titles
  (assert-buffer= (buffer-from-lines '("   R12 R34"))
                  (render-block (make-block :titles (list (right-aligned (line "R12"))
                                                          (right-aligned (line "R34"))))
                                10 1)))

(test right-titles-truncated
  (assert-buffer= (buffer-from-lines '("345 R67890"))
                  (render-block (make-block :titles (list (right-aligned (line "R12345"))
                                                          (right-aligned (line "R67890"))))
                                10 1)))

(test center-title-truncates-left-title
  (assert-buffer= (buffer-from-lines '("L1C5678   "))
                  (render-block (make-block :titles (list "L1234" (centered (line "C5678"))))
                                10 1)))

(test right-title-truncates-left-title
  (assert-buffer= (buffer-from-lines '("L123R67890"))
                  (render-block (make-block :titles (list "L12345"
                                                          (right-aligned (line "R67890"))))
                                10 1)))

(test right-title-truncates-center-title
  (assert-buffer= (buffer-from-lines '("  C1R67890"))
                  (render-block (make-block :titles (list (centered (line "C12345"))
                                                          (right-aligned (line "R67890"))))
                                10 1)))

(test render-in-minimal-buffer
  ;; This must not signal an error, even if the buffer is too small for the block
  (let ((buffer (buffer (rect 0 0 1 1))))
    (render (bordered-block :titles '("I'm too big for this buffer") :padding 10)
            (buffer-area buffer) buffer)
    (assert-buffer= (buffer-from-lines (list (u #x250C))) buffer)))

(test render-in-zero-size-buffer
  (let ((buffer (buffer (rect-zero))))
    (render (bordered-block :titles '("I'm too big for this buffer") :padding 10)
            (buffer-area buffer) buffer)
    (is (zerop (length (buffer-content buffer))))))

(test render-out-of-the-buffer
  (let ((buffer (buffer (rect 0 0 4 3))))
    (render (bordered-block) (rect 2 1 10 10) buffer)
    (assert-buffer= (buffer-from-lines (list "    " (u "  " #x250C #x2510) (u "  " #x2514 #x2518))) buffer)
    (render (bordered-block) (rect 10 10 4 4) buffer)
    (assert-buffer= (buffer-from-lines (list "    " (u "  " #x250C #x2510) (u "  " #x2514 #x2518))) buffer)))

(test block-style-is-applied-to-the-area
  (let ((buffer (render-block (make-block :style (style :bg :blue)) 3 2))
        (expected (buffer-from-lines '("   " "   "))))
    (buffer-set-style expected (rect 0 0 3 2) (style :bg :blue))
    (assert-buffer= expected buffer)))

;;; Regression tests for arithmetic that used to be panic-prone

(test inner-saturates-when-padding-sum-overflows
  (do-cases ((padding expected)
             ((padding 65535 1 0 0) (rect 65535 0 0 1))
             ((padding 0 0 65535 1) (rect 0 65535 1 0)))
    (is (equalp expected (block-inner (make-block :padding padding) (rect 0 0 1 1))))))

(test render-sides-handles-empty-area-without-signalling
  (let ((buffer (buffer (rect 0 0 1 1))))
    (tuilisp::render-block-sides (bordered-block) (rect-zero) buffer)
    (assert-buffer= (buffer-from-lines (list (u #x2500))) buffer)))

(test render-corners-handles-empty-area-without-signalling
  (let ((buffer (buffer (rect 0 0 1 1))))
    (tuilisp::render-block-corners (bordered-block) (rect-zero) buffer)
    (assert-buffer= (buffer-from-lines (list (u #x250C))) buffer)))

(test render-merged-borders-in-minimal-buffer-does-not-signal
  (dolist (strategy '(:exact :fuzzy))
    (let ((buffer (buffer (rect 0 0 1 1))))
      (render (bordered-block :merge-borders strategy) (buffer-area buffer) buffer)
      (assert-buffer= (buffer-from-lines (list (u #x253C))) buffer))))

(test render-center-titles-handles-title-width-increment-overflow
  (let ((block (make-block :titles (list (centered (line (make-string 65535 :initial-element #\a))))))
        (buffer (buffer (rect 0 0 1 1))))
    (tuilisp::render-block-center-titles block :top (rect 0 0 1 1) buffer)
    (assert-buffer= (buffer-from-lines '(" ")) buffer)))

(test render-center-titles-handles-total-width-overflow
  (let ((block (make-block :titles (list (centered (line (make-string 40000 :initial-element #\a)))
                                         (centered (line (make-string 30000 :initial-element #\b))))))
        (buffer (buffer (rect 0 0 1 1))))
    (tuilisp::render-block-center-titles block :top (rect 0 0 1 1) buffer)
    (assert-buffer= (buffer-from-lines '(" ")) buffer)))

(test render-centered-titles-without-truncation-handles-maximum-x
  (let ((buffer (buffer (rect 0 0 1 1))))
    (tuilisp::render-centered-titles-without-truncation (make-block) '() 0 (rect 65534 0 1 1)
                                                        buffer)
    (assert-buffer= (buffer-from-lines '(" ")) buffer)))

(test render-centered-titles-without-truncation-handles-title-advance-overflow
  (let ((title (centered (line (make-string 65535 :initial-element #\a))))
        (buffer (buffer (rect 0 0 1 1))))
    (tuilisp::render-centered-titles-without-truncation (make-block) (list title) 65535
                                                        (rect 0 0 1 1) buffer)
    (assert-buffer= (buffer-from-lines '("a")) buffer)))

(test render-centered-titles-with-truncation-handles-title-advance-overflow
  (let ((title (centered (line (make-string 65535 :initial-element #\a))))
        (buffer (buffer (rect 0 0 1 1))))
    (tuilisp::render-centered-titles-with-truncation (make-block) (list title) 65535
                                                     (rect 0 0 65535 1) buffer)
    (assert-buffer= (buffer-from-lines '("a")) buffer)))

(test render-left-titles-handles-title-advance-overflow
  (let ((block (make-block :titles (list (make-string 65535 :initial-element #\a))))
        (buffer (buffer (rect 0 0 1 1))))
    (tuilisp::render-block-left-titles block :top (rect 0 0 1 1) buffer)
    (assert-buffer= (buffer-from-lines '("a")) buffer)))

(test titles-area-saturates-when-left-border-offset-overflows
  (is (equalp (rect 65535 0 1 1)
              (tuilisp::block-titles-area (make-block :borders :left) (rect 65535 0 1 1) :top))))

(test titles-area-handles-empty-area-without-signalling
  (is (equalp (rect 0 0 0 1) (tuilisp::block-titles-area (make-block) (rect-zero) :bottom))))

(test vertical-space-saturates-when-space-overflows
  (is (equal '(65535 0) (vertical-space (make-block :padding (padding 0 0 65535 0)
                                                    :titles '((:top "T"))))))
  (is (equal '(0 65535) (vertical-space (make-block :padding (padding 0 0 0 65535)
                                                    :titles '((:bottom "T")))))))
