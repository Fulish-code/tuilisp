;;;; tests/symbols.lisp
;;;;
;;;; Ported from ratatui-core/src/symbols/{border,line,marker,merge}.rs. The Rust tests print
;;;; the sets with indoc!; here each picture is a list of lines.

(in-package #:tuilisp/tests)

(def-suite symbols :in tuilisp)
(in-suite symbols)

(defun join-picture (&rest lines)
  (format nil "~{~A~^~%~}" lines))

;;; Line sets

(defun render-line-set (set)
  (join-picture
   (u (line-set-top-left set) (line-set-horizontal set) (line-set-horizontal-down set)
      (line-set-top-right set))
   (u (line-set-vertical set) " " (line-set-vertical set) (line-set-vertical set))
   (u (line-set-vertical-right set) (line-set-horizontal set) (line-set-cross set)
      (line-set-vertical-left set))
   (u (line-set-bottom-left set) (line-set-horizontal set) (line-set-horizontal-up set)
      (line-set-bottom-right set))))

(test line-set-normal
  (is (string= (join-picture (u #x250C #x2500 #x252C #x2510) (u #x2502 " " #x2502 #x2502) (u #x251C #x2500 #x253C #x2524) (u #x2514 #x2500 #x2534 #x2518)) (render-line-set +line-normal+))))

(test line-set-rounded
  (is (string= (join-picture (u #x256D #x2500 #x252C #x256E) (u #x2502 " " #x2502 #x2502) (u #x251C #x2500 #x253C #x2524) (u #x2570 #x2500 #x2534 #x256F)) (render-line-set +line-rounded+))))

(test line-set-double
  (is (string= (join-picture (u #x2554 #x2550 #x2566 #x2557) (u #x2551 " " #x2551 #x2551) (u #x2560 #x2550 #x256C #x2563) (u #x255A #x2550 #x2569 #x255D)) (render-line-set +line-double+))))

(test line-set-thick
  (is (string= (join-picture (u #x250F #x2501 #x2533 #x2513) (u #x2503 " " #x2503 #x2503) (u #x2523 #x2501 #x254B #x252B) (u #x2517 #x2501 #x253B #x251B)) (render-line-set +line-thick+))))

(test line-set-dashed
  ;; not tested by Ratatui: the dashed sets take the corners of the normal and thick sets
  (is (string= (join-picture (u #x250C #x254C #x252C #x2510) (u #x254E " " #x254E #x254E) (u #x251C #x254C #x253C #x2524) (u #x2514 #x254C #x2534 #x2518)) (render-line-set +line-light-double-dashed+)))
  (is (string= (join-picture (u #x250F #x254D #x2533 #x2513) (u #x254F " " #x254F #x254F) (u #x2523 #x254D #x254B #x252B) (u #x2517 #x254D #x253B #x251B)) (render-line-set +line-heavy-double-dashed+)))
  (is (string= (join-picture (u #x250C #x2504 #x252C #x2510) (u #x2506 " " #x2506 #x2506) (u #x251C #x2504 #x253C #x2524) (u #x2514 #x2504 #x2534 #x2518)) (render-line-set +line-light-triple-dashed+)))
  (is (string= (join-picture (u #x250C #x2508 #x252C #x2510) (u #x250A " " #x250A #x250A) (u #x251C #x2508 #x253C #x2524) (u #x2514 #x2508 #x2534 #x2518))
               (render-line-set +line-light-quadruple-dashed+))))

;;; Border sets

(defun render-border-set (set)
  (join-picture
   (u (rep #x2591 6))
   (u (u #x2591) (border-set-top-left set) (border-set-horizontal-top set)
      (border-set-horizontal-top set) (border-set-top-right set) (u #x2591))
   (u (u #x2591) (border-set-vertical-left set) (u #x2591 #x2591) (border-set-vertical-right set) (u #x2591))
   (u (u #x2591) (border-set-vertical-left set) (u #x2591 #x2591) (border-set-vertical-right set) (u #x2591))
   (u (u #x2591) (border-set-bottom-left set) (border-set-horizontal-bottom set)
      (border-set-horizontal-bottom set) (border-set-bottom-right set) (u #x2591))
   (u (rep #x2591 6))))

(defmacro define-border-set-test (name set &rest picture)
  `(test ,name
     (is (string= (join-picture (u (rep #x2591 6)) ,@picture (u (rep #x2591 6))) (render-border-set ,set)))))

(test border-set-default
  (is (equalp +border-plain+ (border-set))))

(test border-set-from-line-set
  (let ((set (border-set-from-line-set
              (make-line-set "e" "f" "b" "a" "d" "c" "g" "h" "i" "j" "k"))))
    (is (equalp (border-set :top-left "a" :top-right "b" :bottom-left "c" :bottom-right "d"
                            :vertical-left "e" :vertical-right "e"
                            :horizontal-bottom "f" :horizontal-top "f")
                set))))

(test border-set-keywords-replace-single-symbols
  (let ((set (border-set :top-left "x")))
    (is (string= "x" (border-set-top-left set)))
    (is (string= (border-set-top-right +border-plain+) (border-set-top-right set)))))

(define-border-set-test border-plain +border-plain+ (u #x2591 #x250C #x2500 #x2500 #x2510 #x2591) (u #x2591 #x2502 #x2591 #x2591 #x2502 #x2591) (u #x2591 #x2502 #x2591 #x2591 #x2502 #x2591) (u #x2591 #x2514 #x2500 #x2500 #x2518 #x2591))
(define-border-set-test border-rounded +border-rounded+ (u #x2591 #x256D #x2500 #x2500 #x256E #x2591) (u #x2591 #x2502 #x2591 #x2591 #x2502 #x2591) (u #x2591 #x2502 #x2591 #x2591 #x2502 #x2591) (u #x2591 #x2570 #x2500 #x2500 #x256F #x2591))
(define-border-set-test border-double +border-double+ (u #x2591 #x2554 #x2550 #x2550 #x2557 #x2591) (u #x2591 #x2551 #x2591 #x2591 #x2551 #x2591) (u #x2591 #x2551 #x2591 #x2591 #x2551 #x2591) (u #x2591 #x255A #x2550 #x2550 #x255D #x2591))
(define-border-set-test border-thick +border-thick+ (u #x2591 #x250F #x2501 #x2501 #x2513 #x2591) (u #x2591 #x2503 #x2591 #x2591 #x2503 #x2591) (u #x2591 #x2503 #x2591 #x2591 #x2503 #x2591) (u #x2591 #x2517 #x2501 #x2501 #x251B #x2591))
(define-border-set-test border-light-double-dashed +border-light-double-dashed+
  (u #x2591 #x250C #x254C #x254C #x2510 #x2591) (u #x2591 #x254E #x2591 #x2591 #x254E #x2591) (u #x2591 #x254E #x2591 #x2591 #x254E #x2591) (u #x2591 #x2514 #x254C #x254C #x2518 #x2591))
(define-border-set-test border-heavy-double-dashed +border-heavy-double-dashed+
  (u #x2591 #x250F #x254D #x254D #x2513 #x2591) (u #x2591 #x254F #x2591 #x2591 #x254F #x2591) (u #x2591 #x254F #x2591 #x2591 #x254F #x2591) (u #x2591 #x2517 #x254D #x254D #x251B #x2591))
(define-border-set-test border-light-triple-dashed +border-light-triple-dashed+
  (u #x2591 #x250C #x2504 #x2504 #x2510 #x2591) (u #x2591 #x2506 #x2591 #x2591 #x2506 #x2591) (u #x2591 #x2506 #x2591 #x2591 #x2506 #x2591) (u #x2591 #x2514 #x2504 #x2504 #x2518 #x2591))
(define-border-set-test border-heavy-triple-dashed +border-heavy-triple-dashed+
  (u #x2591 #x250F #x2505 #x2505 #x2513 #x2591) (u #x2591 #x2507 #x2591 #x2591 #x2507 #x2591) (u #x2591 #x2507 #x2591 #x2591 #x2507 #x2591) (u #x2591 #x2517 #x2505 #x2505 #x251B #x2591))
(define-border-set-test border-light-quadruple-dashed +border-light-quadruple-dashed+
  (u #x2591 #x250C #x2508 #x2508 #x2510 #x2591) (u #x2591 #x250A #x2591 #x2591 #x250A #x2591) (u #x2591 #x250A #x2591 #x2591 #x250A #x2591) (u #x2591 #x2514 #x2508 #x2508 #x2518 #x2591))
(define-border-set-test border-heavy-quadruple-dashed +border-heavy-quadruple-dashed+
  (u #x2591 #x250F #x2509 #x2509 #x2513 #x2591) (u #x2591 #x250B #x2591 #x2591 #x250B #x2591) (u #x2591 #x250B #x2591 #x2591 #x250B #x2591) (u #x2591 #x2517 #x2509 #x2509 #x251B #x2591))
(define-border-set-test border-quadrant-outside +border-quadrant-outside+
  (u #x2591 #x259B #x2580 #x2580 #x259C #x2591) (u #x2591 #x258C #x2591 #x2591 #x2590 #x2591) (u #x2591 #x258C #x2591 #x2591 #x2590 #x2591) (u #x2591 #x2599 #x2584 #x2584 #x259F #x2591))
(define-border-set-test border-quadrant-inside +border-quadrant-inside+
  (u #x2591 #x2597 #x2584 #x2584 #x2596 #x2591) (u #x2591 #x2590 #x2591 #x2591 #x258C #x2591) (u #x2591 #x2590 #x2591 #x2591 #x258C #x2591) (u #x2591 #x259D #x2580 #x2580 #x2598 #x2591))
(define-border-set-test border-one-eighth-wide +border-one-eighth-wide+
  (u #x2591 (rep #x2581 4) #x2591) (u #x2591 #x258F #x2591 #x2591 #x2595 #x2591) (u #x2591 #x258F #x2591 #x2591 #x2595 #x2591) (u #x2591 (rep #x2594 4) #x2591))
(define-border-set-test border-one-eighth-tall +border-one-eighth-tall+
  (u #x2591 #x2595 #x2594 #x2594 #x258F #x2591) (u #x2591 #x2595 #x2591 #x2591 #x258F #x2591) (u #x2591 #x2595 #x2591 #x2591 #x258F #x2591) (u #x2591 #x2595 #x2581 #x2581 #x258F #x2591))
(define-border-set-test border-proportional-wide +border-proportional-wide+
  (u #x2591 (rep #x2584 4) #x2591) (u #x2591 #x2588 #x2591 #x2591 #x2588 #x2591) (u #x2591 #x2588 #x2591 #x2591 #x2588 #x2591) (u #x2591 (rep #x2580 4) #x2591))
(define-border-set-test border-proportional-tall +border-proportional-tall+
  (u #x2591 #x2588 #x2580 #x2580 #x2588 #x2591) (u #x2591 #x2588 #x2591 #x2591 #x2588 #x2591) (u #x2591 #x2588 #x2591 #x2591 #x2588 #x2591) (u #x2591 #x2588 #x2584 #x2584 #x2588 #x2591))
(define-border-set-test border-full +border-full+ (u #x2591 (rep #x2588 4) #x2591) (u #x2591 #x2588 #x2591 #x2591 #x2588 #x2591) (u #x2591 #x2588 #x2591 #x2591 #x2588 #x2591) (u #x2591 (rep #x2588 4) #x2591))
(define-border-set-test border-empty +border-empty+ (u #x2591 "    " #x2591) (u #x2591 " " #x2591 #x2591 " " #x2591) (u #x2591 " " #x2591 #x2591 " " #x2591) (u #x2591 "    " #x2591))

;;; Other symbols (no tests in Ratatui: checked against the Rust constants)

(test bar-and-block-sets
  (is (string= (u #x2588) (level-set-full +bar-nine-levels+)))
  (is (string= (u #x2587) (level-set-seven-eighths +bar-nine-levels+)))
  (is (string= (u #x2581) (level-set-one-eighth +bar-nine-levels+)))
  (is (string= " " (level-set-empty +bar-nine-levels+)))
  (is (string= (u #x2584) (level-set-three-quarters +bar-three-levels+)))
  (is (string= " " (level-set-one-eighth +bar-three-levels+)))
  (is (string= (u #x2589) (level-set-seven-eighths +block-nine-levels+)))
  (is (string= (u #x258C) (level-set-five-eighths +block-three-levels+)))
  (is (string= (u #x258F) (level-set-one-eighth +block-nine-levels+))))

(test shades-half-blocks-and-dot
  (is (equal (list (u #x2591) (u #x2592) (u #x2593) (u #x2588) " ")
             (list +shade-light+ +shade-medium+ +shade-dark+ +shade-full+ +shade-empty+)))
  (is (equal (list (code-char #x2580) (code-char #x2584) (code-char #x2588))
             (list +half-block-upper+ +half-block-lower+ +half-block-full+)))
  (is (string= (u #x2022) +dot+)))

(test pixel-tables
  (is (= 256 (length +braille+)))
  (is (= #x2800 (char-code (svref +braille+ 0))))
  (is (= #x283F (char-code (svref +braille+ 63))))
  (is (= #x28FF (char-code (svref +braille+ 255))))
  (is (equal (list #\Space (code-char #x2598) (code-char #x259D) (code-char #x2580))
             (list (svref +quadrants+ 0) (svref +quadrants+ 1) (svref +quadrants+ 2)
                   (svref +quadrants+ 3))))
  (is (= 16 (length +quadrants+)))
  (is (char= (code-char #x2588) (svref +quadrants+ 15)))
  (is (= 64 (length +sextants+)))
  (is (char= (code-char #x1FB00) (svref +sextants+ 1)))
  (is (char= (code-char #x258C) (svref +sextants+ 21)))
  (is (char= (code-char #x2588) (svref +sextants+ 63)))
  (is (= 256 (length +octants+)))
  (is (char= (code-char #x1CEA8) (svref +octants+ 1)))
  (is (char= (code-char #x2588) (svref +octants+ 255))))

(test scrollbar-sets
  (is (string= (u #x2551) (scrollbar-set-track +scrollbar-double-vertical+)))
  (is (string= (u #x25B2) (scrollbar-set-begin +scrollbar-double-vertical+)))
  (is (string= (u #x25BA) (scrollbar-set-end +scrollbar-double-horizontal+)))
  (is (string= (u #x2502) (scrollbar-set-track +scrollbar-vertical+)))
  (is (string= (u #x2193) (scrollbar-set-end +scrollbar-vertical+)))
  (is (string= (u #x2190) (scrollbar-set-begin +scrollbar-horizontal+)))
  (is (string= (u #x2588) (scrollbar-set-thumb +scrollbar-horizontal+))))

;;; Markers

(test marker-tostring
  (is (string= "Dot" (marker-string :dot)))
  (is (string= "Block" (marker-string :block)))
  (is (string= "Bar" (marker-string :bar)))
  (is (string= "Braille" (marker-string :braille)))
  (is (string= "Custom" (marker-string (list :custom #\+))))
  (is (string= "HalfBlock" (marker-string :half-block))))

(test marker-from-str
  (is (eq :dot (parse-marker "Dot")))
  (is (eq :block (parse-marker "Block")))
  (is (eq :bar (parse-marker "Bar")))
  (is (eq :braille (parse-marker "Braille")))
  (is (eq :octant (parse-marker "Octant")))
  (is (null (parse-marker "")))
  (is (null (parse-marker "Custom"))))

;;; Merging border symbols

(defparameter *all-border-symbols*
  (append (mapcar (lambda (entry) (string (code-char (first entry)))) tuilisp::*border-symbol-table*)
          (list " " "a" "b"))
  "Every box-drawing character that Ratatui merges, and three that it does not.")

(test replace-merge-strategy
  (is (= 128 (length *all-border-symbols*)))
  (dolist (a *all-border-symbols*)
    (dolist (b *all-border-symbols*)
      (is (string= b (merge-symbols :replace a b))))))

(defmacro define-merge-test (name strategy &rest cases)
  "Each case is (PREV NEXT EXPECTED)."
  `(test ,name
     ,@(loop for (prev next expected) in cases
             collect `(is (string= ,expected (merge-symbols ,strategy ,prev ,next))
                          "~A merged with ~A with ~S" ,prev ,next ,strategy))))

(define-merge-test exact-merge-strategy :exact
  ((u #x2506) (u #x2500) (u #x2500)) ((u #x250F) (u #x2506) (u #x2506)) ((u #x254E) (u #x2509) (u #x2509)) ((u #x254E) (u #x2509) (u #x2509)) ((u #x250B) (u #x250B) (u #x250B)) ((u #x2577) (u #x2576) (u #x250C))
  ((u #x256D) (u #x250C) (u #x250C)) ((u #x2502) (u #x2515) (u #x251D)) ((u #x250F) (u #x2502) (u #x251D)) ((u #x2502) (u #x250F) (u #x2522)) ((u #x257D) (u #x2515) (u #x2522)) ((u #x2502) (u #x2500) (u #x253C))
  ((u #x2518) (u #x250C) (u #x253C)) ((u #x2535) (u #x251D) (u #x253F)) ((u #x2502) (u #x2501) (u #x253F)) ((u #x2535) (u #x255E) (u #x255E)) (" " (u #x2560) " ") ((u #x2560) " " " ")
  ((u #x254E) (u #x2567) (u #x2567)) ((u #x255B) (u #x2552) (u #x256A)) ((u #x2502) (u #x2550) (u #x256A)) ((u #x2564) (u #x2567) (u #x256A)) ((u #x2561) (u #x255E) (u #x256A)) ((u #x250C) (u #x256D) (u #x256D))
  ((u #x2518) (u #x256D) (u #x256D)) ((u #x250C) "a" "a") ("a" (u #x256D) "a") ("a" "b" "b"))

(define-merge-test fuzzy-merge-strategy :fuzzy
  ((u #x2504) (u #x2574) (u #x2500)) ((u #x2502) (u #x2506) (u #x2506)) (" " (u #x2509) " ") ((u #x250B) (u #x250B) (u #x250B)) ((u #x2577) (u #x2576) (u #x250C)) ((u #x256D) (u #x250C) (u #x250C))
  ((u #x2502) (u #x2515) (u #x251D)) ((u #x250F) (u #x2502) (u #x251D)) ((u #x250F) (u #x2506) (u #x251D)) ((u #x2502) (u #x250F) (u #x2522)) ((u #x257D) (u #x2515) (u #x2522)) ((u #x2502) (u #x2500) (u #x253C))
  ((u #x2506) (u #x2500) (u #x253C)) ((u #x2518) (u #x250C) (u #x253C)) ((u #x2518) (u #x256D) (u #x253C)) ((u #x254E) (u #x2509) (u #x253F)) (" " (u #x2560) " ") ((u #x2560) " " " ")
  ((u #x2535) (u #x255E) (u #x256A)) ((u #x255B) (u #x2552) (u #x256A)) ((u #x2502) (u #x2550) (u #x256A)) ((u #x2564) (u #x2567) (u #x256A)) ((u #x2561) (u #x255E) (u #x256A)) ((u #x254E) (u #x2567) (u #x256A))
  ((u #x250C) (u #x256D) (u #x256D)) ((u #x250C) "a" "a") ("a" (u #x256D) "a") ("a" "b" "b"))

(test merge-strategy-type
  (signals type-error (merge-symbols :other "a" "b")))
