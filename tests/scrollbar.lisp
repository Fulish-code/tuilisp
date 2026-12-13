;;;; tests/scrollbar.lisp
;;;;
;;;; Ported from ratatui-widgets/src/scrollbar.rs. The expected strings are written with @ for the
;;;; full block of the default thumb and = for the double horizontal line of the default track.

(in-package #:tuilisp/tests)

(def-suite scrollbar :in tuilisp)
(in-suite scrollbar)

(defun unblock (string)
  "STRING with @ turned into the full block and = into the double horizontal line."
  (map 'string (lambda (char)
                 (case char
                   (#\@ (code-char #x2588))
                   (#\= (code-char #x2550))
                   (t char)))
       string))

(defun no-arrows ()
  (make-scrollbar :horizontal-top :begin-symbol nil :end-symbol nil :track-symbol "-"
                                  :thumb-symbol "#"))

(defun one-row-case (scrollbar expected content-length position &key (viewport 0) background)
  "Render SCROLLBAR for a row as wide as EXPECTED and compare it with it."
  (let* ((expected (unblock expected))
         (buffer (buffer (rect 0 0 (string-width expected) 1)))
         (state (make-scrollbar-state content-length :position position
                                                     :viewport-content-length viewport)))
    (when background
      (render (make-string (string-width expected) :initial-element #\-) (buffer-area buffer)
              buffer))
    (render-stateful scrollbar (buffer-area buffer) buffer state)
    (assert-buffer= (buffer-from-lines (list expected)) buffer)))

(defun cases (scrollbar content-length expected-by-position &rest keys)
  (loop for (position expected) in expected-by-position
        do (apply #'one-row-case scrollbar expected content-length position keys)))

;;; Strings

(test scroll-direction-strings
  (is (string= "Forward" (scroll-direction-string :forward)))
  (is (string= "Backward" (scroll-direction-string :backward)))
  (is (eq :forward (parse-scroll-direction "Forward")))
  (is (eq :backward (parse-scroll-direction "Backward")))
  (is (null (parse-scroll-direction ""))))

(test scrollbar-orientation-strings
  (is (string= "VerticalRight" (scrollbar-orientation-string :vertical-right)))
  (is (string= "VerticalLeft" (scrollbar-orientation-string :vertical-left)))
  (is (string= "HorizontalBottom" (scrollbar-orientation-string :horizontal-bottom)))
  (is (string= "HorizontalTop" (scrollbar-orientation-string :horizontal-top)))
  (is (eq :vertical-right (parse-scrollbar-orientation "VerticalRight")))
  (is (eq :vertical-left (parse-scrollbar-orientation "VerticalLeft")))
  (is (eq :horizontal-bottom (parse-scrollbar-orientation "HorizontalBottom")))
  (is (eq :horizontal-top (parse-scrollbar-orientation "HorizontalTop")))
  (is (null (parse-scrollbar-orientation "")))
  (is (scrollbar-orientation-vertical-p :vertical-left))
  (is (not (scrollbar-orientation-vertical-p :horizontal-top)))
  (is (scrollbar-orientation-horizontal-p :horizontal-bottom))
  (is (not (scrollbar-orientation-horizontal-p :vertical-right))))

;;; State

(test scrollbar-state-moves
  (let ((state (make-scrollbar-state 3)))
    (scrollbar-state-prev state)
    (is (= 0 (scrollbar-state-position state)))
    (scrollbar-state-next state)
    (scrollbar-state-next state)
    (scrollbar-state-next state)
    (is (= 2 (scrollbar-state-position state)))
    (scrollbar-state-first state)
    (is (= 0 (scrollbar-state-position state)))
    (scrollbar-state-last state)
    (is (= 2 (scrollbar-state-position state)))
    (scrollbar-state-scroll state :backward)
    (is (= 1 (scrollbar-state-position state)))
    (scrollbar-state-scroll state :forward)
    (is (= 2 (scrollbar-state-position state))))
  (let ((state (make-scrollbar-state 0)))
    (scrollbar-state-last state)
    (scrollbar-state-next state)
    (is (= 0 (scrollbar-state-position state)))))

(test scrollbar-state-slots
  (let ((state (make-scrollbar-state 10 :position 4 :viewport-content-length 2)))
    (is (= 10 (scrollbar-state-content-length state)))
    (is (= 4 (scrollbar-state-position state)))
    (is (= 2 (scrollbar-state-viewport-content-length state)))
    (setf (scrollbar-state-position state) 7)
    (is (= 7 (scrollbar-state-position (copy-scrollbar-state state))))
    (is (string= "#<SCROLLBAR-STATE content-length=10 position=7 viewport-content-length=2>"
                 (prin1-to-string state)))))

;;; Rendering

(test render-scrollbar-simplest
  (cases (no-arrows) 2 '((0 "#-") (1 "-#"))))

(test render-scrollbar-simple
  (cases (no-arrows) 10 '((0 "#####-----") (1 "-#####----") (2 "-#####----") (3 "--#####---")
                          (4 "--#####---") (5 "---#####--") (6 "---#####--") (7 "----#####-")
                          (8 "----#####-") (9 "-----#####"))))

(test render-scrollbar-nobar
  (cases (no-arrows) 0 '((0 "          "))))

(test render-scrollbar-fullbar
  (one-row-case (no-arrows) "##########" 1 0)
  (one-row-case (no-arrows) "#########-" 2 0)
  (one-row-case (no-arrows) "-#########" 2 1))

(test render-scrollbar-without-symbols
  (cases (make-scrollbar :horizontal-bottom :begin-symbol nil :end-symbol nil) 10
         '((0 "@@@@@=====") (1 "=@@@@@====") (2 "=@@@@@====") (3 "==@@@@@===") (4 "==@@@@@===")
           (5 "===@@@@@==") (6 "===@@@@@==") (7 "====@@@@@=") (8 "====@@@@@=") (9 "=====@@@@@")
           (100 "=====@@@@@"))))

(test render-scrollbar-without-track-symbols
  (cases (make-scrollbar :horizontal-bottom :track-symbol nil :begin-symbol nil :end-symbol nil) 10
         '((0 "@@@@@     ") (1 " @@@@@    ") (2 " @@@@@    ") (3 "  @@@@@   ") (4 "  @@@@@   ")
           (5 "   @@@@@  ") (6 "   @@@@@  ") (7 "    @@@@@ ") (8 "    @@@@@ ") (9 "     @@@@@")
           (100 "     @@@@@"))))

(test render-scrollbar-without-track-symbols-over-content
  (cases (make-scrollbar :horizontal-bottom :track-symbol nil :begin-symbol nil :end-symbol nil) 10
         '((0 "@@@@@-----") (1 "-@@@@@----") (2 "-@@@@@----") (3 "--@@@@@---") (4 "--@@@@@---")
           (5 "---@@@@@--") (6 "---@@@@@--") (7 "----@@@@@-") (8 "----@@@@@-") (9 "-----@@@@@")
           (100 "-----@@@@@"))
         :background t))

(defun with-arrows ()
  (make-scrollbar :horizontal-top :begin-symbol "<" :end-symbol ">" :track-symbol "-"
                                  :thumb-symbol "#"))

(defparameter *arrow-cases*
  '((0 "<####---->") (1 "<####---->") (2 "<-####--->") (3 "<-####--->") (4 "<--####-->")
    (5 "<--####-->") (6 "<---####->") (7 "<---####->") (8 "<---####->") (9 "<----####>")
    (10 "<----####>") (15 "<----####>") (500 "<----####>")))

(test render-scrollbar-with-symbols
  (cases (with-arrows) 10 *arrow-cases*))

(defparameter *double-track-cases*
  '((0 "@@@@@=====") (1 "=@@@@@====") (2 "=@@@@@====") (3 "==@@@@@===") (4 "==@@@@@===")
    (5 "===@@@@@==") (6 "===@@@@@==") (7 "====@@@@@=") (8 "====@@@@@=") (9 "=====@@@@@")
    (100 "=====@@@@@")))

(test render-scrollbar-horizontal-bottom-and-top
  (dolist (orientation '(:horizontal-bottom :horizontal-top))
    (loop for (position expected) in *double-track-cases*
          do (let* ((expected (unblock expected))
                    (size (string-width expected))
                    (buffer (buffer (rect 0 0 size 2)))
                    (state (make-scrollbar-state 10 :position position))
                    (empty (make-string size :initial-element #\Space)))
               (render-stateful (make-scrollbar orientation :begin-symbol nil :end-symbol nil)
                                (buffer-area buffer) buffer state)
               (assert-buffer= (buffer-from-lines (if (eq orientation :horizontal-bottom)
                                                      (list empty expected)
                                                      (list expected empty)))
                               buffer)))))

(test render-scrollbar-vertical-left-and-right
  (dolist (orientation '(:vertical-left :vertical-right))
    (loop for (position expected) in *arrow-cases*
          do (let* ((size (length expected))
                    (buffer (buffer (rect 0 0 5 size)))
                    (state (make-scrollbar-state 10 :position position)))
               (render-stateful (make-scrollbar orientation :begin-symbol "<" :end-symbol ">"
                                                            :track-symbol "-" :thumb-symbol "#")
                                (buffer-area buffer) buffer state)
               (assert-buffer= (buffer-from-lines
                                (map 'list (lambda (char)
                                             (if (eq orientation :vertical-left)
                                                 (format nil "~C    " char)
                                                 (format nil "    ~C" char)))
                                     expected))
                               buffer)))))

(test custom-viewport-length
  (cases (no-arrows) 10 '((0 "##--------") (1 "-##-------") (2 "--##------") (3 "---##-----")
                          (4 "----##----") (5 "-----##---") (6 "-----##---") (7 "------##--")
                          (8 "-------##-") (9 "--------##") (10 "--------##"))
         :viewport 2))

(test thumb-visible-on-very-small-track
  (cases (no-arrows) 100 '((0 "#----") (10 "#----") (20 "-#---") (30 "-#---") (40 "--#--")
                           (50 "--#--") (60 "---#-") (70 "---#-") (80 "----#") (90 "----#")
                           (100 "----#"))
         :viewport 2))

(test do-not-render-with-empty-area
  (do-cases ((width height)
             (10 0)
             (0 10))
    (let ((buffer (buffer (rect 0 0 10 10)))
          (state (make-scrollbar-state 10)))
      (render-stateful (make-scrollbar :vertical-right :begin-symbol "<" :end-symbol ">"
                                                       :track-symbol "-" :thumb-symbol "#")
                       (rect 0 0 width height) buffer state)
      (assert-buffer= (buffer (rect 0 0 10 10)) buffer))))

(test render-in-minimal-buffer
  (dolist (orientation '(:vertical-left :vertical-right :horizontal-top :horizontal-bottom))
    (let ((buffer (buffer (rect 0 0 1 1)))
          (state (make-scrollbar-state 10 :position 5)))
      ;; this does not fail, even if the buffer is too small to render the scrollbar
      (render-stateful (make-scrollbar orientation) (buffer-area buffer) buffer state)
      (assert-buffer= (lines-buffer " ") buffer))))

(test render-in-zero-size-buffer
  (dolist (orientation '(:vertical-left :vertical-right :horizontal-top :horizontal-bottom))
    (let ((buffer (buffer (rect-zero)))
          (state (make-scrollbar-state 10 :position 5)))
      (render-stateful (make-scrollbar orientation) (buffer-area buffer) buffer state)
      (is (rect-empty-p (buffer-area buffer))))))

(test part-lengths-returns-zeros-when-track-length-is-zero
  (do-cases ((orientation area)
             (:horizontal-top (rect 0 0 2 1))
             (:horizontal-top (rect 0 0 1 1))
             (:vertical-left (rect 0 0 1 2))
             (:vertical-left (rect 0 0 1 1)))
    (let ((scrollbar (make-scrollbar orientation :begin-symbol "<" :end-symbol ">"
                                                 :track-symbol "-" :thumb-symbol "#"))
          (state (make-scrollbar-state 10 :position 5 :viewport-content-length 2)))
      (is (equal '(0 0 0) (multiple-value-list (scrollbar-part-lengths scrollbar area state)))))))

(test part-lengths-returns-zeros-when-area-dimension-is-zero-even-without-arrows
  (let ((scrollbar (no-arrows))
        (state (make-scrollbar-state 10 :position 3 :viewport-content-length 2)))
    (is (equal '(0 0 0) (multiple-value-list
                         (scrollbar-part-lengths scrollbar (rect 0 0 0 1) state))))))

(test thumb-stays-within-track-for-large-thumb-at-end
  (let ((scrollbar (make-scrollbar :vertical-right))
        (state (make-scrollbar-state 9 :position 8)))
    ;; height 24 minus the two arrow heads leaves a track of 22
    (multiple-value-bind (start thumb-length end)
        (scrollbar-part-lengths scrollbar (rect 0 0 1 24) state)
      (is (<= (+ start thumb-length) 22) "thumb overruns the track: ~D + ~D" start thumb-length)
      (is (= 22 (+ start thumb-length end)) "parts must sum to the track length"))))

(test render-scrollbar-keeps-end-symbol-for-large-thumb
  (one-row-case (with-arrows) "<-----#################>" 9 8))

;;; Things Ratatui does not test

(test scrollbar-with-symbols-and-styles
  (let* ((scrollbar (make-scrollbar :vertical-right :style (style :fg :red)
                                                    :thumb-style (style :fg :blue)))
         (horizontal (scrollbar-with scrollbar :orientation :horizontal-top)))
    (is (equalp (style :fg :red) (scrollbar-track-style scrollbar)))
    (is (equalp (style :fg :blue) (scrollbar-thumb-style scrollbar)))
    (is (string= (scrollbar-set-begin +scrollbar-double-horizontal+)
                 (scrollbar-begin-symbol horizontal)))
    (is (string= (scrollbar-set-track +scrollbar-double-horizontal+)
                 (scrollbar-track-symbol horizontal)))
    ;; the symbols that are not drawn stay that way when the orientation changes
    (is (null (scrollbar-track-symbol
               (scrollbar-with (scrollbar-with scrollbar :track-symbol nil)
                               :symbols +scrollbar-vertical+))))
    (is (string= (scrollbar-set-begin +scrollbar-vertical+)
                 (scrollbar-begin-symbol (scrollbar-with scrollbar :symbols +scrollbar-vertical+))))
    (let ((restyled (scrollbar-with scrollbar :style (style :bg :green))))
      (is (every (lambda (accessor) (equalp (style :bg :green) (funcall accessor restyled)))
                 (list #'scrollbar-thumb-style #'scrollbar-track-style #'scrollbar-begin-style
                       #'scrollbar-end-style))))
    (is (equalp (style :fg :red) (style-of (red (make-scrollbar)))))))

(test scrollbar-draws-with-styles
  (let ((buffer (buffer (rect 0 0 4 1)))
        (state (make-scrollbar-state 1)))
    (render-stateful (make-scrollbar :horizontal-top :begin-symbol "<" :end-symbol ">"
                                                     :track-symbol "-" :thumb-symbol "#"
                                                     :thumb-style (style :fg :red)
                                                     :begin-style (style :fg :blue))
                     (buffer-area buffer) buffer state)
    (assert-buffer= (buffer-from-lines (list (line (list (blue "<") (red "##") ">"))))
                    buffer)))
