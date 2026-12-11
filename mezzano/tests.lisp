;;;; mezzano/tests.lisp
;;;;
;;;; Tests that need a Mezzano window system: they open real windows, draw into them and feed
;;;; them compositor events. Run them inside Mezzano with tools/mezzano/run-mezzano-tests.lisp.

(defpackage #:tuilisp-mezzano/vm-tests
  (:use #:cl #:fiveam #:tuilisp)
  (:export #:run-tests #:width-report))

(in-package #:tuilisp-mezzano/vm-tests)

(def-suite mezzano-vm)
(in-suite mezzano-vm)

(defun run-tests ()
  (run! 'mezzano-vm))

;;; Helpers

(defmacro with-backend ((backend source &rest options) &body body)
  "Run BODY with a backend and an event source on a window that is closed afterwards."
  `(let* ((,backend (tuilisp-mezzano:make-mezzano-backend ,@options))
          (,source (tuilisp-mezzano:make-mezzano-event-source ,backend)))
     (declare (ignorable ,source))
     (unwind-protect (progn ,@body)
       (restore-terminal ,backend))))

(defun send (backend event)
  (mezzano.sync:mailbox-send event (tuilisp-mezzano::mezzano-backend-fifo backend)))

(defun events (source &optional (wait 0.3))
  "Every event that SOURCE delivers until it has been quiet for WAIT seconds."
  (loop for event = (poll-event source wait)
        while event collect event))

(defun pixel (backend x y)
  (mezzano.gui:surface-pixel (tuilisp-mezzano::mezzano-backend-framebuffer backend) x y))

(defun cell-pixel (backend column row dx dy)
  "The pixel DX, DY into the cell at COLUMN, ROW."
  (pixel backend
         (+ (tuilisp-mezzano::mezzano-backend-left backend)
            (* column (tuilisp-mezzano::mezzano-backend-cell-width backend)) dx)
         (+ (tuilisp-mezzano::mezzano-backend-top backend)
            (* row (tuilisp-mezzano::mezzano-backend-cell-height backend)) dy)))

(defun styled-cell (symbol &rest style)
  (let ((cell (cell symbol)))
    (cell-set-style cell (apply #'style style))
    cell))

(defun cell-has-glyph-p (backend column row background)
  "True if some pixel of the cell at COLUMN, ROW is not BACKGROUND."
  (let ((width (tuilisp-mezzano::mezzano-backend-cell-width backend))
        (height (tuilisp-mezzano::mezzano-backend-cell-height backend)))
    (loop for dy below height
            thereis (loop for dx below width
                            thereis (/= background (cell-pixel backend column row dx dy))))))

;;; Keys

(test mezzano-key-characters
  (flet ((key (char &rest modifiers)
           (multiple-value-list (tuilisp-mezzano:translate-key char modifiers))))
    (is (equal (list :up 0) (key #\Up-Arrow)))
    (is (equal (list :down 0) (key #\Down-Arrow)))
    (is (equal (list :page-down 0) (key #\Page-Down)))
    (is (equal (list :escape 0) (key #\Esc)))
    (is (equal (list :enter 0) (key #\Newline)))
    (is (equal (list :enter 0) (key #\KP-Enter)))
    (is (equal (list :delete 0) (key #\Delete)))
    (is (equal (list :backspace 0) (key #\Backspace)))
    (is (equal (list (list :f 5) 0) (key #\F5)))
    (is (equal (list (list :f 12) 0) (key #\F12)))
    (is (equal (list #\5 0) (key #\KP-5)))
    (is (equal (list :backtab (key-modifiers :shift)) (key #\Tab :shift)))
    (is (equal (list :left (key-modifiers :alt :control)) (key #\Left-Arrow :meta :control)))
    ;; keys that are not input
    (is (equal (list nil) (key #\Menu)))
    (is (equal (list nil) (key #\Print-Screen)))
    ;; text of any script, whether or not the implementation calls it graphic
    (is (equal (list (code-char #x4E2D) 0) (key (code-char #x4E2D))))))

;;; The backend

(test backend-size-and-window-size
  (with-backend (backend source :columns 30 :rows 8)
    (is (equalp (size 30 8) (backend-size backend)))
    (multiple-value-bind (cells pixels) (window-size backend)
      (is (equalp (size 30 8) cells))
      (is (<= (* 30 (size-width (tuilisp-mezzano:mezzano-backend-cell-size backend)))
              (size-width pixels))))))

(test backend-draws-backgrounds-and-glyphs
  (with-backend (backend source :columns 20 :rows 6)
    (let ((black #xFF000000) (red #xFFC86432))
      (backend-draw backend (list (list 3 2 (styled-cell "M" :fg (rgb 255 255 255) :bg (rgb 0 0 0)))
                                  (list 4 2 (styled-cell " " :bg (rgb 200 100 50)))))
      (is (= black (cell-pixel backend 3 2 0 0)))
      (is (cell-has-glyph-p backend 3 2 black))
      (is (= red (cell-pixel backend 4 2 3 3)))
      (is (not (cell-has-glyph-p backend 4 2 red)))
      ;; untouched cells have the default background
      (is (= #xFF1E1E1E (cell-pixel backend 0 0 0 0))))))

(test backend-wide-characters-span-two-cells
  (with-backend (backend source :columns 20 :rows 6)
    (let ((cw (tuilisp-mezzano::mezzano-backend-cell-width backend))
          (ch (tuilisp-mezzano::mezzano-backend-cell-height backend))
          (blue #xFF0000FF))
      (backend-draw backend (list (list 2 1 (styled-cell (string (code-char #x4E2D))
                                                         :fg (rgb 255 255 255) :bg (rgb 0 0 255)))))
      ;; the bottom right corner of the second cell is background, and nothing leaks further
      (is (= blue (cell-pixel backend 3 1 (1- cw) (1- ch))))
      (is (/= blue (cell-pixel backend 4 1 0 (1- ch))))
      (is (cell-has-glyph-p backend 2 1 blue))
      ;; the glyph is clipped to its two cells
      (is (not (cell-has-glyph-p backend 4 1 #xFF1E1E1E))))))

(test backend-modifiers
  (with-backend (backend source :columns 20 :rows 6)
    (let ((white #xFFFFFFFF) (black #xFF000000))
      (backend-draw
       backend
       (list (list 0 0 (styled-cell "M" :fg (rgb 255 255 255) :bg (rgb 0 0 0) :add-modifier :reversed))
             (list 1 0 (styled-cell "M" :fg (rgb 255 255 255) :bg (rgb 0 0 0) :add-modifier :hidden))
             (list 2 0 (styled-cell " " :fg (rgb 255 255 255) :bg (rgb 0 0 0)
                                    :add-modifier :underlined))
             (list 3 0 (styled-cell " " :fg (rgb 255 255 255) :bg (rgb 0 0 0)
                                    :add-modifier :crossed-out))
             (list 4 0 (styled-cell "M" :fg (rgb 255 255 255) :bg (rgb 0 0 0) :add-modifier :bold))
             (list 5 0 (styled-cell "M" :fg (rgb 255 255 255) :bg (rgb 0 0 0) :add-modifier :italic))))
      (is (= white (cell-pixel backend 0 0 0 0)))
      (is (not (cell-has-glyph-p backend 1 0 black)))
      (is (cell-has-glyph-p backend 2 0 black))
      (is (cell-has-glyph-p backend 3 0 black))
      (is (cell-has-glyph-p backend 4 0 black))
      (is (cell-has-glyph-p backend 5 0 black)))))

(test backend-clear
  (with-backend (backend source :columns 10 :rows 4)
    (let ((red #xFFFF0000) (default #xFF1E1E1E))
      (flet ((fill-red ()
               (backend-draw backend (loop for y below 4
                                           append (loop for x below 10
                                                        collect (list x y (styled-cell " " :bg (rgb 255 0 0))))))))
        (fill-red)
        (set-cursor-position backend 4 2)
        (clear-region backend :until-new-line)
        (is (= red (cell-pixel backend 3 2 0 0)))
        (is (= default (cell-pixel backend 4 2 0 0)))
        (is (= default (cell-pixel backend 9 2 0 0)))
        (is (= red (cell-pixel backend 9 1 0 0)))
        (fill-red)
        (clear-region backend :after-cursor)
        (is (= red (cell-pixel backend 3 2 0 0)))
        (is (= default (cell-pixel backend 0 3 0 0)))
        (fill-red)
        (clear backend)
        (is (= default (cell-pixel backend 0 0 0 0)))
        (is (= default (cell-pixel backend 9 3 0 0)))))))

(test backend-cursor
  (with-backend (backend source :columns 10 :rows 4)
    (let ((default #xFF1E1E1E))
      (set-cursor-position backend 2 1)
      (show-cursor backend)
      (flush backend)
      ;; the cursor is a block in the foreground color
      (is (/= default (cell-pixel backend 2 1 0 0)))
      (hide-cursor backend)
      (flush backend)
      (is (= default (cell-pixel backend 2 1 0 0)))
      (show-cursor backend)
      (flush backend)
      (set-cursor-position backend 3 1)
      (flush backend)
      (is (= default (cell-pixel backend 2 1 0 0)))
      (is (/= default (cell-pixel backend 3 1 0 0)))
      (is (equalp (pos 3 1) (cursor-position backend))))))

(test backend-append-lines-scrolls
  (with-backend (backend source :columns 6 :rows 3)
    (backend-draw backend (list (list 0 0 (styled-cell " " :bg (rgb 255 0 0)))
                                (list 0 1 (styled-cell " " :bg (rgb 0 255 0)))
                                (list 0 2 (styled-cell " " :bg (rgb 0 0 255)))))
    (set-cursor-position backend 0 2)
    (append-lines backend 1)
    (is (= #xFF00FF00 (cell-pixel backend 0 0 0 0)))
    (is (= #xFF0000FF (cell-pixel backend 0 1 0 0)))
    (is (= #xFF1E1E1E (cell-pixel backend 0 2 0 0)))))

(test terminal-draws-through-the-backend
  (with-backend (backend source :columns 12 :rows 3)
    (let ((terminal (make-terminal backend)))
      (draw terminal (lambda (frame)
                       (buffer-set-string (frame-buffer frame) 1 1 "Hi"
                                          (style :fg :white :bg :blue))))
      (is (= #xFF2472C8 (cell-pixel backend 1 1 0 0)))
      (is (cell-has-glyph-p backend 1 1 #xFF2472C8))
      (is (= #xFF1E1E1E (cell-pixel backend 5 1 0 0))))))

(test with-mezzano-terminal-closes-the-window
  (let ((closed nil))
    (tuilisp-mezzano:with-mezzano-terminal (terminal :columns 10 :rows 3)
      (setf closed (tuilisp-mezzano:mezzano-backend-window (terminal-backend terminal)))
      (is (equalp (size 10 3) (terminal-size terminal))))
    ;; the compositor takes the window off its list
    (sleep 0.3)
    (is (not (member closed mezzano.gui.compositor::*window-list*))))
  (let ((window nil))
    (ignore-errors
     (tuilisp-mezzano:with-mezzano-terminal (terminal :columns 10 :rows 3)
       (setf window (tuilisp-mezzano:mezzano-backend-window (terminal-backend terminal)))
       (error "boom")))
    (sleep 0.3)
    (is (not (member window mezzano.gui.compositor::*window-list*)))))

;;; Events

(defun key-message (key &key (modifiers '()) releasep (scancode key))
  (make-instance 'mezzano.gui.compositor:key-event
                 :key key :scancode scancode :releasep releasep :modifier-state modifiers))

(test events-keys
  (with-backend (backend source :columns 10 :rows 3)
    (events source)
    (send backend (key-message #\a))
    (send backend (key-message #\a))
    (send backend (key-message #\a :releasep t))
    (send backend (key-message #\c :modifiers '(:control)))
    (send backend (key-message #\Up-Arrow))
    (is (event= (key-event #\a) (poll-event source 1)))
    (is (event= (key-event #\a :kind :repeat) (poll-event source 1)))
    (is (event= (key-event #\a :kind :release) (poll-event source 1)))
    (is (event= (key-event #\c :modifiers :control) (poll-event source 1)))
    (is (event= (key-event :up) (poll-event source 1)))
    (is (null (poll-event source 0)))))

(defun mouse-message (backend column row state change)
  (let ((cw (tuilisp-mezzano::mezzano-backend-cell-width backend))
        (ch (tuilisp-mezzano::mezzano-backend-cell-height backend)))
    (make-instance 'mezzano.gui.compositor:mouse-event
                   :button-state state :button-change change
                   :x-position (+ (tuilisp-mezzano::mezzano-backend-left backend) (* column cw) 2)
                   :y-position (+ (tuilisp-mezzano::mezzano-backend-top backend) (* row ch) 2))))

(test events-mouse
  (with-backend (backend source :columns 20 :rows 6)
    (events source)
    (send backend (mouse-message backend 5 3 0 0))
    (send backend (mouse-message backend 5 3 1 1))
    (send backend (mouse-message backend 6 3 1 0))
    (send backend (mouse-message backend 6 3 0 1))
    (send backend (mouse-message backend 6 3 #b1000 #b1000))
    (send backend (mouse-message backend 6 3 #b10000 #b10000))
    (send backend (mouse-message backend 2 1 #b10 #b10))
    (is (event= (mouse-event :moved nil 5 3) (poll-event source 1)))
    (is (event= (mouse-event :down :left 5 3) (poll-event source 1)))
    (is (event= (mouse-event :drag :left 6 3) (poll-event source 1)))
    (is (event= (mouse-event :up :left 6 3) (poll-event source 1)))
    (is (event= (mouse-event :scroll-up nil 6 3) (poll-event source 1)))
    (is (event= (mouse-event :scroll-down nil 6 3) (poll-event source 1)))
    (is (event= (mouse-event :down :right 2 1) (poll-event source 1)))))

(test events-resize
  (with-backend (backend source :columns 20 :rows 6)
    (events source)
    (let* ((window (tuilisp-mezzano:mezzano-backend-window backend))
           (cw (tuilisp-mezzano::mezzano-backend-cell-width backend))
           (ch (tuilisp-mezzano::mezzano-backend-cell-height backend))
           (left (tuilisp-mezzano::mezzano-backend-left backend))
           (top (tuilisp-mezzano::mezzano-backend-top backend)))
      (send backend (make-instance 'mezzano.gui.compositor:resize-request-event
                                   :origin :top-left
                                   :width (+ left 1 (* 30 cw)) :height (+ top 1 (* 9 ch))))
      (let ((events (events source 1)))
        (is (find-if #'resize-event-p events))
        (is (event= (resize-event 30 9) (find-if #'resize-event-p events))))
      (is (equalp (size 30 9) (backend-size backend)))
      (is (= (+ left 1 (* 30 cw)) (mezzano.gui.compositor:width window)))
      ;; the terminal picks the new size up and draws into it
      (let ((terminal (make-terminal backend)))
        (draw terminal (lambda (frame)
                         (buffer-set-string (frame-buffer frame) 29 8 "x" (style :bg :red))))
        (is (= #xFFCD3131 (cell-pixel backend 29 8 0 0)))))))

(test events-focus-and-close
  (with-backend (backend source :columns 10 :rows 3)
    (let ((first (events source)))
      ;; a new window is activated
      (is (find (focus-event t) first :test #'event=)))
    (send backend (make-instance 'mezzano.gui.compositor:window-activation-event :state nil))
    (is (event= (focus-event nil) (poll-event source 1)))
    (send backend (key-message #\z))
    (send backend (make-instance 'mezzano.gui.compositor:quit-event))
    ;; what came before the close is still delivered
    (is (event= (key-event #\z) (poll-event source 1)))
    (signals event-source-closed (poll-event source 1))
    (is (tuilisp-mezzano:mezzano-backend-closed-p backend))))

(test poll-event-timeout
  (with-backend (backend source :columns 10 :rows 3)
    (events source)
    (let ((start (get-internal-real-time)))
      (is (null (poll-event source 0.3)))
      (is (<= 0.25 (/ (- (get-internal-real-time) start) (float internal-time-units-per-second)))))
    (let ((start (get-internal-real-time)))
      (is (null (poll-event source 0)))
      (is (> 0.1 (/ (- (get-internal-real-time) start) (float internal-time-units-per-second)))))))

;;; Fonts against our width tables

(defun width-report (from to)
  "Compare, for the characters from code FROM to TO that the font draws, the width in cells that
TUILISP gives them with the advance of the glyph Mezzano draws. Returns the count of characters
checked, how many are drawn with Unifont (the font has no glyph) and a list of the (CODE CELLS
ADVANCE) of those whose advance is not CELLS cells."
  (let* ((font (mezzano.gui.font:open-font mezzano.gui.font:*default-monospace-font* 13))
         (cell-width (mezzano.gui.font:glyph-advance
                      (mezzano.gui.font:character-to-glyph font #\M)))
         (checked 0) (fallback 0) (mismatches '()))
    (loop for code from from to to
          for char = (code-char code)
          for cells = (string-cell-width (string char))
          when (plusp cells)
            do (let ((glyph (tuilisp-mezzano::character-glyph font char)))
                 (incf checked)
                 (when (eq (mezzano.gui:surface-format (mezzano.gui.font:glyph-mask glyph)) :a1)
                   (incf fallback))
                 (let ((advance (mezzano.gui.font:glyph-advance glyph)))
                   (unless (= advance (* cells cell-width))
                     (push (list code cells advance) mismatches)))))
    (values checked fallback (nreverse mismatches))))

(test font-widths-agree-with-width-tables
  ;; the ranges that programs draw boxes, text and symbols with
  (dolist (range '((#x20 #x7E) (#xA0 #xFF) (#x370 #x3FF) (#x400 #x4FF) (#x2190 #x21FF)
                   (#x2500 #x257F) (#x2580 #x259F) (#x2800 #x28FF)
                   (#x3041 #x3096) (#x30A0 #x30FF) (#xFF01 #xFF60) (#xFF61 #xFF9F)))
    (multiple-value-bind (checked fallback mismatches) (width-report (first range) (second range))
      (declare (ignore fallback))
      (is (plusp checked))
      (is (null mismatches) "~X-~X: ~S" (first range) (second range)
          (subseq mismatches 0 (min 3 (length mismatches)))))))
