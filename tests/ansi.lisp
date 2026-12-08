;;;; tests/ansi.lisp
;;;;
;;;; Exact output of the ANSI backend.

(in-package #:tuilisp/tests)

(def-suite ansi-tests :in tuilisp)
(in-suite ansi-tests)

(defun ansi (&rest parts)
  "Concatenate PARTS; a part that starts with [ gets the escape character in front."
  (apply #'concatenate 'string
         (mapcar (lambda (part)
                   (if (char= (char part 0) #\[)
                       (concatenate 'string (string (code-char 27)) part)
                       part))
                 parts)))

(defun ansi-output (function)
  "What FUNCTION, called with an ANSI backend, writes to its stream."
  (with-output-to-string (stream)
    (funcall function (make-ansi-backend stream))))

(defun styled-cell (symbol &rest style-arguments)
  (cell-set-style (cell symbol) (apply #'style style-arguments)))

(defun drawn (&rest updates)
  (ansi-output (lambda (backend) (backend-draw backend updates))))

(test ansi-draw-moves-then-prints
  (is (string= (ansi "[1;1H" "A") (drawn (list 0 0 (cell "A")))))
  (is (string= (ansi "[3;11H" "A") (drawn (list 10 2 (cell "A"))))))

(test ansi-draw-skips-moves-between-neighbours
  (is (string= (ansi "[1;1H" "AB")
               (drawn (list 0 0 (cell "A")) (list 1 0 (cell "B")))))
  (is (string= (ansi "[1;1H" "A" "[3;4H" "B" "[3;3H" "C")
               (drawn (list 0 0 (cell "A")) (list 3 2 (cell "B")) (list 2 2 (cell "C"))))))

(test ansi-draw-moves-again-after-a-wide-character
  (let ((wide (string (code-char #x4E16))))
    (is (string= (ansi "[1;1H" wide "[1;3H" "A")
                 (drawn (list 0 0 (cell wide)) (list 2 0 (cell "A")))))))

(test ansi-draw-with-nothing-writes-nothing
  (is (string= "" (drawn))))

(test ansi-draw-named-colors
  (do-cases ((color fg bg)
             (:black "30" "40") (:red "31" "41") (:green "32" "42") (:yellow "33" "43")
             (:blue "34" "44") (:magenta "35" "45") (:cyan "36" "46") (:gray "37" "47")
             (:dark-gray "90" "100") (:light-red "91" "101") (:light-green "92" "102")
             (:light-yellow "93" "103") (:light-blue "94" "104") (:light-magenta "95" "105")
             (:light-cyan "96" "106") (:white "97" "107"))
    (is (string= (ansi "[1;1H" (format nil "~C[~Am" (code-char 27) fg) "A" "[0m")
                 (drawn (list 0 0 (styled-cell "A" :fg color)))))
    (is (string= (ansi "[1;1H" (format nil "~C[~Am" (code-char 27) bg) "A" "[0m")
                 (drawn (list 0 0 (styled-cell "A" :bg color)))))))

(test ansi-draw-indexed-and-rgb-colors
  (is (string= (ansi "[1;1H" "[38;5;200m" "A" "[0m")
               (drawn (list 0 0 (styled-cell "A" :fg (indexed 200))))))
  (is (string= (ansi "[1;1H" "[48;5;7m" "A" "[0m")
               (drawn (list 0 0 (styled-cell "A" :bg (indexed 7))))))
  (is (string= (ansi "[1;1H" "[38;2;1;22;255m" "A" "[0m")
               (drawn (list 0 0 (styled-cell "A" :fg (rgb 1 22 255))))))
  (is (string= (ansi "[1;1H" "[48;2;0;128;9m" "A" "[0m")
               (drawn (list 0 0 (styled-cell "A" :bg (rgb 0 128 9)))))))

(test ansi-draw-underline-color
  (is (string= (ansi "[1;1H" "[58;2;9;8;7m" "A" "[0m")
               (drawn (list 0 0 (styled-cell "A" :underline-color (rgb 9 8 7))))))
  (is (string= (ansi "[1;1H" "[58;5;1m" "A" "[0m")
               (drawn (list 0 0 (styled-cell "A" :underline-color :red)))))
  (is (string= (ansi "[1;1H" "[58;5;12m" "A" "[0m")
               (drawn (list 0 0 (styled-cell "A" :underline-color :light-blue))))))

(test ansi-draw-joins-the-changes-of-a-cell-in-one-sequence
  (is (string= (ansi "[1;1H" "[1;31;44m" "A" "[0m")
               (drawn (list 0 0 (styled-cell "A" :fg :red :bg :blue :add-modifier :bold))))))

(test ansi-draw-modifiers
  (do-cases ((modifier code)
             (:bold "1") (:dim "2") (:italic "3") (:underlined "4") (:slow-blink "5")
             (:rapid-blink "6") (:reversed "7") (:hidden "8") (:crossed-out "9"))
    (is (string= (ansi "[1;1H" (format nil "~C[~Am" (code-char 27) code) "A" "[0m")
                 (drawn (list 0 0 (styled-cell "A" :add-modifier modifier)))))))

(test ansi-draw-turns-modifiers-off-again
  (do-cases ((modifier on off)
             (:bold "1" "22") (:dim "2" "22") (:italic "3" "23") (:underlined "4" "24")
             (:slow-blink "5" "25") (:rapid-blink "6" "25") (:reversed "7" "27")
             (:hidden "8" "28") (:crossed-out "9" "29"))
    (is (string= (ansi "[1;1H" (format nil "~C[~Am" (code-char 27) on) "A"
                       (format nil "~C[~Am" (code-char 27) off) "B")
                 (drawn (list 0 0 (styled-cell "A" :add-modifier modifier))
                        (list 1 0 (cell "B")))))))

(test ansi-draw-keeps-the-modifiers-that-stay
  (is (string= (ansi "[1;1H" "[1;2m" "A" "[22;1m" "B" "[0m")
               (drawn (list 0 0 (styled-cell "A" :add-modifier '(:bold :dim)))
                      (list 1 0 (styled-cell "B" :add-modifier :bold)))))
  (is (string= (ansi "[1;1H" "[5;6m" "A" "[25;6m" "B" "[0m")
               (drawn (list 0 0 (styled-cell "A" :add-modifier '(:slow-blink :rapid-blink)))
                      (list 1 0 (styled-cell "B" :add-modifier :rapid-blink)))))
  (is (string= (ansi "[1;1H" "[1m" "A" "[3m" "B" "[0m")
               (drawn (list 0 0 (styled-cell "A" :add-modifier :bold))
                      (list 1 0 (styled-cell "B" :add-modifier '(:bold :italic)))))))

(test ansi-draw-skips-repeated-styles
  (is (string= (ansi "[1;1H" "[31m" "AB" "[32m" "C" "[0m")
               (drawn (list 0 0 (styled-cell "A" :fg :red))
                      (list 1 0 (styled-cell "B" :fg :red))
                      (list 2 0 (styled-cell "C" :fg :green)))))
  (is (string= (ansi "[1;1H" "[31m" "A" "[39m" "B")
               (drawn (list 0 0 (styled-cell "A" :fg :red)) (list 1 0 (cell "B"))))
      "no reset at the end when the style is already the default"))

(test ansi-draw-starts-from-the-default-style-on-every-call
  (let ((output (with-output-to-string (stream)
                  (let ((backend (make-ansi-backend stream)))
                    (backend-draw backend (list (list 0 0 (styled-cell "A" :fg :red))))
                    (backend-draw backend (list (list 1 0 (styled-cell "B" :fg :red))))))))
    (is (string= (ansi "[1;1H" "[31m" "A" "[0m" "[1;2H" "[31m" "B" "[0m") output))))

(test ansi-numbers-do-not-depend-on-the-printer
  (let ((*print-base* 16)
        (*print-radix* t))
    (is (string= (ansi "[31;21H" "[38;2;255;10;0m" "A" "[0m")
                 (drawn (list 20 30 (styled-cell "A" :fg (rgb 255 10 0))))))))

(test ansi-cursor-sequences
  (is (string= (ansi "[?25l") (ansi-output #'hide-cursor)))
  (is (string= (ansi "[?25h") (ansi-output #'show-cursor)))
  (is (string= (ansi "[6;3H") (ansi-output (lambda (b) (set-cursor-position b 2 5)))))
  (is (string= (ansi "[2;1H") (ansi-output (lambda (b) (set-cursor-position b (pos 0 1)))))))

(test ansi-clear-sequences
  (is (string= (ansi "[2J") (ansi-output #'clear)))
  (do-cases ((clear-type sequence)
             (:all "[2J") (:after-cursor "[0J") (:before-cursor "[1J")
             (:current-line "[2K") (:until-new-line "[0K"))
    (is (string= (ansi sequence) (ansi-output (lambda (b) (clear-region b clear-type)))))))

(test ansi-append-lines-writes-newlines
  (let ((newline (string (code-char 10))))
    (is (string= (concatenate 'string newline newline newline)
                 (ansi-output (lambda (b) (append-lines b 3)))))))

(test ansi-restore-terminal-resets-the-style
  (is (string= (ansi "[0m") (ansi-output #'restore-terminal))))

(test ansi-size-comes-from-the-caller
  (let ((backend (make-ansi-backend (make-broadcast-stream))))
    (is (equalp (size 80 24) (backend-size backend))))
  (let* ((rows 30)
         (backend (make-ansi-backend (make-broadcast-stream)
                                     :size (lambda () (size 100 rows))
                                     :window-size (size 800 600))))
    (is (equalp (size 100 30) (backend-size backend)))
    (setf rows 31)
    (multiple-value-bind (columns-rows pixels) (window-size backend)
      (is (equalp (size 100 31) columns-rows))
      (is (equalp (size 800 600) pixels)))))

(test ansi-cursor-position
  (let ((backend (make-ansi-backend (make-broadcast-stream))))
    (is (equalp (pos 0 0) (cursor-position backend)))
    (set-cursor-position backend 4 5)
    (is (equalp (pos 4 5) (cursor-position backend)))
    (backend-draw backend (list (list 1 2 (cell "A")) (list 2 2 (cell "B"))))
    (is (equalp (pos 3 2) (cursor-position backend)))
    (append-lines backend 2)
    (is (equalp (pos 3 4) (cursor-position backend))))
  (let ((backend (make-ansi-backend (make-broadcast-stream) :cursor-position (lambda () (pos 7 8)))))
    (is (equalp (pos 7 8) (cursor-position backend)))))

(test ansi-flush-flushes-the-stream
  (finishes (flush (make-ansi-backend (make-broadcast-stream)))))
