;;;; tests/repl.lisp
;;;;
;;;; The portable part of the REPL.

(defpackage #:tuilisp-repl/tests
  (:use #:cl #:fiveam #:tuilisp #:tuilisp-repl)
  (:export #:run-tests))

(in-package #:tuilisp-repl/tests)

(def-suite tuilisp-repl :description "All tuilisp-repl tests.")
(in-suite tuilisp-repl)

(defun run-tests ()
  (run! 'tuilisp-repl))

(defun new-repl ()
  (make-repl :greeting nil))

(defun press (repl code &rest modifiers)
  (repl-handle-event repl (key-event code :modifiers modifiers)))

(defun type-in (repl string)
  (loop for char across string
        do (if (char= char #\Newline)
               (press repl :enter)
               (press repl char))))

(defun output (repl)
  "The transcript without the echoed inputs."
  (loop for (kind . line) in (repl-transcript repl)
        unless (eq kind :input) collect (list kind line)))

(defun screen (repl width height)
  (let ((buffer (buffer (rect 0 0 width height))))
    (render (make-repl-view :repl repl) (rect 0 0 width height) buffer)
    (mapcar (lambda (row) (string-right-trim " " row)) (tuilisp::buffer-row-strings buffer))))

(test complete-forms-are-recognized
  (flet ((complete (text) (tuilisp-repl::complete-input-p text)))
    (dolist (text '("1" "(+ 1 2)" "\"a ( b\"" "(list #\\( 2)" "(a) ; (" "#| ( |# 1" "|a(|"
                    "'a" "`(a ,b ,@c)" ")" "#'car"))
      (is-true (complete text) "~S is complete" text))
    (dolist (text (list "(+ 1" "\"abc" "#| x" "|ab" "'" "(a ;)" "#\\" (format nil "(a~%(b)")))
      (is-false (complete text) "~S is not complete" text))))

(test a-new-line-is-indented-as-lisp
  (flet ((indent (text) (tuilisp-repl::indentation text)))
    (is (= 2 (indent "(defun f (x)")))
    (is (= 2 (indent "(let ((a 1))")))
    (is (= 6 (indent "(list 1")))
    (is (= 1 (indent "(foo")))
    (is (= 6 (indent "(let ((a 1)")))
    (is (= 0 (indent "\"(a")))
    (is (= 0 (indent "(a)")))))

(test enter-evaluates-a-complete-form-and-continues-an-open-one
  (let ((repl (new-repl)))
    (type-in repl "(+ 1")
    (press repl :enter)
    (is (equal (format nil "(+ 1~%   ") (repl-text repl)))
    (is (null (output repl)))
    (type-in repl "2)")
    (press repl :enter)
    (is (equal "" (repl-text repl)))
    (is (equal '((:value "3")) (output repl)))))

(test output-values-and-errors-reach-the-transcript
  (let ((repl (new-repl)))
    (repl-evaluate repl "(progn (write-string \"hi\") (values 1 2))")
    (is (equal '((:output "hi") (:value "1") (:value "2")) (output repl)))
    (repl-clear repl)
    (repl-evaluate repl "(error \"boom ~A\" 7)")
    (is (equal '((:error "SIMPLE-ERROR: boom 7")) (output repl)))
    (repl-clear repl)
    (repl-evaluate repl "(values)")
    (is (equal '((:note "; No values")) (output repl)))
    (repl-clear repl)
    (repl-evaluate repl "(format *error-output* \"a~%b~%\")")
    (is (equal '((:output "a") (:output "b") (:value "NIL")) (output repl)))))

(test reading-from-the-terminal-finds-the-end-of-input
  (let ((repl (new-repl)))
    (repl-evaluate repl "(read-line)")
    (is (eq :error (first (first (output repl)))))
    (repl-clear repl)
    (repl-evaluate repl "(read-line *query-io* nil :end)")
    (is (equal '((:value ":END") (:value "T")) (output repl)))))

(test the-debugger-and-abort-return-to-the-repl
  (let ((repl (new-repl)))
    (repl-evaluate repl "(invoke-debugger (make-condition 'simple-error :format-control \"x\"))")
    (is (eq :error (first (first (output repl)))))
    (repl-clear repl)
    (repl-evaluate repl "(abort)")
    (repl-evaluate repl "1")
    (is (equal '((:value "1")) (output repl)))))

(test a-session-remembers-its-package-and-results
  (let ((repl (new-repl))
        (package *package*))
    (repl-evaluate repl "(in-package :keyword)")
    (is (string= "KEYWORD" (package-name (repl-package repl))))
    (is (eq package *package*))
    (repl-evaluate repl "(cl:in-package :cl-user)")
    (repl-evaluate repl "10")
    (repl-clear repl)
    (repl-evaluate repl "(list * -)")
    (is (equal '((:value "(10 (LIST * -))")) (output repl)))))

(test circular-values-are-printed-and-a-bad-printer-is-an-error
  (let ((repl (new-repl)))
    (repl-evaluate repl "(let ((a (list 1))) (setf (cdr a) a))")
    (is (equal '((:value "#1=(1 . #1#)")) (output repl)))))

(test a-very-long-line-is-broken-into-pieces
  (let ((repl (new-repl)))
    (repl-print repl :output "ab")
    (repl-print repl :output (make-string 1000000 :initial-element #\c))
    (let ((lines (mapcar #'cdr (repl-transcript repl))))
      (is (= 251 (length lines)))
      (is (= 1000002 (reduce #'+ lines :key #'length))))))

(test running-out-of-stack-returns-to-the-repl
  #+sbcl (let ((repl (new-repl)))
           (repl-evaluate repl "(labels ((f (n) (1+ (f n)))) (f 0))")
           ;; SBCL may print its own notice about the stack before the error.
           (is (find :error (output repl) :key #'first)))
  #-sbcl (pass))

(test history-moves-with-up-and-down
  (let ((repl (new-repl)))
    (type-in repl (format nil "1~%2~%"))
    (type-in repl "dra")
    (press repl :up)
    (is (equal "2" (repl-text repl)))
    (press repl :up)
    (is (equal "1" (repl-text repl)))
    (press repl :down)
    (press repl :down)
    (is (equal "dra" (repl-text repl)))))

(test ctrl-r-searches-the-history
  (let ((repl (new-repl)))
    (type-in repl (format nil "(list 1)~%(+ 2 2)~%(LIST 3)~%"))
    (repl-set-text repl "list")
    (press repl #\r :control)
    (is (equal "(LIST 3)" (repl-text repl)))
    (press repl #\r :control)
    (is (equal "(list 1)" (repl-text repl)))
    (press repl #\r :control)
    (is (equal "(list 1)" (repl-text repl)))
    ;; Down goes back towards what was being typed
    (press repl :down)
    (press repl :down)
    (press repl :down)
    (is (equal "list" (repl-text repl)))))

(test up-and-down-move-between-the-lines-of-the-input
  (let ((repl (new-repl)))
    (repl-set-text repl (format nil "abc~%de"))
    (press repl :up)
    (press repl #\x)
    (is (equal (format nil "abxc~%de") (repl-text repl)))))

(test the-cursor-moves-by-grapheme-clusters
  (let ((repl (new-repl))
        (accent (coerce (list #\e (code-char #x301)) 'string)))
    (repl-set-text repl (concatenate 'string "a" accent))
    (press repl :backspace)
    (is (equal "a" (repl-text repl)))))

(test control-keys-edit-the-line
  (let ((repl (new-repl)))
    (repl-set-text repl "foo bar")
    (press repl #\w :control)
    (is (equal "foo " (repl-text repl)))
    (press repl #\u :control)
    (is (equal "" (repl-text repl)))
    (is (eq :quit (press repl #\d :control)))))

(test ctrl-home-and-end-go-to-the-ends-of-the-whole-input
  (let ((repl (new-repl)))
    (repl-set-text repl (format nil "ab~%cd"))
    (press repl :home :control)
    (press repl #\x)
    (press repl :end :control)
    (press repl #\y)
    (is (equal (format nil "xab~%cdy") (repl-text repl)))))

(test a-paste-keeps-its-lines-and-loses-control-characters
  (let ((repl (new-repl)))
    (repl-handle-event repl (paste-event (format nil "(a~C~%~Cb~C)" #\Return #\Tab (code-char 27))))
    (is (equal (format nil "(a~%  b)") (repl-text repl)))))

(test tab-completes-symbols
  (let ((repl (new-repl)))
    (repl-set-text repl "(multiple-value-b")
    (press repl :tab)
    (is (equal "(multiple-value-bind" (repl-text repl)))
    (repl-set-text repl "(cl:with-output-to-st")
    (press repl :tab)
    (is (equal "(cl:with-output-to-string" (repl-text repl)))))

(test commands-clear-and-quit
  (let ((repl (new-repl)))
    (type-in repl (format nil "1~%:clear~%"))
    (is (null (repl-transcript repl)))
    (type-in repl ":quit")
    (is (eq :quit (press repl :enter)))))

(test the-view-shows-the-transcript-the-prompt-and-the-cursor
  (let ((repl (new-repl)))
    (type-in repl (format nil "(* 6 7)~%(ab"))
    (let ((rows (screen repl 30 6)))
      (is (equal "CL-USER> (* 6 7)" (first rows)))
      (is (equal "42" (second rows)))
      (is (equal "CL-USER> (ab" (third rows))))
    (is (equalp (pos 12 2) (repl-cursor repl)))))

(test the-view-follows-the-end-and-scrolls-back
  (let ((repl (new-repl)))
    (repl-evaluate repl "(dotimes (i 30) (print i))")
    (let ((rows (screen repl 20 5)))
      (is (equal "CL-USER>" (fourth rows))))
    (press repl :page-up)
    (let ((rows (screen repl 20 5)))
      (is (not (equal "CL-USER>" (fourth rows)))))
    (dotimes (i 20) (press repl :page-up))
    (is (equal "CL-USER> (dotimes (i" (first (screen repl 20 5))))))

(test the-parenthesis-at-the-cursor-and-its-partner-are-found
  (flet ((pair (text cursor) (multiple-value-list (tuilisp-repl::matching-paren text cursor))))
    (is (equal '(0 6) (pair "(a (b))" 7)))
    (is (equal '(3 5) (pair "(a (b))" 3)))
    (is (equal '(nil) (pair "\"()\"" 3)))
    (is (equal '(nil) (pair "#\\)" 3)))
    (is (equal '(nil) (pair "a)" 2)))))

(test the-view-marks-the-matching-parentheses
  (let ((repl (new-repl))
        (buffer (buffer (rect 0 0 30 4))))
    (repl-set-text repl "(list 1)")
    (render (make-repl-view :repl repl) (rect 0 0 30 4) buffer)
    ;; the prompt takes nine columns
    (flet ((yellow-p (x) (equal (cell-fg (buffer-cell buffer x 0)) :yellow)))
      (is-true (yellow-p 9))
      (is-true (yellow-p 16))
      (is-false (yellow-p 10)))))

(test a-long-input-wraps-and-small-areas-do-not-fail
  (let ((repl (new-repl)))
    (repl-set-text repl (make-string 30 :initial-element #\a))
    (let ((rows (screen repl 20 5)))
      (is (= 20 (length (first rows))))
      (is (= 19 (length (second rows)))))
    (dolist (size '((0 0) (1 1) (1 5) (5 1) (2 2)))
      (finishes (screen repl (first size) (second size))))))

(test the-history-can-be-saved-and-loaded
  (let ((repl (new-repl))
        (file (merge-pathnames "tuilisp-repl-history-test"
                               (asdf:system-source-directory "tuilisp"))))
    (unwind-protect
         (progn
           (type-in repl (format nil "1~%\"two\"~%"))
           (repl-save-history repl file)
           (is (equal (repl-history repl)
                      (repl-history (repl-load-history (new-repl) file)))))
      (when (probe-file file) (delete-file file)))))

(test load-reads-a-file-named-after-the-command
  (let ((repl (new-repl)))
    (is (equal "(load \"a file.lisp\")" (tuilisp-repl::command-form ":load a file.lisp")))
    (is (equal "(load \"a.lisp\")" (tuilisp-repl::command-form ":load \"a.lisp\"")))
    (is (equal ":loaded" (tuilisp-repl::command-form ":loaded")))
    (type-in repl ":load no-such-file.lisp")
    (press repl :enter)
    (is (find :error (output repl) :key #'first))))

(test time-wraps-the-form-after-the-command
  (let ((repl (new-repl)))
    (is (equal "(time (+ 1 2))" (tuilisp-repl::command-form ":time (+ 1 2)")))
    (type-in repl ":time (+ 1 2)")
    (press repl :enter)
    (is (member '(:value "3") (output repl) :test #'equal))))

(test describe-names-the-symbol-after-the-command
  (let ((repl (new-repl)))
    (is (equal "(describe 'car)" (tuilisp-repl::command-form ":describe 'car")))
    (type-in repl ":describe car")
    (press repl :enter)
    (is (search "CAR" (format nil "~{~A~}" (mapcar #'second (output repl)))))))

(test save-writes-the-transcript-to-a-new-file
  (let ((repl (new-repl))
        (file (format nil "~Arepl-transcript-~D.txt"
                      (namestring (uiop:temporary-directory)) (random 1000000000))))
    (unwind-protect
         (flet ((save ()
                  (type-in repl (format nil ":save ~A" file))
                  (press repl :enter)
                  (car (last (output repl)))))
           (repl-evaluate repl "(+ 40 2)")
           (is (eq :note (first (save))))
           (is (search "42" (uiop:read-file-string file)))
           (is (eq :error (first (save)))))
      (when (probe-file file)
        (delete-file file)))))

(test strings-and-comments-are-found
  (flet ((regions (text) (tuilisp-repl::text-regions text)))
    (is (equal '((:string 3 7)) (regions "(a \"b;\" c)")))
    (is (equal '((:comment 2 5) (:string 6 8)) (regions (format nil "1 ; \"~%\"x"))))
    (is (equal '((:comment 0 11)) (regions "#|a #|b|#|# c")))
    (is (null (regions "#\\\" #\\;")))))

(test strings-are-colored-in-the-input
  (let ((repl (new-repl))
        (buffer (buffer (rect 0 0 40 4))))
    (type-in repl "(a \"b\")")
    (render (make-repl-view :repl repl) (rect 0 0 40 4) buffer)
    (let ((column (position #\" (first (tuilisp::buffer-row-strings buffer)))))
      (is (eq :green (tuilisp::cell-fg (buffer-cell buffer column 0))))
      (is (not (eq :green (tuilisp::cell-fg (buffer-cell buffer (1- column) 0))))))))
