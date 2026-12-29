;;;; tests/tree.lisp

(in-package #:tuilisp/tests)

(def-suite tree :in tuilisp)
(in-suite tree)

(defun sample-tree ()
  (make-tree-state (list (tree-node "src" :children (list (tree-node "a.lisp") (tree-node "b.lisp")))
                         (tree-node "README"))))

(defun row-labels (state)
  (mapcar (lambda (row) (tree-node-label (car row))) (tree-rows state)))

(test only-the-children-of-open-nodes-are-rows
  (let ((state (sample-tree)))
    (is (equal '("src" "README") (row-labels state)))
    (tree-set-open state (tree-selected-node state) t)
    (is (equal '("src" "a.lisp" "b.lisp" "README") (row-labels state)))
    (is (equal '(0 1 1 0) (mapcar #'cdr (tree-rows state))))
    (tree-set-open state (tree-selected-node state) nil)
    (is (equal '("src" "README") (row-labels state)))))

(test a-tree-view-indents-and-scrolls-to-the-selection
  (let ((state (sample-tree))
        (buffer (buffer (rect 0 0 12 2))))
    (tree-set-open state (tree-selected-node state) t)
    (render-stateful (make-tree-view) (buffer-area buffer) buffer state)
    (is (equal '("- src       " "    a.lisp  ") (buffer-row-strings buffer)))
    (setf (tree-state-selected state) 99)
    (buffer-reset buffer)
    (render-stateful (make-tree-view) (buffer-area buffer) buffer state)
    (is (equal '("    b.lisp  " "  README    ") (buffer-row-strings buffer)))))
