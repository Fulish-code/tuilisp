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

(test the-arrows-open-close-and-walk-a-tree
  (let ((state (sample-tree)))
    (flet ((press (key) (tree-handle-event state (key-event key)))
           (label () (tree-node-label (tree-selected-node state))))
      (press :right)
      (is (= 4 (length (tree-rows state))))
      (press :right)
      (is (equal "a.lisp" (label)))
      (is (eq :choose (press :enter)))
      (press :left)
      (is (equal "src" (label)))
      (press :left)
      (is (= 2 (length (tree-rows state))))
      (press :end)
      (is (equal "README" (label)))
      (press :down)
      (is (equal "README" (label)))
      (is (null (press #\x))))))

(test a-click-opens-or-chooses-and-the-wheel-moves
  (let ((state (sample-tree))
        (buffer (buffer (rect 0 0 12 4))))
    (render-stateful (make-tree-view) (buffer-area buffer) buffer state)
    (flet ((mouse (kind row)
             (tree-handle-event state (mouse-event kind (and (eq kind :down) :left) 1 row))))
      (mouse :down 0)
      (is (= 4 (length (tree-rows state))))
      (is (eq :choose (mouse :down 3)))
      (mouse :scroll-up 0)
      (is (= 2 (tree-state-selected state)))
      (is (null (mouse :down 9))))))

(test closing-a-node-keeps-the-selection-on-its-node
  (let* ((b (tree-node "b"))
         (a (tree-node "a" :children (list (tree-node "a1") (tree-node "a2"))))
         (state (make-tree-state (list a b))))
    (tree-set-open state a t)
    (tree-handle-event state (key-event :end))
    (tree-set-open state a nil)
    (is (eq b (tree-selected-node state)))
    (tree-set-open state a t)
    (is (eq b (tree-selected-node state)))
    (tree-handle-event state (key-event :up))
    (tree-set-open state a nil)
    (is (eq a (tree-selected-node state)))))

(test page-keys-move-a-screenful
  (let ((state (make-tree-state (loop for i below 30 collect (tree-node (format nil "~D" i))))))
    (render-stateful (make-tree-view) (rect 0 0 8 5) (buffer (rect 0 0 8 5)) state)
    (tree-handle-event state (key-event :page-down))
    (tree-handle-event state (key-event :page-down))
    (is (= 10 (tree-state-selected state)))
    (tree-handle-event state (key-event :page-up))
    (is (= 5 (tree-state-selected state)))))
