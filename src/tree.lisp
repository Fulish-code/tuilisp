;;;; src/tree.lisp
;;;;
;;;; A tree of labelled nodes, some of them open, with one selected.

(in-package #:tuilisp)

(defstruct (tree-node (:constructor %make-tree-node (label children data)) (:copier nil))
  "A node of a tree."
  (label "")
  (children '())
  (data nil))

(defun tree-node (label &key children data)
  "A node shown as LABEL, with the CHILDREN nodes under it. DATA is whatever the application wants
to find again when the node is chosen."
  (%make-tree-node label children data))

(defstruct (tree-state (:constructor %make-tree-state (roots)) (:copier nil))
  "Which nodes of a tree are open and which one is selected."
  (roots '())
  (open (make-hash-table :test #'eq))
  (selected 0)
  (offset 0)
  (area nil))                           ; where it was last drawn

(defun make-tree-state (roots)
  "A new TREE-STATE over the list of nodes ROOTS, all closed and the first one selected."
  (%make-tree-state roots))

(defun tree-open-p (state node)
  "True if the children of NODE are shown."
  (values (gethash node (tree-state-open state))))

(defun tree-rows (state)
  "The nodes that are shown, top to bottom, each as a cons of the node and its depth."
  (let ((rows '()))
    (labels ((walk (node depth)
               (push (cons node depth) rows)
               (when (tree-open-p state node)
                 (dolist (child (tree-node-children node))
                   (walk child (1+ depth))))))
      (dolist (root (tree-state-roots state))
        (walk root 0)))
    (nreverse rows)))

(defun tree-selected-node (state)
  "The selected node, or NIL if the tree is empty."
  (car (nth (tree-state-selected state) (tree-rows state))))

(defun tree-set-open (state node open)
  "Show the children of NODE if OPEN, hide them otherwise. The selected node stays selected, or
NODE takes its place if it was under it."
  (let ((open (and open (tree-node-children node) t))
        ;; nothing above the first row can change, so it needs no looking for
        (selected (and (plusp (tree-state-selected state)) (tree-selected-node state))))
    (unless (eq open (tree-open-p state node))
      (if open
          (setf (gethash node (tree-state-open state)) t)
          (remhash node (tree-state-open state)))
      (when selected
        (let ((rows (tree-rows state)))
          (setf (tree-state-selected state)
                ;; the same node, or the closed one that now hides it
                (or (position selected rows :key #'car)
                    (position node rows :key #'car)
                    0))))))
  state)

(setf (documentation 'tree-node-p 'function) "True if OBJECT is a node of a tree."
      (documentation 'tree-node-label 'function) "The text of a node."
      (documentation 'tree-node-children 'function) "The nodes under a node."
      (documentation 'tree-node-data 'function) "What the application keeps in a node."
      (documentation 'tree-state-p 'function) "True if OBJECT is a TREE-STATE."
      (documentation 'tree-state-roots 'function) "The nodes at the top of a tree."
      (documentation 'tree-state-selected 'function) "The row of the selected node.")
(defun tree-mouse-event (state event)
  "What a click or the wheel does to a tree."
  (let ((area (tree-state-area state))
        (count (length (tree-rows state))))
    (when (and area
               (plusp count)
               (rect-contains-p area (pos (mouse-event-column event) (mouse-event-row event))))
      (flet ((select (row)
               (setf (tree-state-selected state) (max 0 (min row (1- count))))
               t))
        (case (mouse-event-kind event)
          (:scroll-up (select (1- (tree-state-selected state))))
          (:scroll-down (select (1+ (tree-state-selected state))))
          (:down
           (let ((row (+ (tree-state-offset state) (- (mouse-event-row event) (rect-y area)))))
             (when (and (eq (mouse-event-button event) :left) (< row count))
               (select row)
               (tree-handle-event state (key-event :enter))))))))))

(defun tree-handle-event (state event)
  "Move in the tree, as EVENT says. Up and Down (or k and j), PageUp, PageDown, Home and End move; Right opens a node
or goes to its first child; Left closes it or goes to its parent; Enter or Space opens and closes.
Returns (VALUES :CHOOSE node) for Enter on a node without children, T if EVENT was used and NIL if
it was not.
A click on a row does what Enter does on it, and the wheel moves."
  (cond
    ((mouse-event-p event) (tree-mouse-event state event))
    (t
     (if (or (not (key-event-p event)) (eq (key-event-kind event) :release))
      nil
      (let* ((rows (tree-rows state))
             (index (tree-state-selected state))
             (node (car (nth index rows)))
             (depth (cdr (nth index rows)))
             (page (let ((area (tree-state-area state)))
                     (if area (max 1 (rect-height area)) 10))))
        (flet ((select (row)
                 (setf (tree-state-selected state) (max 0 (min row (1- (length rows)))))
                 t))
          (and node
               (key-case event
                 ((:up #\k) (select (1- index)))
                 ((:down #\j) (select (1+ index)))
                 (:page-up (select (- index page)))
                 (:page-down (select (+ index page)))
                 (:home (select 0))
                 (:end (select (1- (length rows))))
                 (:right (cond ((not (tree-node-children node)) t)
                               ((tree-open-p state node) (select (1+ index)))
                               (t (tree-set-open state node t) t)))
                 (:left (cond ((tree-open-p state node) (tree-set-open state node nil) t)
                              (t (select (or (position-if (lambda (row) (< (cdr row) depth))
                                                          rows :end index :from-end t)
                                             index)))))
                 ((:enter #\Space)
                  (cond ((tree-node-children node)
                         (tree-set-open state node (not (tree-open-p state node)))
                         t)
                        (t (values :choose node))))))))))))

(define-widget tree-view
    ((highlight-style (style :add-modifier :reversed) :doc "The style of the selected row.")
     (style (style) :doc "The style of the other rows."))
  (:documentation "The rows of a TREE-STATE, scrolled so that the selected one is seen.")
  (:render-stateful (area buffer state)
    (setf (tree-state-area state) area)
    (unless (rect-empty-p area)
      (let* ((rows (tree-rows state))
             (height (rect-height area))
             (selected (max 0 (min (tree-state-selected state) (1- (length rows)))))
             (offset (max 0 (min (tree-state-offset state) (- (length rows) height)))))
        (cond ((< selected offset) (setf offset selected))
              ((>= selected (+ offset height)) (setf offset (- selected height -1))))
        (setf (tree-state-selected state) selected
              (tree-state-offset state) offset)
        (loop for (node . depth) in (nthcdr offset rows)
              for y from (rect-y area) below (+ (rect-y area) height)
              for index from offset
              do (buffer-set-stringn
                  buffer (rect-x area) y
                  (format nil "~vA~A ~A" (* 2 depth) ""
                          (cond ((null (tree-node-children node)) " ")
                                ((tree-open-p state node) "-")
                                (t "+"))
                          (tree-node-label node))
                  (rect-width area)
                  (if (= index selected) highlight-style style)))))))

(setf (documentation 'tree-view-style 'function) "The style of the rows of a TREE-VIEW."
      (documentation 'tree-view-highlight-style 'function) "The style of the selected row.")
