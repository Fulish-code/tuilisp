;;;; examples/file-tree.lisp
;;;;
;;;; The files under a directory as a tree. The arrows move, open and close; Enter on a file shows
;;;; its path and q quits. Needs tuilisp-app:
;;;;
;;;;   (ql:quickload "tuilisp-app")
;;;;   (load "examples/file-tree.lisp")
;;;;   (tuilisp-file-tree:main "src/")

(defpackage #:tuilisp-file-tree
  (:use #:cl #:tuilisp)
  (:export #:main #:file-tree))

(in-package #:tuilisp-file-tree)

(defvar *root* "./" "The directory shown.")

(defun entry-name (pathname)
  "The last part of PATHNAME, a directory or a file."
  (if (pathname-name pathname)
      (file-namestring pathname)
      (format nil "~A/" (car (last (pathname-directory pathname))))))

(defun directory-nodes (directory &optional (depth 3))
  "The nodes for what is in DIRECTORY, directories first, looking DEPTH levels down."
  (when (plusp depth)
    (append
     (loop for child in (uiop:subdirectories directory)
           collect (tree-node (entry-name child)
                              :children (directory-nodes child (1- depth))
                              :data child))
     (loop for file in (uiop:directory-files directory)
           collect (tree-node (entry-name file) :data file)))))

(define-app file-tree
    ((tree (make-tree-state (directory-nodes (uiop:ensure-directory-pathname *root*))))
     (chosen nil))
  (:minimum-size 20 5)
  (:update (state message)
    (multiple-value-bind (result node) (tree-handle-event tree message)
      (cond ((eq result :choose) (setf chosen (tree-node-data node)))
            ((not result)
             (key-case message
               (#\q :quit))))))
  (:view (state frame)
    (with-layout (:vertical (:fill 1) 1 :in frame) (content status)
      (render-stateful-widget frame (make-tree-view) content tree)
      (render-widget frame
                     (if chosen
                         (line (namestring chosen))
                         (make-key-hints :hints '(("arrows" "move") ("Enter" "choose")
                                                  ("q" "quit"))))
                     status))))

(defun main (&optional (directory "./"))
  "Show the files under DIRECTORY."
  (setf *root* directory)
  (tuilisp-app:run-app 'file-tree))
