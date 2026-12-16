;;;; examples/todo.lisp
;;;;
;;;; A to-do list: a list of tasks with a selection, a line of text entry for new tasks and a
;;;; help line. It is the application of docs/tutorial.md. Up and down (or k and j) move, space
;;;; toggles a task, a adds one (type, Enter to keep it, Escape to give up), d deletes one and
;;;; q quits. Needs tuilisp-app (and so tuilisp-ansi):
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-app")' --load examples/todo.lisp \
;;;;        --eval '(tuilisp-todo:main)' --eval '(quit)'

(defpackage #:tuilisp-todo
  (:use #:cl #:tuilisp)
  (:export #:main #:todo))

(in-package #:tuilisp-todo)

(defun task-line (task)
  "The line of the list for TASK, a cons of its text and whether it is done."
  (if (cdr task)
      (line (format nil "[x] ~A" (car task)) :style (style :fg :dark-gray))
      (line (format nil "[ ] ~A" (car task)))))

(defun select-after-removal (list-state count)
  "Keep the selection of LIST-STATE inside a list of COUNT tasks."
  (list-state-select list-state (and (plusp count)
                                     (min (or (list-state-selected list-state) 0)
                                          (1- count)))))

(define-app todo
    ((tasks (list (cons "Read the tutorial" t)
                  (cons "Write a to-do list" nil)
                  (cons "Redefine its view from the REPL" nil)))
     (list-state (make-list-state :selected 0))
     (mode :browse)
     (entry ""))
  (:minimum-size 30 8)
  (:update (state message)
    (ecase mode
      (:browse
       (key-case message
         (#\q :quit)
         ((:down #\j) (list-state-select-next list-state))
         ((:up #\k) (list-state-select-previous list-state))
         (#\space (let* ((index (list-state-selected list-state))
                         (task (and index (nth index tasks))))
                    (when task (setf (cdr task) (not (cdr task))))))
         (#\a (setf mode :add entry ""))
         (#\d (let ((index (list-state-selected list-state)))
                (when (and index (< index (length tasks)))
                  (setf tasks (append (subseq tasks 0 index) (nthcdr (1+ index) tasks)))
                  (select-after-removal list-state (length tasks)))))))
      (:add
       (key-case message
         (:escape (setf mode :browse))
         (:enter (when (plusp (length (string-trim " " entry)))
                   (setf tasks (append tasks (list (cons entry nil))))
                   (list-state-select list-state (1- (length tasks))))
                 (setf mode :browse))
         (:backspace (when (plusp (length entry))
                       (setf entry (subseq entry 0 (1- (length entry))))))
         (t (when (and (key-event-p message) (characterp (key-event-code message))
                       (eq (key-event-kind message) :press))
              (setf entry (concatenate 'string entry (string (key-event-code message))))))))))
  (:view (state frame)
    (with-layout (:vertical (:fill 1) 3 1 :in frame) (body input help)
      (render-stateful-widget
       frame
       (make-list-widget (mapcar #'task-line tasks)
                         :block (bordered-block :titles (list "To do"))
                         :highlight-style (style :fg :black :bg :cyan)
                         :highlight-symbol "> ")
       body list-state)
      (render-widget frame
                     (paragraph (if (eq mode :add) entry "")
                                :block (bordered-block :titles (list "New task")))
                     input)
      (when (eq mode :add)
        (set-cursor-position frame (+ (rect-x input) 1 (length entry)) (+ (rect-y input) 1)))
      (render-widget frame
                     (paragraph (if (eq mode :add)
                                    "Enter keep   Escape cancel"
                                    "up/down move   space toggle   a add   d delete   q quit")
                                :style (style :fg :dark-gray))
                     help))))

(defun main ()
  "Run the to-do list on the terminal."
  (tuilisp-app:run-app 'todo))
