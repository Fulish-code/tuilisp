;;;; apps/sqlite-explorer/src/commands.lisp
;;;;
;;;; The command palette (Ctrl+P): what the keys do, and every table, by name.

(in-package #:tuilisp-sqlite)

(defun explorer-commands (explorer)
  "A list of (NAME . FUNCTION): what the palette offers. A function that returns :QUIT leaves."
  (flet ((show (tab)
           (lambda () (setf (explorer-tab explorer) tab
                            (explorer-focus explorer) :results))))
    (append
     (loop for (name . nil) in (explorer-objects explorer)
           for index from 0
           collect (let ((index index))
                     (cons (format nil "Open ~A" (printable name))
                           (lambda ()
                             (list-state-select (explorer-list-state explorer) index)
                             (load-object explorer)
                             (setf (explorer-focus explorer) :results)))))
     (list (cons "Show the data" (show :data))
           (cons "Show the schema" (show :schema))
           (cons "Write a statement" (lambda () (setf (explorer-focus explorer) :input)))
           (cons "Export the rows to a CSV file" (lambda () (export-result explorer)))
           (cons "Export the rows to a JSON file" (lambda () (export-result explorer "json")))
           (cons "Reload the tables" (lambda () (reload-objects explorer) (load-object explorer)))
           (cons "Show the keys" (lambda () (open-help explorer)))
           (cons "Quit" (constantly :quit))))))

(defun open-palette (explorer)
  (setf (explorer-detail explorer) nil
        (explorer-palette explorer) (make-palette-state (explorer-commands explorer) :key #'car)))

(defun palette-key (explorer message)
  "Give MESSAGE to the palette and do what was chosen. :QUIT if that is what was chosen."
  (multiple-value-bind (answer command) (palette-handle-event (explorer-palette explorer) message)
    (case answer
      (:cancel (setf (explorer-palette explorer) nil))
      (:choose (setf (explorer-palette explorer) nil)
               (if (eq (funcall (cdr command)) :quit) :quit nil)))))
