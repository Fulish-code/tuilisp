;;;; tools/mezzano/loader.lisp
;;;;
;;;; Load the sources of an ASDF system into Mezzano straight from the file server, in the
;;;; order of the components of its first DEFSYSTEM (Mezzano has no ASDF). Used by the other
;;;; scripts in this directory.
;;;;
;;;;   (cl-user::load-system-files (cl-user::asd-files "tuilisp.asd" "tuilisp"))

(defvar cl-user::*tuilisp-root* "REMOTE:/mnt/d/TUILISP/")

(defun cl-user::asd-files (asd system)
  "The source files named by the first DEFSYSTEM called SYSTEM in ASD, as relative strings."
  (with-open-file (in (concatenate 'string cl-user::*tuilisp-root* asd))
    (let ((*package* (find-package "CL-USER")))
      (loop for form = (read in nil nil)
            while form
            when (and (consp form) (string-equal (symbol-name (first form)) "DEFSYSTEM")
                      (equal (second form) system))
              do (let ((dir (or (getf (cddr form) :pathname) "")))
                   (return (loop for c in (getf (cddr form) :components)
                                 collect (format nil "~A~A.lisp" dir (second c)))))))))

(defun cl-user::load-system-files (files)
  (dolist (file files)
    (load (concatenate 'string cl-user::*tuilisp-root* file))))
