;;;; tools/mezzano/load-backend.lisp
;;;;
;;;; Load the core (unless it is there already) and the Mezzano backend into the running image.
;;;; Run it again to pick up edits to the backend.
;;;;
;;;;   (load "REMOTE:/mnt/d/TUILISP/tools/mezzano/load-backend.lisp")

(defvar cl-user::*tuilisp-root* "REMOTE:/mnt/d/TUILISP/")

(load (concatenate 'string cl-user::*tuilisp-root* "tools/mezzano/loader.lisp"))

(unless (find-package "TUILISP")
  (cl-user::load-system-files (cl-user::asd-files "tuilisp.asd" "tuilisp")))
(cl-user::load-system-files (cl-user::asd-files "tuilisp-mezzano.asd" "tuilisp-mezzano/pure"))
(cl-user::load-system-files (cl-user::asd-files "tuilisp-mezzano.asd" "tuilisp-mezzano"))
