;;;; ansi/ffi.lisp
;;;;
;;;; Foreign calls are resolved by name when they run, not when the system loads, so the Unix
;;;; and Windows files both compile everywhere without undefined-alien warnings.

(in-package #:tuilisp-ansi)

(cffi:define-foreign-library kernel32
  (:windows "kernel32.dll"))

(defvar *symbol-cache* (make-hash-table :test 'equal))
(defvar *kernel32-loaded* nil)

(defun symbol-pointer (name)
  (or (gethash name *symbol-cache*)
      (progn
        (when (and (uiop:os-windows-p) (not *kernel32-loaded*))
          (cffi:load-foreign-library 'kernel32)
          (setf *kernel32-loaded* t))
        (let ((pointer (cffi:foreign-symbol-pointer name)))
          (when (or (null pointer) (cffi:null-pointer-p pointer))
            (error "The C function ~A is not available on this system." name))
          (setf (gethash name *symbol-cache*) pointer)))))

(defmacro ccall (name return-type &rest typed-args)
  "Call the C function NAME. Each of TYPED-ARGS is (CFFI-TYPE VALUE)."
  `(cffi:foreign-funcall-pointer (symbol-pointer ,name) ()
                                 ,@(loop for (type value) in typed-args append (list type value))
                                 ,return-type))
