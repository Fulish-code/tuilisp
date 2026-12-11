;;;; tests/version.lisp

(in-package #:tuilisp/tests)

(def-suite version :in tuilisp)
(in-suite version)

(defun semver-p (string)
  "True if STRING looks like MAJOR.MINOR.PATCH."
  (let ((parts (loop with start = 0
                     for dot = (position #\. string :start start)
                     collect (subseq string start dot)
                     while dot
                     do (setf start (1+ dot)))))
    (and (= (length parts) 3)
         (every (lambda (part)
                  (and (plusp (length part)) (every #'digit-char-p part)))
                parts))))

(test version-is-semver
  ;; the version comes from the .asd file: nothing to check where ASDF does not know the system
  ;; (Mezzano loads the sources without it)
  (when (asdf:find-system "tuilisp" nil)
    (is (stringp (tuilisp:version)))
    (is (semver-p (tuilisp:version)))))
