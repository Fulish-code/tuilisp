;;;; tests/modal.lisp

(in-package #:tuilisp/tests)

(def-suite modal :in tuilisp)
(in-suite modal)

(test a-modal-is-centered-over-what-was-there
  (let ((buffer (buffer (rect 0 0 14 5))))
    (dotimes (y 5)
      (buffer-set-string buffer 0 y "xxxxxxxxxxxxxx" (style)))
    (render (make-modal :text "hi" :title "Note" :width '(:length 10) :height '(:length 3))
            (buffer-area buffer) buffer)
    (let ((rows (buffer-row-strings buffer)))
      (is (equal "xxxxxxxxxxxxxx" (first rows)))
      (is (search "Note" (second rows)))
      (is (search "hi      " (third rows)))
      (is (equal "xx" (subseq (third rows) 0 2))))))

(test a-modal-says-how-far-its-text-scrolls
  (let ((modal (make-modal :text (format nil "~{~A~^~%~}" '(1 2 3 4 5))
                           :width '(:length 10) :height '(:length 4))))
    (is (= 3 (modal-max-scroll modal (rect 0 0 20 10))))
    (is (= 0 (modal-max-scroll modal (rect 0 0 0 0))))))
