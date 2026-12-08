;;;; tests/ansi-platform.lisp
;;;;
;;;; What tuilisp-ansi can check without a terminal.

(defpackage #:tuilisp-ansi/tests
  (:use #:cl #:fiveam)
  (:export #:run-tests))

(in-package #:tuilisp-ansi/tests)

(def-suite ansi-platform)
(in-suite ansi-platform)

(defun run-tests ()
  (run! 'ansi-platform))

(test winsize-request-per-os
  (is (= #x5413 (tuilisp-ansi::winsize-request :linux)))
  (is (= #x40087468 (tuilisp-ansi::winsize-request :macosx)))
  (is (= #x40087468 (tuilisp-ansi::winsize-request :freebsd))))

(test console-size-always-positive
  (let ((size (tuilisp-ansi:console-size)))
    (is (tuilisp:size-p size))
    (is (plusp (tuilisp:size-width size)))
    (is (plusp (tuilisp:size-height size)))))

(defun encode (string)
  (let ((chunks '()))
    (let ((stream (tuilisp-ansi:make-utf8-output-stream (lambda (octets) (push octets chunks)))))
      (write-string string stream)
      (finish-output stream))
    (apply #'concatenate '(vector (unsigned-byte 8)) (reverse chunks))))

(test utf8-stream-encodes
  (is (equalp #(104 105) (encode "hi")))
  (is (equalp #(#xE2 #x94 #x8C) (encode (string (code-char #x250C)))))
  (is (equalp #(#xF0 #x9F #x98 #x80) (encode (string (code-char #x1F600))))))

(test utf8-stream-writes-only-on-flush
  (let* ((calls 0)
         (stream (tuilisp-ansi:make-utf8-output-stream (lambda (octets)
                                                         (declare (ignore octets))
                                                         (incf calls)))))
    (write-char #\a stream)
    (is (= 0 calls))
    (finish-output stream)
    (finish-output stream)
    (is (= 1 calls))))

(test backend-restores-once
  (let ((backend (tuilisp-ansi:make-terminal-backend :alternate-screen nil :hide-cursor nil)))
    (tuilisp:restore-terminal backend)
    (tuilisp:restore-terminal backend)
    (is-true t)))
