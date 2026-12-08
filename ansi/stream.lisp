;;;; ansi/stream.lisp
;;;;
;;;; A character output stream that encodes UTF-8 itself and hands the bytes to a function
;;;; (a write(2) or WriteFile call). Implementations pick the encoding of their standard
;;;; streams from the locale or the console code page, which is unreliable for box drawing and
;;;; emoji, and there is no portable way to change it. Owning the encoder avoids that on every
;;;; implementation.

(in-package #:tuilisp-ansi)

(defconstant +flush-threshold+ 32768
  "Number of characters buffered before the stream writes without being asked to.")

(defclass utf8-output-stream (trivial-gray-streams:fundamental-character-output-stream)
  ((sink :initarg :sink :reader stream-sink)
   (buffer :initform (make-array 4096 :element-type 'character :adjustable t :fill-pointer 0)
           :reader stream-buffer)))

(defun make-utf8-output-stream (sink)
  "A character output stream that calls SINK with each chunk of output as a vector of
(unsigned-byte 8) when flushed."
  (make-instance 'utf8-output-stream :sink sink))

(defun flush-utf8-stream (stream)
  (let ((buffer (stream-buffer stream)))
    (when (plusp (length buffer))
      (let ((octets (babel:string-to-octets buffer :encoding :utf-8)))
        (setf (fill-pointer buffer) 0)
        (funcall (stream-sink stream) octets)))))

(defmethod trivial-gray-streams:stream-write-char ((stream utf8-output-stream) char)
  (vector-push-extend char (stream-buffer stream))
  (when (>= (length (stream-buffer stream)) +flush-threshold+)
    (flush-utf8-stream stream))
  char)

(defmethod trivial-gray-streams:stream-write-string
    ((stream utf8-output-stream) string &optional (start 0) end)
  (let ((buffer (stream-buffer stream)))
    (loop for i from start below (or end (length string))
          do (vector-push-extend (char string i) buffer))
    (when (>= (length buffer) +flush-threshold+)
      (flush-utf8-stream stream)))
  string)

(defmethod trivial-gray-streams:stream-line-column ((stream utf8-output-stream))
  nil)

(defmethod trivial-gray-streams:stream-finish-output ((stream utf8-output-stream))
  (flush-utf8-stream stream))

(defmethod trivial-gray-streams:stream-force-output ((stream utf8-output-stream))
  (flush-utf8-stream stream))

(defmethod trivial-gray-streams:stream-clear-output ((stream utf8-output-stream))
  (setf (fill-pointer (stream-buffer stream)) 0))
