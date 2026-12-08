;;;; ansi/windows.lisp
;;;;
;;;; Windows console: kernel32 only. Output gets VT processing so the ANSI backend works as
;;;; on Unix; input loses line editing and echo.

(in-package #:tuilisp-ansi)

(defconstant +std-input-handle+ (ldb (byte 32 0) -10))
(defconstant +std-output-handle+ (ldb (byte 32 0) -11))
(defconstant +enable-processed-input+ #x1)
(defconstant +enable-line-input+ #x2)
(defconstant +enable-echo-input+ #x4)
(defconstant +enable-virtual-terminal-input+ #x200)
(defconstant +enable-processed-output+ #x1)
(defconstant +enable-virtual-terminal-processing+ #x4)
(defconstant +cp-utf8+ 65001)

(defun windows-std-handle (id)
  (ccall "GetStdHandle" :pointer (:uint32 id)))

(defun windows-console-mode (handle)
  "The console mode of HANDLE, or NIL if it is not a console (a pipe or a file)."
  (cffi:with-foreign-object (mode :uint32)
    (unless (zerop (ccall "GetConsoleMode" :int (:pointer handle) (:pointer mode)))
      (cffi:mem-ref mode :uint32))))

(defun windows-set-console-mode (handle mode)
  (unless (zerop (ccall "SetConsoleMode" :int (:pointer handle) (:uint32 mode)))
    t))

(defun windows-window-size ()
  "Columns and rows of the visible console window, or NIL if stdout is not a console."
  (cffi:with-foreign-object (info :int16 11)  ; CONSOLE_SCREEN_BUFFER_INFO, 22 bytes
    (unless (zerop (ccall "GetConsoleScreenBufferInfo" :int
                          (:pointer (windows-std-handle +std-output-handle+)) (:pointer info)))
      ;; srWindow is at word 5: Left, Top, Right, Bottom.
      (let ((cols (1+ (- (cffi:mem-aref info :int16 7) (cffi:mem-aref info :int16 5))))
            (rows (1+ (- (cffi:mem-aref info :int16 8) (cffi:mem-aref info :int16 6)))))
        (when (and (plusp cols) (plusp rows))
          (values cols rows))))))

(defun windows-enter-raw-mode ()
  "Switch the console to raw input, VT output and the UTF-8 code page. Returns a function
that restores what was changed. Handles that are not consoles are left alone, so output
redirected to a file still works; NIL is returned if there was nothing to change."
  (let* ((in (windows-std-handle +std-input-handle+))
         (out (windows-std-handle +std-output-handle+))
         (old-in (windows-console-mode in))
         (old-out (windows-console-mode out))
         (old-cp (ccall "GetConsoleOutputCP" :uint32))
         (done nil)
         (restore (lambda ()
                    (unless done
                      (setf done t)
                      (when old-out (windows-set-console-mode out old-out))
                      (when old-in (windows-set-console-mode in old-in))
                      (when (plusp old-cp) (ccall "SetConsoleOutputCP" :int (:uint32 old-cp)))))))
    (when (or old-in old-out)
      (handler-bind ((error (lambda (condition)
                              (declare (ignore condition))
                              (funcall restore))))
        (when old-out
          (unless (windows-set-console-mode out (logior old-out +enable-processed-output+
                                                        +enable-virtual-terminal-processing+))
            (error "This console does not support virtual terminal sequences.")))
        (when old-in
          (let ((raw (logandc2 old-in (logior +enable-line-input+ +enable-echo-input+
                                              +enable-processed-input+))))
            ;; VT input is optional: older consoles lack it and keys then arrive as records.
            (or (windows-set-console-mode in (logior raw +enable-virtual-terminal-input+))
                (windows-set-console-mode in raw))))
        (ccall "SetConsoleOutputCP" :int (:uint32 +cp-utf8+)))
      restore)))

(defun windows-write-octets (octets)
  (let ((handle (windows-std-handle +std-output-handle+))
        (length (length octets))
        (start 0))
    (cffi:with-pointer-to-vector-data (pointer octets)
      (cffi:with-foreign-object (written :uint32)
        (loop while (< start length)
              do (when (zerop (ccall "WriteFile" :int (:pointer handle)
                                     (:pointer (cffi:inc-pointer pointer start))
                                     (:uint32 (- length start)) (:pointer written)
                                     (:pointer (cffi:null-pointer))))
                   (error "WriteFile to standard output failed."))
                 (incf start (cffi:mem-ref written :uint32)))))))
