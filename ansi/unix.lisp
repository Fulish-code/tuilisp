;;;; ansi/unix.lisp
;;;;
;;;; Linux and macOS: termios and ioctl through libc. The termios struct differs between the
;;;; two, so it is kept as an opaque, generously sized block and only libc touches it.

(in-package #:tuilisp-ansi)

(defconstant +stdin-fd+ 0)
(defconstant +stdout-fd+ 1)
(defconstant +tcsaflush+ 2 "Same value on Linux and macOS.")
(defconstant +termios-bytes+ 256)

(defun winsize-request (&optional (os (uiop:operating-system)))
  "The TIOCGWINSZ ioctl request: 0x5413 on Linux, the BSD value on macOS and the BSDs. (Linux
on MIPS, PowerPC and SPARC uses the BSD value too, which this does not cover.)"
  (if (eq os :linux) #x5413 #x40087468))

(defun unix-tty-p (fd)
  (= 1 (ccall "isatty" :int (:int fd))))

(defun unix-window-size ()
  "Columns, rows, width in pixels and height in pixels of the terminal on stdout, or NIL."
  (when (unix-tty-p +stdout-fd+)
    (cffi:with-foreign-object (ws :uint16 4)
      (when (zerop (ccall "ioctl" :int (:int +stdout-fd+) (:unsigned-long (winsize-request))
                          (:pointer ws)))
        (let ((rows (cffi:mem-aref ws :uint16 0))
              (cols (cffi:mem-aref ws :uint16 1)))
          (when (and (plusp rows) (plusp cols))
            (values cols rows (cffi:mem-aref ws :uint16 2) (cffi:mem-aref ws :uint16 3))))))))

(defun unix-enter-raw-mode ()
  "Put the terminal on stdin in raw mode (cfmakeraw). Returns a function that restores the
saved settings, or NIL if stdin is not a terminal."
  (when (unix-tty-p +stdin-fd+)
    (let ((saved (cffi:foreign-alloc :uint8 :count +termios-bytes+))
          (raw (cffi:foreign-alloc :uint8 :count +termios-bytes+))
          (done nil))
      (flet ((free ()
               (cffi:foreign-free saved)
               (cffi:foreign-free raw)))
        (unless (zerop (ccall "tcgetattr" :int (:int +stdin-fd+) (:pointer saved)))
          (free)
          (error "tcgetattr failed on standard input."))
        (dotimes (i +termios-bytes+)
          (setf (cffi:mem-aref raw :uint8 i) (cffi:mem-aref saved :uint8 i)))
        (ccall "cfmakeraw" :void (:pointer raw))
        (unless (zerop (ccall "tcsetattr" :int (:int +stdin-fd+) (:int +tcsaflush+) (:pointer raw)))
          (free)
          (error "tcsetattr failed on standard input."))
        (lambda ()
          (unless done
            (setf done t)
            (ccall "tcsetattr" :int (:int +stdin-fd+) (:int +tcsaflush+) (:pointer saved))
            (free)))))))

(defun unix-errno ()
  "errno of the calling thread: __errno_location on Linux, __error on macOS and the BSDs."
  (let ((location (if (eq (uiop:operating-system) :linux) "__errno_location" "__error")))
    (cffi:mem-ref (ccall location :pointer) :int)))

(defun unix-write-octets (octets)
  (let ((length (length octets))
        (start 0))
    (cffi:with-pointer-to-vector-data (pointer octets)
      (loop while (< start length)
            do (let ((written (ccall "write" :long (:int +stdout-fd+)
                                     (:pointer (cffi:inc-pointer pointer start))
                                     (:unsigned-long (- length start)))))
                 (cond ((plusp written) (incf start written))
                       ((member (unix-errno) '(4 11 35)) ; EINTR, EAGAIN (Linux, macOS)
                        (sleep 0.001))
                       (t (error "write to standard output failed (errno ~D)."
                                 (unix-errno)))))))))

(defconstant +pollin+ 1)
(defconstant +eintr+ 4)

(defun unix-wait-stdin (seconds)
  "True if standard input can be read within SECONDS (0: do not wait, NIL: no limit). End of
file counts as readable."
  (let ((milliseconds (if seconds (ceiling (* seconds 1000)) -1)))
    ;; struct pollfd: int fd; short events; short revents
    (cffi:with-foreign-object (entry :uint8 8)
      (setf (cffi:mem-ref entry :int32 0) +stdin-fd+
            (cffi:mem-ref entry :int16 4) +pollin+
            (cffi:mem-ref entry :int16 6) 0)
      (let ((ready (ccall "poll" :int (:pointer entry) (:unsigned-long 1) (:int milliseconds))))
        (cond ((plusp ready) t)
              ((zerop ready) nil)
              ((= (unix-errno) +eintr+) nil)
              (t (error "poll on standard input failed (errno ~D)." (unix-errno))))))))

(defun unix-read-stdin (count)
  "Read at most COUNT bytes from standard input without waiting for more than are there.
Returns them as a vector of octets, an empty vector at end of file, or NIL if the call was
interrupted. Call UNIX-WAIT-STDIN first: this blocks when nothing is available."
  (cffi:with-foreign-object (buffer :uint8 count)
    (let ((read (ccall "read" :long (:int +stdin-fd+) (:pointer buffer) (:unsigned-long count))))
      (cond ((>= read 0)
             (let ((octets (make-array read :element-type '(unsigned-byte 8))))
               (dotimes (i read octets)
                 (setf (aref octets i) (cffi:mem-aref buffer :uint8 i)))))
            ((member (unix-errno) '(4 11 35)) nil) ; EINTR, EAGAIN (Linux, macOS)
            (t (error "read from standard input failed (errno ~D)." (unix-errno)))))))
