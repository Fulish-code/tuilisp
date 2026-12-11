;;;; tests/float.lisp
;;;;
;;;; FLOAT-DISPLAY-STRING must print what Rust's Display prints, on every implementation, so it
;;;; does not use the implementation's float printer. Expected values come from Python:
;;;; for doubles, the plain-notation form of repr(x) (which is the shortest round-trip string);
;;;; for single-floats, numpy.format_float_positional(numpy.float32(x), unique=True), also the
;;;; shortest round-trip string. Rust's Display for f32/f64 prints the same digits.

(in-package #:tuilisp/tests)

(def-suite float :in tuilisp)
(in-suite float)

(defun fraction (zeros digits)
  "The plain notation of 0.000...DIGITS with ZEROS zeros after the point."
  (concatenate (quote string) "0." (make-string zeros :initial-element (code-char 48)) digits))

(defun whole (digits zeros)
  "The plain notation of the integer DIGITS followed by ZEROS zeros."
  (concatenate 'string digits (make-string zeros :initial-element (code-char 48))))

(defun fds (float) (tuilisp::float-display-string float))

(test float-display-double
  (do-cases ((value text)
             (least-positive-double-float (fraction 323 "5"))
             (most-positive-double-float (whole "17976931348623157" 292))
             (0.1d0 "0.1")
             (0.3d0 "0.3")
             ((/ 1d0 3) "0.3333333333333333")
             (123456.789d0 "123456.789")
             ;; the double nearest to 1e23, built from its exact integer value: ECL's reader
             ;; reads the literal 1d23 as the next double up
             ((coerce 99999999999999991611392 'double-float) "100000000000000000000000")
             (9007199254740993d0 "9007199254740992")
             (9007199254740992d0 "9007199254740992")
             (4.35d0 "4.35")
             (5d-5 "0.00005")
             (1d-7 "0.0000001")
             (1d21 "1000000000000000000000")
             (2d0 "2")
             (1d0 "1")
             (0.5d0 "0.5")
             ((expt 2d0 -1022) (fraction 307 "22250738585072014"))
             ((expt 2d0 -1021) (fraction 307 "4450147717014403"))
             ((expt 2d0 63) "9223372036854776000")
             (least-positive-double-float (fraction 323 "5"))
             ((* 3 least-positive-double-float) (fraction 322 "15"))
             (100d0 "100")
             ;; 1.5d300, built from its parts: Mezzano's reader is off by a few units in the last place
             ((scale-float (float 5043654821435445 1d0) 945) (whole "15" 299))
             (-0.25d0 "-0.25")
             (-1.5d10 "-15000000000")
             ;; exact ties between two shortest candidates: Rust (checked with rustc) rounds up,
             ;; Python's repr gives .62 and .3 below
             (258190739096217.625d0 "258190739096217.63")
             (808561358286522.25d0 "808561358286522.3"))
    (is (string= text (fds value)))))

(test float-display-largest-denormal
  ;; Mezzano's arithmetic on denormals gives malformed floats: skip where the value is not exact
  (let ((value (* (1- (expt 2 52)) least-positive-double-float)))
    (when (= (rational value) (* (1- (expt 2 52)) (expt 2 -1074)))
      (is (string= (fraction 307 "2225073858507201") (fds value))))))

(test float-display-single
  (do-cases ((value text)
             (1.5f10 "15000000000")
             (1.1754944f-38 (fraction 37 "11754944"))
             (3.4028235f38 "340282350000000000000000000000000000000")
             (0.1f0 "0.1")
             (0.3f0 "0.3")
             ((/ 1f0 3) "0.33333334")
             (16777216f0 "16777216")
             (16777217f0 "16777216")
             (1f10 "10000000000")
             (1f23 "100000000000000000000000")
             ((expt 2f0 -126) (fraction 37 "11754944"))
             ((expt 2f0 -125) (fraction 37 "23509887"))
             ((expt 2f0 100) "1267650600000000000000000000000")
             (123456.789f0 "123456.79")
             (7.0f-5 "0.00007")
             (least-positive-single-float (fraction 44 "1"))
             (-2.5f0 "-2.5"))
    (is (string= text (fds value)))))

(test float-display-zero
  (is (string= "0" (fds 0d0)))
  (is (string= "0" (fds 0f0)))
  (is (string= "-0" (fds -0d0)))
  (is (string= "-0" (fds -0f0))))

(test float-display-parameters-do-not-matter
  (let ((*read-default-float-format* 'double-float)
        (*print-base* 16)
        (*print-radix* t)
        (*print-case* :downcase))
    (is (string= "15000000000" (fds 1.5f10)))
    (is (string= "0.1" (fds 0.1d0)))
    (is (string= "10" (fds 1d1)))))

(test float-display-limits
  (is (string= (whole "17976931348623157" 292) (fds most-positive-double-float)))
  (is (string= (fraction 323 "5") (fds least-positive-double-float)))
  (is (string= (whole "34028235" 31) (fds most-positive-single-float)))
  (is (string= (fraction 44 "1") (fds least-positive-single-float)))
  (is (string= (fraction 37 "11754944") (fds least-positive-normalized-single-float))))

(test debug-output-ignores-printer-variables
  ;; The printed form of an object must not depend on what the user set.
  (let ((*print-case* :downcase)
        (*print-base* 16)
        (*print-radix* t)
        (*print-pretty* t)
        (*package* (find-package '#:cl-user)))
    (is (string= "#<RGB #FF0000>" (prin1-to-string (rgb 255 0 0))))
    (is (string= "#<RECT 3x4+1+2>" (prin1-to-string (rect 1 2 3 4))))
    (is (string= "#<POS 1 2>" (prin1-to-string (pos 1 2))))
    (is (string= "#<STYLE :FG :RED :ADD-MODIFIER :BOLD>"
                 (prin1-to-string (style :fg :red :add-modifier :bold))))
    (is (string= "#<SPAN \"test\">" (prin1-to-string (span "test"))))))

(test debug-output-is-one-line
  ;; the pretty printer must not break long objects into lines, whatever the right margin
  (let ((*print-right-margin* 20))
    (let ((printed (prin1-to-string
                    (text (format nil "~{~A~^~%~}" (loop for i below 30 collect "a long line of text"))))))
      (is (null (find #\Newline printed))))))
