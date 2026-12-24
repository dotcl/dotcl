;;; READ-FROM-STRING of a string that is one exponent float, one ratio or one bignum token reads it without a
;;; stream, a reader or a token string. The oracle for every token is the long way: the same text with a leading
;;; space goes through the reader, and must give the same object, of the same type, and the same position
;;; (one further). Errors must be the same errors.

(defun rfp-bytes () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(defun rfp-allocation (text n)
  (read-from-string text)
  (/ (min-allocated-bytes-logged (lambda () (dotimes (i n) (read-from-string text)))) n 1d0))

(deftest-compiled-only read-from-string-plain-numbers.allocation
  (list (< (rfp-allocation "1.5d0" 2000) 200)
        (< (rfp-allocation "1e10" 2000) 200)
        (< (rfp-allocation "22/7" 2000) 200)
        (< (rfp-allocation "123456789012345678901234567890" 2000) 300))
  (t t t t))

(defun rfp-try (text)
  (handler-case
      (multiple-value-bind (v pos) (read-from-string text)
        (list v (typecase v (integer (quote integer)) (ratio (quote ratio)) (double-float (quote double-float)) (single-float (quote single-float)) (null (quote null)) (t (quote other))) pos))
    (reader-error () :reader-error)
    (end-of-file () :eof)
    (error () :error)))

(defun rfp-same-p (token)
  "TOKEN read directly and read with a leading space (through the reader) agree."
  (let ((direct (rfp-try token))
        (long (rfp-try (concatenate 'string " " token))))
    (if (consp direct)
        (and (consp long)
             (eql (first direct) (first long))
             (equal (second direct) (second long))
             (= (third direct) (1- (third long))))
        (eq direct long))))

(defvar *rfp-tokens*
  '("1.5d0" "1e10" "1E10" "1.5e3" "-1.5e3" "+1.5e3" "1.5E-3" "1e+5" "1e-5" "007e2" "0e0" "0.0d0" "-0.0d0" "-0e0" ".5e1"
    "1d0" "1f0" "1s0" "1l0" "2.5s0" "3.25f2" "6.02d23" "1.7976931348623157d308" "1.7976931348623159d308"
    "4.9d-324" "1d-400" "2.2250738585072014d-308" "3.4028235e38" "3.4028236e38" "1e39" "1d309" "1e-50" "1e-46"
    "0.30000000000000004d0" "0.1d0" "123456789.123456789d0" "9007199254740993d0" "1.00000017881393432617187499e0"
    "22/7" "-22/7" "+22/7" "4/2" "0/5" "-0/5" "1/0" "3/-4" "3/4/5" "123456789012345678901/7" "7/123456789012345678901"
    "123456789012345678901234567890" "-123456789012345678901234567890" "+123456789012345678901234567890"
    "1234567890123456789" "-1234567890123456789" "999999999999999999" "4611686018427387904" "9223372036854775808"
    "1e" "1e+" "e5" "1ee5" "1d5x" "1.5.2e3" "1.e5" "1e5.5" "1/2/3" "+" "-" "1e123456" "--1e5"))

(deftest read-from-string-plain-numbers.agree-with-the-reader
  (remove-if #'rfp-same-p *rfp-tokens*)
  nil)

(deftest read-from-string-plain-numbers.values
  (list (rfp-try "1.5d0") (rfp-try "1e10") (rfp-try "22/7") (rfp-try "-6/4")
        (rfp-try "123456789012345678901234567890") (rfp-try "-0.0d0")
        (rfp-try "1e309") (rfp-try "1/0") (rfp-try "2.5s0") (rfp-try "1d-400"))
  ((1.5d0 double-float 5) (1.0e10 single-float 4) (22/7 ratio 4) (-3/2 ratio 4)
   (123456789012345678901234567890 integer 30) (-0.0d0 double-float 6)
   :reader-error :reader-error (2.5 single-float 5) (0.0d0 double-float 6)))

(deftest read-from-string-plain-numbers.dynamic-state
  (list (let ((*read-default-float-format* 'double-float)) (rfp-try "1e5"))
        (let ((*read-default-float-format* 'double-float)) (rfp-try "1.5f0"))
        (let ((*read-base* 16)) (rfp-try "1e5"))
        (let ((*read-base* 16)) (rfp-try "22/7"))
        (let ((*read-base* 8)) (rfp-try "17/10"))
        (let ((*read-suppress* t)) (rfp-try "1e5"))
        (let ((*readtable* (copy-readtable)))
          (set-syntax-from-char #\e #\a)
          (rfp-try "1e5"))
        (let ((*readtable* (copy-readtable)))
          (setf (readtable-case *readtable*) :preserve)
          (rfp-try "1e5")))
  ((1.0d5 double-float 3) (1.5 single-float 5) (485 integer 3) (34/7 ratio 4) (15/8 ratio 5) (nil null 3)
   (100000.0 single-float 3) (100000.0 single-float 3)))
