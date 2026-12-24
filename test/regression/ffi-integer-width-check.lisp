;;; An integer argument of dotnet:%ffi-call that does not fit the declared width is an error that names the value and
;;; the type; it used to be cut to the low bits and passed (abs(2^40) was abs(0)). A value in the signed or the
;;; unsigned range of the width still passes as in C (-1 and 4294967295 for a 32-bit parameter).

(defvar *fiw-libc*
  #+windows "msvcrt"
  #+darwin "libc"
  #-(or windows darwin) "libc.so.6")

(defun %fiw-message (thunk)
  (handler-case (progn (funcall thunk) "")
    (error (e) (princ-to-string e))))

(deftest-compiled-only ffi-integer-width-check.too-wide-is-an-error
  (list (let ((m (%fiw-message (lambda () (dotnet:%ffi-call *fiw-libc* "abs" '(:int) :int (expt 2 40))))))
          (and (search "does not fit :int32" m) (search "1099511627776" m) t))
        (let ((m (%fiw-message (lambda () (dotnet:%ffi-call *fiw-libc* "toupper" '(:int) :int 4294967296)))))
          (and (search "does not fit :int32" m) t))
        (let ((m (%fiw-message (lambda () (dotnet:%ffi-call *fiw-libc* "abs" '(:int) :int -2147483649)))))
          (and (search "does not fit :int32" m) t)))
  (t t t))

(deftest-compiled-only ffi-integer-width-check.values-in-either-range-pass
  (list (dotnet:%ffi-call *fiw-libc* "abs" '(:int) :int -2147483647)
        (dotnet:%ffi-call *fiw-libc* "abs" '(:int) :int 2147483647)
        (dotnet:%ffi-call *fiw-libc* "abs" '(:int) :int 4294967295)
        (dotnet:%ffi-call *fiw-libc* "toupper" '(:int) :int 97)
        (dotnet:%ffi-call *fiw-libc* "labs" '(:long) :long -9))
  (2147483647 2147483647 1 65 9))
