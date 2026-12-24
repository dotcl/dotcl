;;; (FORMAT NIL control args...) with a control string of literal text and plain ~A / ~S / ~D (also ~~ and ~%)
;;; on plain atoms (numbers, strings, symbols, characters) is run without the directive parser; the text
;;; is what the general path prints, under every printer setting that could change it.

(setf dotcl:*save-sil* t)

(defvar *fns-str* "a\"b\\c")
(defvar *fns-uni* (coerce (list #\h (code-char 233) (code-char 20320)) 'string))

(deftest format-nil-simple.plain-values
  (list (format nil "~a" 42) (format nil "~a" "str") (format nil "~a" :kw) (format nil "~a" 'sym)
        (format nil "~a" nil) (format nil "~a" t) (format nil "~a" #\x) (format nil "~a" 1.5d0)
        (format nil "x=~a" 7) (format nil "~a~a" 1 "b") (format nil "~a-~a-~a" 1 2 3) (format nil "~a~a~a~a" 1 2 3 4)
        (format nil "<~s>" "q") (format nil "<~s>" 12) (format nil "<~s>" 'sym) (format nil "<~s>" :kw)
        (format nil "~d" 5) (format nil "~d~d" 1 2) (format nil "n=~d." -17) (format nil "~a" (expt 10 30))
        (format nil "~d" (expt 10 30)) (string= (format nil "~a" most-negative-fixnum) (princ-to-string most-negative-fixnum)) (format nil "~a" 0))
  ("42" "str" "KW" "SYM" "NIL" "T" "x" "1.5d0"
   "x=7" "1b" "1-2-3" "1234" "<\"q\">" "<12>" "<SYM>" "<:KW>" "5" "12" "n=-17." "1000000000000000000000000000000"
   "1000000000000000000000000000000" t "0"))

(deftest format-nil-simple.escapes-and-text
  (list (format nil "~s" *fns-str*) (format nil "~a" *fns-str*) (format nil "~a|~s" *fns-uni* *fns-uni*)
        (format nil "~~~a~~" 1) (format nil "a~%b~a~%" 2) (format nil "~a" "") (format nil "~s" "")
        (format nil "no directive") (format nil "~a" (make-string 3 :initial-element #\z)))
  ("\"a\\\"b\\\\c\"" "a\"b\\c" #.(concatenate (quote string) "h" (string (code-char 233)) (string (code-char 20320)) "|\"h" (string (code-char 233)) (string (code-char 20320)) "\"") "~1~" "a
b2
" "" "\"\"" "no directive" "zzz"))

(deftest format-nil-simple.printer-variables
  (list (let ((*print-base* 16)) (format nil "~a ~s ~d" 255 255 255))
        (let ((*print-radix* t)) (format nil "~a ~s ~d" 10 10 10))
        (let ((*print-base* 2) (*print-radix* t)) (format nil "~a" 5))
        (let ((*print-case* :downcase)) (format nil "~a ~s" 'abc 'abc))
        (let ((*print-escape* nil)) (format nil "~s ~a" "q" "q"))
        (let ((*print-readably* t)) (format nil "~a ~s" "q" "q"))
        (let ((*print-pretty* t)) (format nil "~a ~s ~d" 7 "q" 8))
        (let ((*print-length* 1) (*print-level* 0)) (format nil "~a ~s" 9 "z")))
  ("FF FF 255" "10. 10. 10" "#b101" "abc abc" "\"q\" q" "q \"q\"" "7 \"q\" 8" "9 \"z\""))

(deftest format-nil-simple.falls-back-to-the-general-path
  (list (handler-case (apply (function format) nil "~a~a" (quote (1))) (error () :error))
        (apply (function format) nil "~d" (quote ("x")))
        (format nil "~d" 1.5)
        (apply (function format) nil "~a" (quote (1 2 3)))
        (format nil "~a" (list 1 2)) (format nil "~s" (list "a" :b))
        (format nil "~5a|~a" 1 2) (format nil "~:a" nil) (format nil "~a ~r" 1 3)
        (format nil "~a" (make-array 2 :initial-element 0)))
  (:error "x" "1.5" "1" "(1 2)" "(\"a\" :B)" "1    |2" "()" "1 three" "#(0 0)"))

(deftest format-nil-simple.user-print-object-sees-no-change
  (let ((r '()))
    (defstruct (fns-box (:print-function (lambda (o s d) (declare (ignore o d)) (push :called r) (write-string "BOX" s)))))
    (list (format nil "x~a" (make-fns-box)) (format nil "~s~a" (make-fns-box) 1) (length r)))
  ("xBOX" "BOX1" 2))

(defun %fns-runs () (dotnet:static "DotCL.Runtime" "SimpleFormatRuns"))
(defvar *fns-i* 42) (defvar *fns-s* "abc")

(deftest-compiled-only format-nil-simple.counted
  ;; A PRINT-OBJECT method on a built-in class defined by an earlier test turns the simple path off for the
  ;; rest of the process (PrintObjectOnBuiltins stays set): the count is then not asked.
  (let* ((r0 (%fns-runs)) (live (progn (format nil "~a~a" 1 "b") (> (%fns-runs) r0))) (r1 (%fns-runs)))
    (format nil "~a~a" *fns-i* *fns-s*)
    (format nil "x=~a" *fns-i*)
    (format nil "~s" *fns-s*)               ; one directive and nothing else: the single-directive path
    (format nil "~a" (list 1))              ; a list: the general path
    (format nil "~5a" *fns-i*)              ; a parameter: the general path
    (let ((*print-pretty* t)) (format nil "~a~a" *fns-i* *fns-s*))      ; pretty with the standard table: the simple path
    (or (not live) (= (- (%fns-runs) r1) 3)))
  t)
