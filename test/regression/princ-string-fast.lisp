;;; PRINC-TO-STRING of a string is a fresh copy of its characters, answered without binding *PRINT-READABLY* and
;;; running the printer (yason's encoder asks for the name of every key of every object: 18000 times an encode,
;;; 85 -> 11 ns each). The same string for every kind of string, printer variable and caller.

(setf dotcl:*save-sil* nil)
(defun %ps-fast () (dotnet:static "DotCL.Runtime" "GetPrincStringFastPaths"))
(declaim (notinline ps-princ))
(defun ps-princ (x) (princ-to-string x))

(deftest-compiled-only princ-string-fast.counter
  (let ((n0 (%ps-fast)) (*print-pprint-dispatch* (copy-pprint-dispatch nil)))
    (dotimes (i 100) (ps-princ "abc"))
    (dotimes (i 100) (ps-princ (copy-seq "owner")))
    (let ((m (- (%ps-fast) n0)))
      (ps-princ 12345) (ps-princ 'sym) (ps-princ #\a) (ps-princ '(1 2))
      (ps-princ (make-array 3 :element-type 'character :adjustable t :fill-pointer 3 :initial-contents "xyz"))
      (list m (- (%ps-fast) n0 m))))
  (200 1))

(deftest princ-string-fast.values
  (let ((s (copy-seq "hello")) (mixed (coerce '(#\a #\" #\\ #\Newline #\b) 'string)))
    (list (ps-princ "abc") (ps-princ "") (ps-princ s) (not (eq s (ps-princ s))) (string= s (ps-princ s))
          (ps-princ mixed) (length (ps-princ mixed))
          (ps-princ (string (code-char 233))) (char-code (char (ps-princ (string (code-char 955))) 0))
          (let ((*print-escape* t)) (ps-princ "q\"x")) (let ((*print-readably* t)) (ps-princ "r"))
          (let ((*print-pretty* t)) (ps-princ "p")) (let ((*print-case* :downcase)) (ps-princ "CASE"))
          (let ((*print-base* 2) (*print-radix* t)) (ps-princ "B")) (let ((*print-circle* t)) (ps-princ "c"))
          (type-of (ps-princ "abc")) (simple-string-p (ps-princ "abc"))
          (let* ((a (ps-princ s))) (setf (char a 0) #\J) (list a s))
          (ps-princ (coerce "base" 'base-string))
          (ps-princ (make-array 3 :element-type 'character :adjustable t :fill-pointer 3 :initial-contents "xyz"))
          (ps-princ 12345) (ps-princ 'sym) (ps-princ :kw) (ps-princ #\a) (ps-princ '(1 "a" b)) (ps-princ nil)
          (mapcar #'princ-to-string '("a" 1 b))))
  ("abc" "" "hello" t t #.(coerce '(#\a #\" #\\ #\Newline #\b) 'string) 5 #.(string (code-char 233)) 955
   "q\"x" "r" "p" "CASE" "B" "c" (simple-array character (3)) t ("Jello" "hello") "base" "xyz"
   "12345" "SYM" "KW" "a" "(1 a B)" "NIL" ("a" "1" "B")))

;; A pprint dispatch table with an entry takes the string through the printer (and the table's function runs)
(deftest-compiled-only princ-string-fast.dispatch-table-wins
  (let ((table (copy-pprint-dispatch nil)) (n0 (%ps-fast)))
    (set-pprint-dispatch 'string (lambda (s x) (declare (ignore x)) (write-string "<custom>" s)) 0 table)
    (list (let ((*print-pprint-dispatch* table) (*print-pretty* t)) (ps-princ "x"))
          (- (%ps-fast) n0)
          (let ((*print-pprint-dispatch* table) (*print-pretty* nil)) (ps-princ "x"))
          (- (%ps-fast) n0)))
  ("<custom>" 0 "x" 1))
