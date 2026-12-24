;;; One- and two-argument calls of STRING=, STRING-EQUAL, STRING-UPCASE, STRING-DOWNCASE and PRINC-TO-STRING call
;;; the runtime entry directly: no function lookup, no value mode, no values reset (the commonest string
;;; functions in quicklisp: 3147, 755, 603, 873 and 679 calls). Same answers as before for every kind of
;;; argument; a local function or a NOTINLINE declaration still decides what is called.

(setf dotcl:*save-sil* t)

(defun sdc-eq (a b) (string= a b))
(defun sdc-equal (a b) (string-equal a b))
(defun sdc-up (a) (string-upcase a))
(defun sdc-down (a) (string-downcase a))
(defun sdc-princ (a) (princ-to-string a))
(defun sdc-eq-key (a b) (string= a b :end1 3 :end2 3))
(defun sdc-notinline (a b) (declare (notinline string=)) (string= a b))

(setf dotcl:*save-sil* nil)

(defun %sdc-direct-p (fn) (not (search "GetFunctionBySymbol" (format nil "~S" (dotcl:function-sil fn)))))

(deftest-emitting-only string-direct-calls.compiled-direct
  (list (%sdc-direct-p #'sdc-eq) (%sdc-direct-p #'sdc-equal) (%sdc-direct-p #'sdc-up)
        (%sdc-direct-p #'sdc-down) (%sdc-direct-p #'sdc-princ)
        (%sdc-direct-p #'sdc-eq-key) (%sdc-direct-p #'sdc-notinline))
  (t t t t t nil nil))

(deftest string-direct-calls.string=
  (list (sdc-eq "abc" "abc") (sdc-eq "abc" "abd") (sdc-eq "abc" "ab") (sdc-eq "" "") (sdc-eq "abc" "ABC")
        (sdc-eq 'abc "ABC") (sdc-eq :abc "ABC") (sdc-eq #\a "a") (sdc-eq "a" #\a)
        (sdc-eq (coerce "abc" 'base-string) "abc")
        (sdc-eq (make-array 3 :element-type 'character :adjustable t :fill-pointer 3 :initial-contents "abc") "abc")
        (sdc-eq (make-array 5 :element-type 'character :adjustable t :fill-pointer 3 :initial-element #\a) "aaa")
        (sdc-eq-key "abcd" "abcz") (sdc-notinline "x" "x")
        (handler-case (sdc-eq 5 "5") (error () :type-error))
        (sdc-eq "a" nil))
  (t nil nil t nil t t t t t t t t t :type-error nil))

(deftest string-direct-calls.string-equal
  (list (sdc-equal "abc" "ABC") (sdc-equal "abc" "abd") (sdc-equal 'abc "AbC") (sdc-equal "" "")
        (sdc-equal #\a #\A) (sdc-equal (string (code-char 233)) (string (code-char 201)))
        (handler-case (sdc-equal 5 "5") (error () :type-error)))
  (t nil t t t t :type-error))

(deftest string-direct-calls.case
  (list (sdc-up "key1234") (sdc-up "") (sdc-up 'abc) (sdc-up #\a) (sdc-up "MiXed 12 !")
        (sdc-down "KEY1234") (sdc-down 'ABC) (sdc-down #\A) (sdc-down "")
        (length (sdc-up (string (code-char 233)))) (char-code (char (sdc-up (string (code-char 233))) 0))
        (char-code (char (sdc-down (string (code-char 201))) 0))
        (let ((s (copy-seq "abc"))) (sdc-up s) s)
        (type-of (sdc-up "ab")) (equal (sdc-up (coerce "ab" 'base-string)) "AB")
        (handler-case (sdc-up 5) (error () :type-error)) (handler-case (sdc-down nil) (error () :ok)))
  ("KEY1234" "" "ABC" "A" "MIXED 12 !" "key1234" "abc" "a" "" 1 201 233 "abc"
   (simple-array character (2)) t :type-error "nil"))

(deftest string-direct-calls.princ-to-string
  (list (sdc-princ 12345) (sdc-princ -7) (sdc-princ "str") (sdc-princ 'sym) (sdc-princ :kw) (sdc-princ 1.5)
        (sdc-princ 1/2) (sdc-princ '(1 "a" b)) (sdc-princ #\a) (sdc-princ nil) (sdc-princ (expt 10 25))
        (let ((*print-base* 16)) (sdc-princ 255))
        (let ((*print-case* :downcase)) (sdc-princ 'abc))
        (let ((*print-radix* t)) (sdc-princ 10))
        (let ((*print-pretty* nil)) (sdc-princ '(a b))))
  ("12345" "-7" "str" "SYM" "KW" "1.5" "1/2" "(1 a B)" "a" "NIL" "10000000000000000000000000"
   "FF" "abc" "10." "(A B)"))

;; A local function of the same name, and a shadowing flet inside a function, take precedence
(deftest string-direct-calls.local-function-wins
  (list (flet ((string= (a b) (list :mine a b))) (string= "x" "y"))
        (flet ((string-upcase (a) (list :up a))) (string-upcase "x"))
        (labels ((princ-to-string (a) (list :p a))) (princ-to-string 1))
        (macrolet ((string-equal (a b) `(list :m ,a ,b))) (string-equal 1 2)))
  ((:mine "x" "y") (:up "x") (:p 1) (:m 1 2)))

(deftest string-direct-calls.wrong-arity-and-funcall
  (list (string= "a" "a" :start1 0) (string-upcase "abcd" :start 1 :end 3) (string-downcase "ABCD" :end 2)
        (string-equal "abc" "xbc" :start1 1 :start2 1) (princ-to-string 12 )
        (funcall #'string= "q" "q") (apply #'string-upcase (list "q")) (mapcar #'princ-to-string '(1 2)))
  (t "aBCd" "abCD" t "12" t "Q" ("1" "2")))
