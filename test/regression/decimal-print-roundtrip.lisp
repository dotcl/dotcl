;;; A decimal prints as <digits>m0 (1.50m0, and 15.m0 for scale 0) and the token reads back as the same decimal, scale
;;; included, whatever *PRINT-BASE*, *PRINT-RADIX*, *PRINT-READABLY* and *READ-BASE* are.

(defun %dpr-bits (d) (coerce (dotnet:static "System.Decimal" "GetBits" d) 'list))
(defun %dpr-make (lo mid hi neg scale)
  (dotnet:static "DotCL.LispDecimal" "FromBits" lo mid hi (+ (ash scale 16) (if neg -2147483648 0))))

(deftest decimal-print-roundtrip.printed-form
  (mapcar (lambda (d) (prin1-to-string d))
          (list (%dpr-make 150 0 0 nil 2) (%dpr-make 15 0 0 nil 0) (%dpr-make 25 0 0 t 2) (%dpr-make 5 0 0 nil 1)
                (%dpr-make 0 0 0 nil 2) (%dpr-make -1 -1 -1 nil 0) (%dpr-make -1 -1 -1 t 0)
                (%dpr-make -1 -1 -1 nil 28) (%dpr-make -1 -1 -1 t 28) (%dpr-make 1 0 0 nil 28) (%dpr-make 0 0 0 nil 28)))
  ("1.50m0" "15.m0" "-0.25m0" "0.5m0" "0.00m0" "79228162514264337593543950335.m0" "-79228162514264337593543950335.m0"
   "7.9228162514264337593543950335m0" "-7.9228162514264337593543950335m0" "0.0000000000000000000000000001m0"
   "0.0000000000000000000000000000m0"))

(defun %dpr-state (seed) (list (mod (* seed 2654435761) 4294967296)))
(defun %dpr-next (box) (setf (car box) (mod (+ (* (car box) 6364136223846793005) 1442695040888963407) 18446744073709551616)) (ash (car box) -33))

(deftest decimal-print-roundtrip.random-values-every-print-and-read-base
  (let ((box (list 12345)) (bad 0) (n 0))
    (dotimes (i 400)
      (let* ((w (lambda () (- (mod (%dpr-next box) 4294967296) 2147483648)))
             (kind (mod (%dpr-next box) 4))
             (d (%dpr-make (funcall w) (if (< kind 1) 0 (funcall w)) (if (< kind 2) 0 (funcall w))
                           (evenp (%dpr-next box)) (mod (%dpr-next box) 29)))
             (s (prin1-to-string d)))
        (unless (equal s (let ((*print-base* 16) (*print-radix* t) (*print-readably* t)) (prin1-to-string d))) (incf bad))
        (unless (equal s (let ((*print-base* 2)) (princ-to-string d))) (incf bad))
        (dolist (rb '(2 10 16 36))
          (incf n)
          (let ((r (let ((*read-base* rb)) (read-from-string s))))
            (unless (and (dotcl:decimalp r) (equal (%dpr-bits r) (%dpr-bits d))) (incf bad))))))
    (list n bad))
  (1600 0))

(deftest decimal-print-roundtrip.read-forms-and-errors
  (flet ((tryr (s) (handler-case (let ((v (read-from-string s))) (if (dotcl:decimalp v) (list (rational v) (ldb (byte 8 16) (aref (dotnet:static "System.Decimal" "GetBits" v) 3))) (type-of v)))
                     (reader-error () :reader-error))))
    (mapcar #'tryr '(".5m0" "15.m0" "+1.50m+1" "-1.50m-1" "1.50m1" "1.m-28" "1.m-29" "0.1m-28" "1.m1001" "79228162514264337593543950336.m0"
                     "1m0" "1.5m" "m0" "1.5d0" "1.5e0")))
  ((1/2 1) (15 0) (15 1) (-3/20 3) (15 1) (1/10000000000000000000000000000 28) :reader-error :reader-error :reader-error :reader-error
   symbol symbol symbol double-float single-float))

(deftest decimal-print-roundtrip.in-a-list-and-with-standard-syntax
  (let ((d (read-from-string "1.50m0")))
    (list (prin1-to-string (list d (vector d) (cons d 15.m0)))
          (with-standard-io-syntax (prin1-to-string d))
          (with-standard-io-syntax (eql d (read-from-string (prin1-to-string d))))
          (format nil "~A ~S ~D" d d d)
          (princ-to-string d)
          (write-to-string d :base 16 :radix t)))
  ("(1.50m0 #(1.50m0) (1.50m0 . 15.m0))" "1.50m0" t "1.50m0 1.50m0 1.50m0" "1.50m0" "1.50m0"))
