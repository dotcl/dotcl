;;; The decimal literal [sign] digit* . digit* m [sign] digit+ : 1.50m0 is a decimal with scale 2.
;;; The point and the exponent are required, the digits are base 10 whatever *READ-BASE* is, and
;;; the scale is the number of fraction digits less the exponent (never below 0).

(defun %dx-scale (d) (ldb (byte 8 16) (aref (dotnet:static "System.Decimal" "GetBits" d) 3)))

(defun %dx-read (string &optional (base 10))
  (let ((*read-base* base)) (read-from-string string)))

(defun %dx-info (string &optional (base 10))
  (let ((v (%dx-read string base)))
    (if (dotcl:decimalp v) (list (rational v) (%dx-scale v)) (list :not-decimal (type-of v)))))

(deftest decimal-exponent-syntax.values-and-scale
  (mapcar #'%dx-info '("1.50m0" "1.50m1" "1.5m1" "1.5m2" "1.m-2" ".5m0" "-1.50m0" "+1.5m0"
                       "15.m0" "0.m0" "1.50M0" "1.50m-1" "12.345m-3" "1.m3"))
  ((3/2 2) (15 1) (15 0) (150 0) (1/100 2) (1/2 1) (-3/2 2) (3/2 1)
   (15 0) (0 0) (3/2 2) (3/20 3) (12345/1000000 6) (1000 0)))

(deftest decimal-exponent-syntax.same-in-every-base
  (let ((expected (%dx-info "1.50m0")))
    (loop for base in '(2 8 10 16 22 23 36) collect (equal expected (%dx-info "1.50m0" base))))
  (t t t t t t t))

(deftest decimal-exponent-syntax.not-a-decimal
  (list (type-of (%dx-read "1m0")) (type-of (%dx-read "1.50m")) (type-of (%dx-read "1.5m1x"))
        (type-of (%dx-read "12m3")) (type-of (%dx-read "1/2m0")) (type-of (%dx-read "1.5mm0"))
        (type-of (%dx-read "m0")) (type-of (%dx-read ".m0")) (type-of (%dx-read "1.m"))
        (type-of (%dx-read "1.5m+")) (type-of (%dx-read "1.5m-")))
  (symbol symbol symbol symbol symbol symbol symbol symbol symbol symbol symbol))

(deftest decimal-exponent-syntax.base-36-integer-unchanged
  (list (%dx-read "1m0" 36) (%dx-read "12m3" 36) (type-of (%dx-read "1m0" 16)))
  (2088 50043 symbol))

(deftest decimal-exponent-syntax.errors
  (mapcar (lambda (s) (handler-case (progn (%dx-read s) :read) (reader-error () :reader-error)))
          '("1.0m29" "79228162514264337593543950336.m0" "1.50m-30" "1.m-29" "1.5m5000"
            "0.00000000000000000000000000001m0"))
  (:reader-error :reader-error :reader-error :reader-error :reader-error :reader-error))

(deftest decimal-exponent-syntax.limits-read
  (list (%dx-info "79228162514264337593543950335.m0") (%dx-info "7.9228162514264337593543950335m0")
        (%dx-info "0.0000000000000000000000000001m0") (%dx-info "1.m-28"))
  ((79228162514264337593543950335 0) (79228162514264337593543950335/10000000000000000000000000000 28)
   (1/10000000000000000000000000000 28) (1/10000000000000000000000000000 28)))

(deftest decimal-exponent-syntax.print-reads-back
  (list (mapcar (lambda (s) (prin1-to-string (%dx-read s))) '("1.50m0" "15.m0" ".5m0" "-0.250m0" "1.50m1" "0.00m0" "+1.5m2" "79228162514264337593543950335.m0"
                                                       "-7.9228162514264337593543950335m0" "1.m-28"))
        (eql (%dx-read "1.50m0") (%dx-read (prin1-to-string (%dx-read "1.50m0"))))
        (eql (%dx-read "15.m0") (%dx-read (prin1-to-string (%dx-read "15.m0"))))
        (= (%dx-read "1.50m0") 3/2))
  (("1.50m0" "15.m0" "0.5m0" "-0.250m0" "15.0m0" "0.00m0" "150.m0" "79228162514264337593543950335.m0"
    "-7.9228162514264337593543950335m0" "0.0000000000000000000000000001m0")
   t t t))

(deftest decimal-exponent-syntax.in-source-forms
  (list (listp (eval (read-from-string "(list 1.25m0)")))
        (let ((v (first (eval (read-from-string "(list 1.25m0 2)"))))) (list (rational v) (%dx-scale v)))
        (prin1-to-string (%dx-read "1.50m0")))
  (t (5/4 2) "1.50m0"))

(deftest decimal-exponent-syntax.symbol-names-stay-escaped
  (list (prin1-to-string (intern "1.5M0" :cl-user)) (symbolp (intern "1.5M0" :cl-user))
        (prin1-to-string (%dx-read "|1.5m0|")))
  ("|1.5M0|" t "|1.5m0|"))

(deftest decimal-exponent-syntax.read-suppress
  (let ((*read-suppress* t)) (list (%dx-read "1.50m0") (%dx-read "1.0m29")))
  (nil nil))
