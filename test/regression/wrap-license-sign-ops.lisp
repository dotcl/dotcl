;;; (logand (OP (ash a 5)) mask) where (ash a 5) overflows int64 for some declared a: the mask asks for the low bits
;;; of the result, which licenses wrapped arithmetic for operations that are modular (+ - * ash-left logand logior
;;; logxor lognot) and for nothing else. ABS and SIGNUM read the sign, and a wrapped value has the wrong one:
;;; (logand (signum (ash a 5)) 255) was 1 for a = -378408372764554670, not 255.
;;; Every operation is compiled with the declared a, with an undeclared a, and with the operand hidden behind a
;;; function call (the generic arithmetic, the reference), and the three have to agree.

(declaim (notinline %wl-big))
(defun %wl-big (x) x)

(defmacro %wl-define-all ()
  (let ((templates
          '((abs %x) (signum %x) (- (abs %x)) (abs (- %x 1)) (abs (* %x 3))
            (if (minusp %x) 1 2) (if (plusp %x) 1 2) (if (zerop %x) 1 2)
            (if (< %x 5) 1 2) (if (>= %x -5) 1 2) (if (= %x 0) 1 2) (if (/= %x 7) 1 2)
            (min %x 7) (max %x 7) (min %x (* a 3)) (max %x (* a 3))
            (integer-length %x) (logcount %x) (if (logbitp 70 %x) 1 2) (if (logbitp 40 %x) 1 2)
            (ash %x -3) (ash %x -40) (ash (abs %x) -3) (ldb (byte 8 60) %x) (ldb (byte 8 0) %x)
            (floor %x 7) (ceiling %x 7) (round %x 7) (truncate %x 7) (mod %x 7) (rem %x 7) (mod %x -7)
            (isqrt (abs %x)) (gcd %x 12)
            (round (/ (float %x 1d0) 1d9))
            ;; Modular operations stay licensed, and give the same low bits.
            (+ %x 1) (* %x 3) (- %x) (logxor %x 12345) (lognot %x) (ash %x 2) (if (oddp %x) 1 2) (if (evenp %x) 1 2)))
        (names '()))
    `(progn
       ,@(loop for tpl in templates
               for i from 0
               for typed = (intern (format nil "%WL-TYPED-~D" i))
               for untyped = (intern (format nil "%WL-UNTYPED-~D" i))
               for ref = (intern (format nil "%WL-REF-~D" i))
               do (push (list typed untyped ref tpl) names)
               append `((defun ,typed (a)
                          (declare (type (integer -413345018437561467 32080898906980415) a))
                          (logand ,(subst '(ash a 5) '%x tpl) 4095))
                        (defun ,untyped (a)
                          (logand ,(subst '(ash a 5) '%x tpl) 4095))
                        (defun ,ref (a)
                          (logand ,(subst '(%wl-big (ash a 5)) '%x tpl) 4095))))
       (defparameter *%wl-names* ',(nreverse names)))))
(%wl-define-all)

(defparameter *%wl-inputs*
  '(-413345018437561467 -378408372764554670 -300000000000000000 -288230376151711745 -288230376151711744
    -221507472785912115 -123456789 -1 0 1 255 123456789
    31966390204334243 32080898906980415))

(deftest %wl-three-way
  (loop for (typed untyped ref tpl) in *%wl-names*
        append (loop for a in *%wl-inputs*
                     for r = (funcall ref a)
                     for ty = (funcall typed a)
                     for un = (funcall untyped a)
                     unless (and (eql r ty) (eql r un))
                       collect (list tpl a :ref r :typed ty :untyped un)))
  nil)

;; The cases that were wrong, with the values the generic arithmetic gives.
(deftest %wl-known-values
  (let ((a -378408372764554670))
    (list (%wl-typed-0 a) (%wl-typed-1 a)
          (funcall (lambda (a) (declare (type (integer -413345018437561467 32080898906980415) a))
                     (logand (abs (* a 40)) 4095))
                   a)
          (funcall (lambda (a) (declare (type (integer -413345018437561467 32080898906980415) a))
                     (logand (signum (* a 40)) 255))
                   a)
          (funcall (lambda (a) (declare (type (integer -413345018437561467 32080898906980415) a))
                     (logand (abs (ash a 5)) 255))
                   a)))
  (1472 4095 816 255 192))
