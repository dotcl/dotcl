;;; EQL on every pair of operand types the runtime tells apart: fixnums, characters, floats (by bits),
;;; bignums, ratios, complexes, and a value that comes back from a call returning several values.

(defvar *eql-samples*
  (list 0 1 -1 42 (expt 2 62) (1- (expt 2 62)) (expt 2 70) (- (expt 2 70)) 1/2 -3/4
        #\a #\b #\Space #\Newline (code-char 955)
        1.5f0 -0.0f0 0.0f0 1.5d0 -0.0d0 0.0d0 2.5d0 dotcl:double-float-nan dotcl:single-float-nan
        dotcl:double-float-positive-infinity dotcl:single-float-negative-infinity
        #c(1 2) #c(1.5d0 2.5d0) "abc" 'foo :foo nil t))

(defun %eql-reference (a b)
  "What EQL must answer, written out type by type."
  (cond ((and (typep a 'fixnum) (typep b 'fixnum)) (= a b))
        ((and (characterp a) (characterp b)) (char= a b))
        ((and (typep a 'double-float) (typep b 'double-float))
         (and (zerop (- (float-sign a) (float-sign b))) (or (= a b) (and (/= a a) (/= b b)))))
        ((and (typep a 'single-float) (typep b 'single-float))
         (and (zerop (- (float-sign a) (float-sign b))) (or (= a b) (and (/= a a) (/= b b)))))
        ((and (integerp a) (integerp b) (not (typep a 'fixnum)) (not (typep b 'fixnum))) (= a b))
        ((and (typep a 'ratio) (typep b 'ratio)) (= a b))
        ((and (complexp a) (complexp b)) (and (eql (realpart a) (realpart b)) (eql (imagpart a) (imagpart b))))
        (t (eq a b))))

(deftest eql-operand-types.every-pair
  (let ((bad '()))
    (dolist (a *eql-samples*)
      (dolist (b *eql-samples*)
        (let ((want (and (%eql-reference a b) t))
              (got (and (eql a b) t))
              (via-funcall (and (funcall #'eql a b) t))
              (in-test (and (if (eql a b) t nil) t)))
          (unless (and (eq want got) (eq want via-funcall) (eq want in-test))
            (push (list a b want got via-funcall) bad)))))
    (list (length bad) (length *eql-samples*)))
  (0 33))

(deftest eql-operand-types.not-across-types
  (list (eql 1 1.0f0) (eql 1 1.0d0) (eql 1.0f0 1.0d0) (eql #\a 97) (eql 0 -0.0d0) (eql 0.0d0 -0.0d0)
        (eql 1/2 0.5d0) (eql (expt 2 70) (float (expt 2 70) 1d0)))
  (nil nil nil nil nil nil nil nil))

(deftest eql-operand-types.same-object-and-equal-values
  (let ((big (expt 3 100)) (s (list 1)) (c #\x))
    (list (eql big big) (eql big (expt 3 100)) (eql s s) (eql s (list 1)) (eql c #\x)
          (eql (+ 1 1) 2) (eql (code-char 120) c) (eql (float 1/3 1d0) (float 1/3 1d0))
          (eql dotcl:double-float-nan dotcl:double-float-nan)))
  (t t t nil t t t t t))

(deftest eql-operand-types.a-call-that-returns-several-values
  (flet ((two () (values 1 2)) (chars () (values #\a #\b)))
    (list (eql (two) 1) (eql 1 (two)) (eql (two) (two)) (eql (chars) #\a) (eql #\a (chars)) (eql (chars) #\b)
          (member (two) '(1 2 3) :test #'eql)))
  (t t t t t nil (1 2 3)))
