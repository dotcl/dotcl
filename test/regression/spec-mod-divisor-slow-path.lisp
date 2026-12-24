;;; (MOD (- 0 X) D) and (REM ...) where the dividend is nested + / - / * arithmetic that the compiler computes on
;;; int64 when its operands are fixnums: when an operand is a bignum the generic MOD / REM runs, and it has to see
;;; the divisor the source gave. The divisor used to be stored after the fixnum checks that jump to the generic
;;; path, so that path read an unset 0 and signalled DIVISION-BY-ZERO.

(defun %smd-compile (form) (funcall (compile nil `(lambda () ,form))))

(deftest-emitting-only spec-mod-divisor-slow-path.mod-of-bignum-dividend
  (list (%smd-compile '(let ((v 0)) (setq v (mod (- 0 (let ((yi v)) (declare (type integer yi)) 18446744073709551615)) 7)) v))
        (%smd-compile '(let ((v 0)) (setq v (mod (- 0 (let ((yi v)) (declare (type integer yi)) 18446744073709551615)) 4294967296)) v))
        (%smd-compile '(let ((v 0)) (setq v (rem (- 0 (let ((yi v)) (declare (type integer yi)) 18446744073709551615)) 7)) v))
        (%smd-compile '(let ((v 0)) (setq v (mod (- 0 (let ((yi v)) (declare (type integer yi)) 100)) 7)) v)))
  (6 1 -1 5))
