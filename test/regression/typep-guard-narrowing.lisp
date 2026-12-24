;;; A TYPEP guard on a variable types it in the arm the guard proves it for (an unboxed word),
;;; and only there: the other arm, an OR / NOT guard, a variable that is assigned after the
;;; guard (in the arm, in a later conjunct, or by a closure) keep the generic code and its values.

(defun %tgn-clz (m)
  (if (typep m '(unsigned-byte 64))
      (ldb (byte 64 0) (ash m (logand (- 64 (integer-length m)) 63)))
      :no))

(defun %tgn-loop (m n)
  (declare (fixnum n))
  (if (typep m '(unsigned-byte 64))
      (let ((a 0))
        (declare (type (unsigned-byte 64) a))
        (dotimes (i n)
          (setq a (ldb (byte 64 0) (+ a (ash m (logand (- 64 (integer-length m)) 63))))))
        a)
      :no))

(defun %tgn-when-and (m e)
  (when (and (typep m '(unsigned-byte 64)) (typep e '(signed-byte 32)))
    (list (integer-length m) (logand e 255))))

(defun %tgn-setq-in-then (m)
  (if (typep m '(unsigned-byte 64))
      (progn (setq m (list m)) (car m))
      :no))

(defun %tgn-setq-later-conjunct (m)
  (if (and (typep m '(unsigned-byte 64)) (progn (setq m "string") t))
      m
      :no))

(defun %tgn-closure-assigns (m)
  (let ((f (lambda () (setq m "closure"))))
    (if (and (typep m '(unsigned-byte 64)) (progn (funcall f) t))
        m
        :no)))

(defun %tgn-or (m)
  (if (or (typep m '(unsigned-byte 8)) (stringp m))
      (if (stringp m) (list :string (length m)) (list :byte (1+ m)))
      :no))

(defun %tgn-not (m)
  (if (not (typep m '(unsigned-byte 8)))
      (list :other m)
      (1+ m)))

(defun %tgn-unless (m)
  (unless (typep m '(unsigned-byte 8))
    (list :bad m)))

(defun %tgn-cond (m)
  (cond ((typep m '(unsigned-byte 8)) (+ m 1))
        ((typep m 'fixnum) (list :fix (1+ m)))
        ((typep m 'double-float) (* m 2d0))
        (t (list :other m))))

(defparameter *%tgn-values*
  (list 0 1 255 256 (1- (ash 1 62)) (ash 1 63) (1- (ash 1 64)) (ash 1 64) -1 (ash 1 70) 1.5d0 "x" nil))

(deftest typep-guard-narrowing.guarded-arm-values
  (list (mapcar #'%tgn-clz *%tgn-values*)
        (%tgn-loop 5 3) (%tgn-loop (1- (ash 1 64)) 2) (%tgn-loop (ash 1 64) 2) (%tgn-loop "x" 2))
  ((0 #.(ash 1 63) #.(ash 255 56) #.(ash 1 63) #.(ash (1- (ash 1 62)) 2) #.(ash 1 63) #.(1- (ash 1 64))
    :no :no :no :no :no :no)
   #.(ldb (byte 64 0) (* 3 (ash 5 61))) #.(ldb (byte 64 0) (* 2 (1- (ash 1 64)))) :no :no))

(deftest typep-guard-narrowing.both-conjuncts
  (list (%tgn-when-and 255 -3) (%tgn-when-and (ash 1 64) 1) (%tgn-when-and 1 (ash 1 31))
        (%tgn-when-and 1 (1- (ash 1 31))) (%tgn-when-and 1 "e"))
  ((8 253) nil nil (1 255) nil))

(deftest typep-guard-narrowing.assigned-variables-are-not-narrowed
  (list (%tgn-setq-in-then 7) (%tgn-setq-in-then "x")
        (%tgn-setq-later-conjunct 7) (%tgn-closure-assigns 7) (%tgn-closure-assigns "x"))
  (7 :no "string" "closure" :no))

(deftest typep-guard-narrowing.or-not-unless-cond-keep-their-meaning
  (list (mapcar #'%tgn-or (list 5 255 256 "abc" nil -1))
        (mapcar #'%tgn-not (list 5 255 256 "abc" nil -1))
        (mapcar #'%tgn-unless (list 5 256 "abc" nil -1))
        (mapcar #'%tgn-cond (list 5 300 -4 2.5d0 "s" (ash 1 70))))
  (((:byte 6) (:byte 256) :no (:string 3) :no :no)
   (6 256 (:other 256) (:other "abc") (:other nil) (:other -1))
   (nil (:bad 256) (:bad "abc") (:bad nil) (:bad -1))
   (6 (:fix 301) (:fix -3) 5.0d0 (:other "s") (:other #.(ash 1 70)))))

(deftest-compiled-only typep-guard-narrowing.no-allocation-in-the-guarded-arm
  (progn
    (%tgn-loop (1- (ash 1 64)) 100)
    (< (min-allocated-bytes-logged (lambda () (%tgn-loop (1- (ash 1 64)) 100000))) 2000))
  t)
