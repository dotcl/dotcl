;;; CHAR= / CHAR/= / CHAR-EQUAL / CHAR-NOT-EQUAL of two operands, and EQL against a character literal, used as a
;;; value (the last form of an OR, a function's result) compile to the same fused compare the test position makes,
;;; with T or NIL after it. They used to be a lookup of the function by symbol and an Invoke, with the literal made
;;; into a LispChar for the call: 8 ns and, above code 127, an allocation per call. The character test of the
;;; compare is inline too. The allocation bound and the SIL shape fail before; the rest are the values and errors.

(setf dotcl:*save-sil* t)

(defun cpv-lit () (code-char 12354))   ; the character the literal below stands for

(defun cpv-eq (c) (char= c #.(code-char 12354)))
(defun cpv-ne (c) (char/= c #.(code-char 12354)))
(defun cpv-equal (c) (char-equal c #.(code-char 12354)))
(defun cpv-neq (c) (char-not-equal c #.(code-char 12354)))
(defun cpv-eql (c) (eql c #.(code-char 12354)))
(defun cpv-or (c) (or (char= c #\<) (char= c #\>) (char= c #\&) (char= c #\') (char= c #\")))
(defun cpv-both (a b) (list (char= a b) (char/= a b) (char-equal a b) (char-not-equal a b)))
(defun cpv-in-list (c) (list (char= c #\a) (eql c #\a) (not (char= c #\a))))

(defun cpv-bytes () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(defun cpv-per-call (fn arg)
  (funcall fn arg)
  (let ((best nil))
    (dotimes (run 5)
      (let ((b0 (cpv-bytes)))
        (dotimes (i 1000) (funcall fn arg))
        (let ((d (- (cpv-bytes) b0)))
          (when (or (null best) (< d best)) (setq best d)))))
    (/ best 1000.0)))

(deftest-compiled-only char-predicate-value.allocation
  ;; a character above code 127 is made for every generic call; the fused compare makes none
  (let ((c (cpv-lit)))
    (list (< (cpv-per-call #'cpv-eq c) 8) (< (cpv-per-call #'cpv-ne c) 8)
          (< (cpv-per-call #'cpv-equal c) 8) (< (cpv-per-call #'cpv-neq c) 8)
          (< (cpv-per-call #'cpv-eql c) 8)))
  (t t t t t))

(deftest-compiled-only char-predicate-value.no-call-by-symbol
  (flet ((has (needle fn) (and (search needle (%flat-text (dotcl:function-sil fn))) t)))
    (list (has "GetFunctionBySymbol" #'cpv-eq) (has "GetFunctionBySymbol" #'cpv-ne)
          (has "GetFunctionBySymbol" #'cpv-equal) (has "GetFunctionBySymbol" #'cpv-neq)
          (has "GetFunctionBySymbol" #'cpv-or) (has "Runtime.Eql" #'cpv-eql)))
  (nil nil nil nil nil nil))

(deftest char-predicate-value.values
  (let ((a (cpv-lit)) (u (char-upcase #\a)))
    (list (list (cpv-eq a) (cpv-eq #\a) (cpv-ne a) (cpv-ne #\a) (cpv-equal a) (cpv-equal #\a)
                (cpv-neq a) (cpv-neq #\a) (cpv-eql a) (cpv-eql #\a))
          (mapcar #'cpv-or (list #\< #\> #\& #\' #\" #\a #\Space))
          (cpv-both #\a #\a) (cpv-both #\a #\b) (cpv-both #\a u) (cpv-both u #\a)
          (cpv-in-list #\a) (cpv-in-list #\b)
          ;; the value is T or NIL themselves, and one value
          (list (eq t (cpv-eq a)) (eq nil (cpv-eq #\a)) (multiple-value-list (cpv-eq a)))))
  ((t nil nil t t nil nil t t nil)
   (t t t t t nil nil)
   (t nil t nil) (nil t nil t) (nil t t nil) (nil t t nil)
   (t t nil) (nil nil t)
   (t t (t))))

(deftest char-predicate-value.errors-and-shadowing
  (list (handler-case (cpv-eq 5) (type-error () :type-error))
        (handler-case (cpv-ne nil) (type-error () :type-error))
        (handler-case (cpv-equal "a") (type-error () :type-error))
        (handler-case (cpv-or 'x) (type-error () :type-error))
        (eql 5 #\a)
        (flet ((char= (a b) (list :shadowed a b))) (char= #\a #\b))
        (flet ((char/= (a b) (list :shadowed2 a b))) (char/= #\a #\b))
        (flet ((eql (a b) (list :shadowed3 a b))) (eql 1 #\a))
        (labels ((char-equal (a b) (list :shadowed4 a b))) (char-equal #\a #\A))
        (apply #'char= (list #\a #\a))
        (funcall #'char/= #\a #\b)
        (mapcar (lambda (c) (char= c #\x)) (list #\x #\y)))
  (:type-error :type-error :type-error :type-error nil
   (:shadowed #\a #\b) (:shadowed2 #\a #\b) (:shadowed3 1 #\a) (:shadowed4 #\a #\A)
   t t (t nil)))

(setf dotcl:*save-sil* nil)
