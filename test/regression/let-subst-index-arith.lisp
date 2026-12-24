;;; (LET ((INDEX (+ I 1))) (AREF SEQ INDEX)) read once is (AREF SEQ (+ I 1)): the arithmetic init of a LET variable that
;;; is read once is substituted into the operand, so the value stays a raw long. It used to be bound as an object (a
;;; boxed integer per evaluation) whenever the body read an array and I was assigned in the loop (babel's UB-GET in the
;;; UTF-8 code point counter). The bytes one call allocates tell the two apart without a clock.

(defun %lsia-bytes (fn seq n)
  (declare (function fn))
  (funcall fn seq 10)
  (min-allocated-bytes-logged (lambda () (funcall fn seq n)
    )))

(defmacro %lsia-fn (body)
  `(lambda (seq n)
     (declare (type (simple-array (unsigned-byte 8) (*)) seq) (fixnum n))
     (let ((i 0) (hits 0))
       (declare (fixnum i hits))
       (loop while (< i n) do
         (when ,body (incf hits))
         (setq i (+ i 1)))
       hits)))

(deftest-emitting-only let-subst-index-arith.no-boxing
  (let ((seq (make-array 100000 :element-type '(unsigned-byte 8) :initial-element 200)))
    (list (< (%lsia-bytes (compile nil (%lsia-fn (> (let ((index (+ i 1))) (aref seq index)) 7))) seq 99990) 4000)
          (< (%lsia-bytes (compile nil (%lsia-fn (> (let ((vec seq) (index (+ i 1))) (logand 255 (aref vec (+ index 0)))) 7))) seq 99990) 4000)))
  (t t))

(deftest-emitting-only let-subst-index-arith.values
  (let ((seq (make-array 6 :element-type '(unsigned-byte 8) :initial-contents '(1 2 3 4 5 6)))
        (f1 (compile nil (lambda (seq i) (declare (type (simple-array (unsigned-byte 8) (*)) seq) (fixnum i))
                           (let ((index (+ i 1))) (aref seq index)))))
        ;; the variable it reads is assigned between the binding and the read: not moved past the SETQ
        (f2 (compile nil (lambda (seq i) (declare (type (simple-array (unsigned-byte 8) (*)) seq) (fixnum i))
                           (let ((index (+ i 1))) (setq i 4) (aref seq index)))))
        (f3 (compile nil (lambda (seq i) (declare (type (simple-array (unsigned-byte 8) (*)) seq) (fixnum i))
                           (let ((a (+ i 1)) (b (* i 2))) (list (aref seq a) (aref seq b) (aref seq (- b a))))))))
    (list (funcall f1 seq 2) (funcall f2 seq 0) (funcall f3 seq 2)
          (handler-case (funcall f1 seq 5) (error () :error))))
  (4 2 (4 5 2) :error))
