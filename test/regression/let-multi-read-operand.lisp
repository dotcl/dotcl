;;; A LET whose variables are read more than once (babel's UB-GET of two or four octets), bound to variables,
;;; constants and integer arithmetic on them, around an operand of a 3-argument comparison, is looked at
;;; through the init forms in place of the reads: no generic comparison. Every other shape keeps its meaning.

(setf dotcl:*save-sil* t)

(defmacro %lmr-ub-get (vector index &optional (bytes 1))
  (let ((v (gensym "V")) (i (gensym "I")))
    `(let ((,v ,vector) (,i ,index))
       (logand ,(1- (ash 1 (* 8 bytes)))
               (logior ,@(loop for k from 0 below bytes
                               collect `(ash (aref ,v (+ ,i ,k)) ,(* 8 (- bytes k 1)))))))))

(defun %lmr-count2 (w n)
  (declare (type (simple-array (unsigned-byte 8) (*)) w) (type fixnum n))
  (let ((c 0)) (declare (type fixnum c))
    (dotimes (j n) (when (< #x7f (%lmr-ub-get w (logand j 7) 2) #xc000) (incf c))) c))
(defun %lmr-count2-inline (w n)
  (declare (type (simple-array (unsigned-byte 8) (*)) w) (type fixnum n))
  (let ((c 0)) (declare (type fixnum c))
    (dotimes (j n)
      (when (< #x7f (logand 65535 (logior (ash (aref w (+ (logand j 7) 0)) 8) (ash (aref w (+ (logand j 7) 1)) 0))) #xc000)
        (incf c)))
    c))
(defun %lmr-count4 (w n)
  (declare (type (simple-array (unsigned-byte 8) (*)) w) (type fixnum n))
  (let ((c 0)) (declare (type fixnum c))
    (dotimes (j n) (when (<= #x10000 (%lmr-ub-get w (logand j 3) 4) #x7fffffff) (incf c))) c))
(defun %lmr-twice (w n)
  (declare (type (simple-array (unsigned-byte 8) (*)) w) (type fixnum n))
  (let ((c 0)) (declare (type fixnum c))
    (dotimes (j n) (when (< 100 (let ((a w) (k (logand j 7))) (+ (aref a k) (aref a k))) 300) (incf c))) c))

(defun %lmr-generic-calls (fn)
  (let ((s (format nil "~a" (dotcl:function-sil fn))) (k 0))
    (dolist (needle '("Runtime.LessThan" "Runtime.LessEqual" "Runtime.NumEqual"))
      (let ((p 0))
        (loop (let ((q (search needle s :start2 p)))
                (if q (progn (incf k) (setq p (+ q 1))) (return))))))
    k))

(defvar *lmr-w* (make-array 16 :element-type '(unsigned-byte 8)
                            :initial-contents '(0 130 200 150 10 129 255 191 128 5 190 192 127 128 140 3)))

(deftest let-multi-read.sil-no-generic
  (list (%lmr-generic-calls #'%lmr-count2) (%lmr-generic-calls #'%lmr-count4) (%lmr-generic-calls #'%lmr-twice))
  (0 0 0))

(deftest let-multi-read.same-as-inline
  (list (= (%lmr-count2 *lmr-w* 1000) (%lmr-count2-inline *lmr-w* 1000))
        (%lmr-count2 *lmr-w* 16) (%lmr-count4 *lmr-w* 16) (%lmr-twice *lmr-w* 16))
  (t 12 4 4))

(deftest let-multi-read.arith-init-read-twice
  (let ((c 0) (i 5))
    (list (< 0 (let ((a (+ i 1)) (b (* i 2))) (+ a a b b)) 100)
          (< 0 (let ((a (+ i 1))) (* a a)) 36)
          (< 0 (let ((a (+ i 1))) (* a a)) 37)))
  (t nil t))

(deftest let-multi-read.init-with-effect-runs-once
  (let ((n 0) (v (vector 5 6 7)))
    (list (< 0 (let ((j (progn (incf n) 1))) (+ (aref v j) (aref v j))) 20) n))
  (t 1))

(deftest let-multi-read.capture-is-not-substituted
  ;; the init mentions a variable the body rebinds: the body's own binding must stay the body's
  (let ((x 10))
    (list (< 0 (let ((a x)) (let ((x 3)) (+ a a x))) 100)
          (< 0 (let ((a x)) (let ((x 3)) (+ a a x))) 23)
          (< 0 (let ((a x)) (let ((x 3)) (+ a a x))) 24)))
  (t nil t))

(deftest let-multi-read.shadowed-names
  (let ((a 1) (b 2))
    (list (< 0 (let ((a b) (b a)) (+ a a b b)) 7)
          (< 0 (let ((a b) (b a)) (+ a a b b)) 6)
          a b))
  (t nil 1 2))

(deftest let-multi-read.not-fixnum
  (list (< 1 (let ((x 5/2)) (+ x x)) 6)
        (< 1 (let ((x 2.5d0)) (+ x x)) 6)
        (< 0 (let ((x (expt 10 20))) (+ x x)) (expt 10 21))
        (< 0 (let ((x most-positive-fixnum)) (+ x x)) (expt 2 70)))
  (t t t t))

(deftest let-multi-read.setq-in-body-is-not-substituted
  (let ((k 1))
    (list (< 0 (let ((a k)) (setq k 5) (+ a a k)) 20)
          (< 0 (let ((a k)) (setq k 7) (+ a a k)) 20)
          k))
  (t t 7))

(deftest let-multi-read.out-of-bounds-signals
  (let ((w (make-array 4 :element-type '(unsigned-byte 8) :initial-element 1)))
    (handler-case (< 0 (let ((v w) (i 3)) (+ (aref v i) (aref v (+ i 1)))) 9)
      (error () :error)))
  :error)

(setf dotcl:*save-sil* nil)
