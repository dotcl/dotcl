;;; A LET* whose later init reads an earlier variable that has a type declaration is compiled as nested LETs, so each
;;; variable is analysed with the earlier ones bound and declared: nibbles' byte-composing accessors on an
;;; (ARRAY OCTET (*)) made a Fixnum per partial result (120 bytes a read). Same meaning, the declared types still
;;; checked, evaluation order kept.

(deftype %ls-octet () '(unsigned-byte 8))
(deftype %ls-octets () '(array %ls-octet (*)))

(defun %ls-ub32be (vector index)
  (declare (type %ls-octets vector) (type (integer 0 2147483643) index))
  (let* ((high-byte (aref vector (+ index 0)))
         (signed-high high-byte)
         (shifted-into-place (ash signed-high 24)))
    (declare (type (unsigned-byte 8) high-byte) (type (unsigned-byte 8) signed-high))
    (logior shifted-into-place (ash (aref vector (+ index 1)) 16) (ash (aref vector (+ index 2)) 8) (aref vector (+ index 3)))))

(defun %ls-sb64le (vector index)
  (declare (type %ls-octets vector) (type (integer 0 2147483639) index))
  (let* ((high-byte (aref vector (+ index 7)))
         (signed-high (if (logbitp 7 high-byte) (- high-byte 256) high-byte))
         (shifted-into-place (ash signed-high 56)))
    (declare (type (unsigned-byte 8) high-byte) (type (signed-byte 8) signed-high))
    (logior shifted-into-place (ash (aref vector (+ index 6)) 48) (ash (aref vector (+ index 5)) 40)
            (ash (aref vector (+ index 4)) 32) (ash (aref vector (+ index 3)) 24) (ash (aref vector (+ index 2)) 16)
            (ash (aref vector (+ index 1)) 8) (aref vector index))))

(defun %ls-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defvar *%ls-v* (let ((a (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 64)))
                  (dotimes (i 64) (setf (aref a i) (mod (* i 37) 256))) a))

(defun %ls-run (n)
  (declare (type fixnum n))
  (let ((s 0)) (declare (type fixnum s))
    (dotimes (i n) (setq s (logand #xffffff (+ s (%ls-ub32be *%ls-v* (mod i 40)) (%ls-sb64le *%ls-v* (mod i 40))))))
    s))

(deftest-compiled-only let-star-typed.no-allocation
  (< (%ls-bytes (lambda () (%ls-run 100000))) 5000000)
  t)

(deftest let-star-typed.values
  (let ((v (make-array 16 :element-type '(unsigned-byte 8) :initial-contents '(0 0 0 0 255 255 255 255 1 2 3 4 128 0 0 255)))
        (w (make-array 8 :element-type '(unsigned-byte 8) :initial-element 255))
        (z (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)))
    (list (%ls-ub32be v 0) (%ls-ub32be v 4) (%ls-ub32be v 8) (%ls-ub32be v 12)
          (%ls-sb64le w 0) (%ls-sb64le z 0)
          (%ls-sb64le (make-array 8 :element-type '(unsigned-byte 8) :initial-contents '(1 0 0 0 0 0 0 128)) 0)
          (%ls-sb64le (make-array 8 :element-type '(unsigned-byte 8) :initial-contents '(255 255 255 255 255 255 255 127)) 0)
          (%ls-ub32be *%ls-v* 3)))
  (0 4294967295 16909060 2147483903 -1 0 -9223372036854775807 9223372036854775807 #.(let ((a 0)) (loop for i from 3 below 7 do (setq a (+ (* a 256) (mod (* i 37) 256)))) a)))

(deftest let-star-typed.errors
  (let ((v (make-array 4 :element-type '(unsigned-byte 8) :initial-element 7)))
    (list (handler-case (%ls-ub32be v 1) (error () :error))
          (handler-case (%ls-ub32be v 100) (error () :error))
          (handler-case (%ls-ub32be (make-array 4 :element-type 'double-float) 0) (type-error () :type-error))
          (handler-case (%ls-ub32be v -1) (type-error () :type-error))
          (handler-case (setf (aref v 0) 256) (type-error () :type-error))))
  (:error :error :type-error :type-error :type-error))

;; the nesting keeps what a LET* means: order of evaluation, shadowing of the same name, the declaration of the
;; init's value (a lying declaration still signals), a declared variable that is only ignored
(defun %ls-order ()
  (let ((log '()))
    (let* ((a (progn (push :a log) 5))
           (b (progn (push :b log) (* a 2)))
           (c (progn (push :c log) (+ a b))))
      (declare (type (integer 0 100) a b))
      (list c (reverse log)))))
(defun %ls-shadow () (let* ((x 1) (x (+ x 10)) (x (* x 2))) (declare (type fixnum x)) x))
(defun %ls-lie (n) (let* ((a n) (b (1+ a))) (declare (type (integer 0 10) a)) b))
(defun %ls-ignore () (let* ((a 3) (b (+ a 1)) (c (* b b))) (declare (type fixnum a b) (ignorable a b)) c))

(deftest-compiled-only let-star-typed.semantics
  (list (%ls-order) (%ls-shadow) (%ls-lie 3) (handler-case (%ls-lie 11) (type-error () :type-error)) (%ls-ignore))
  ((15 (:a :b :c)) 22 4 :type-error 16))
