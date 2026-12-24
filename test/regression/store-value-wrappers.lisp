;;; The value stored into an octet array may be wrapped in PROGN / LOCALLY / MACROLET / SYMBOL-MACROLET /
;;; LET around a BLOCK or IF, and a mask (LDB (BYTE 8 0) ...) may be applied to the wrapped value: the stored
;;; bytes, the errors, and the order of evaluation are those of the plain form, and the compiled code takes the
;;; raw store.

(declaim (notinline svw-fallback))
(defun svw-fallback (c) (declare (ignore c)) 63)

(defmacro svw-defun (name value-form &key (mask nil))
  `(defun ,name (src dest)
     (declare (type (simple-array character (*)) src) (type (simple-array (unsigned-byte 8) (*)) dest))
     (dotimes (i (length src) dest)
       (setf (aref dest (+ i 0))
             ,(if mask `(ldb (byte 8 0) ,value-form) value-form)))))

(defmacro svw-core () '(let ((code (char-code (schar src i))))
                        (declare (type (unsigned-byte 21) code))
                        (block :enc (if (>= code 256) (svw-fallback code) code))))

(svw-defun svw-plain (svw-core))
(svw-defun svw-macrolet (macrolet ((handle () 63)) (svw-core)))
(svw-defun svw-locally (locally (svw-core)))
(svw-defun svw-progn (progn (svw-core)))
(svw-defun svw-sm (symbol-macrolet ((zz 1)) (svw-core)))
(svw-defun svw-plain-m (svw-core) :mask t)
(svw-defun svw-macrolet-m (macrolet ((handle () 63)) (svw-core)) :mask t)
(svw-defun svw-progn-m (progn (svw-core)) :mask t)

(defun svw-string ()
  (let ((s (make-string 1024)))
    (dotimes (i 1024 s) (setf (char s i) (code-char (mod (+ (* i 251) 3 (if (zerop (mod i 3)) 0 (* 256 (mod i 5)))) 65536))))))

(defun svw-expected (s)
  (let ((d (make-array (length s) :element-type '(unsigned-byte 8))))
    (dotimes (i (length s) d)
      (setf (aref d i) (let ((c (char-code (char s i)))) (if (>= c 256) 63 c))))))

(deftest store-value-wrappers.same-bytes-as-the-plain-form
  (let* ((s (svw-string)) (want (svw-expected s)))
    (flet ((run (f) (funcall f s (make-array (length s) :element-type '(unsigned-byte 8)))))
      (mapcar (lambda (f) (equalp (run f) want))
              (list #'svw-plain #'svw-macrolet #'svw-locally #'svw-progn #'svw-sm
                    #'svw-plain-m #'svw-macrolet-m #'svw-progn-m))))
  (t t t t t t t t))

(deftest store-value-wrappers.every-code
  (let ((bad 0) (d (make-array 1 :element-type '(unsigned-byte 8))) (s (make-string 1)))
    (dotimes (code 65536)
      (setf (char s 0) (code-char code))
      (let ((want (if (>= code 256) 63 code)))
        (dolist (f (list #'svw-plain #'svw-macrolet #'svw-locally #'svw-progn #'svw-sm
                         #'svw-plain-m #'svw-macrolet-m #'svw-progn-m))
          (unless (eql (aref (funcall f s d) 0) want) (incf bad)))))
    bad)
  0)

;; An unmasked value outside the octet range is an error; a masked one keeps its low bits.
(svw-defun svw-big (macrolet ((handle () 0)) (let ((code (char-code (schar src i)))) (block :b (if (>= code 0) (+ code 300) 5)))))
(svw-defun svw-big-m (macrolet ((handle () 0)) (let ((code (char-code (schar src i)))) (block :b (if (>= code 0) (+ code 300) 5)))) :mask t)

(deftest store-value-wrappers.range-errors-and-masking
  (let ((d (make-array 1 :element-type '(unsigned-byte 8))))
    (list (handler-case (progn (svw-big "A" d) :no-error) (error () :error))
          (aref (svw-big-m "A" d) 0)))
  (:error 109))

(defun svw-nil (src dest)
  (declare (type (simple-array character (*)) src) (type (simple-array (unsigned-byte 8) (*)) dest) (ignorable src))
  (setf (aref dest 0) (macrolet () (block :b (if (zerop (length src)) 1 nil)))))

(deftest store-value-wrappers.non-integer-value-is-an-error
  (handler-case (progn (svw-nil "x" (make-array 1 :element-type '(unsigned-byte 8))) :no-error)
    (error () :error))
  :error)

;; Evaluation order: the index is read before the value form runs.
(defun svw-order (a)
  (declare (type (simple-array (unsigned-byte 8) (*)) a))
  (let ((j 0))
    (declare (fixnum j))
    (setf (aref a (+ j 0)) (progn (incf j) 7))
    (setf (aref a (+ j 0)) (macrolet () (progn (incf j) 9)))
    (list j (coerce a 'list))))

(deftest store-value-wrappers.index-is-read-before-the-value
  (svw-order (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0))
  (2 (7 9 0)))

;; A SYMBOL-MACROLET inside the value that names the index variable does not capture the outer one.
(defun svw-capture (a)
  (declare (type (simple-array (unsigned-byte 8) (*)) a))
  (let ((di 0))
    (declare (fixnum di))
    (setf (aref a (+ di 0)) (symbol-macrolet ((di 2)) di))
    (coerce a 'list)))

(deftest store-value-wrappers.symbol-macrolet-does-not-capture-the-index
  (svw-capture (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0))
  (2 0 0))

;; Multiple values: the primary value is stored.
(defun svw-mv (a)
  (declare (type (simple-array (unsigned-byte 8) (*)) a))
  (setf (aref a 0) (ldb (byte 8 0) (progn (values 258 :ignored))))
  (aref a 0))

(deftest store-value-wrappers.primary-value-of-multiple-values
  (svw-mv (make-array 1 :element-type '(unsigned-byte 8)))
  2)

;; A RETURN-FROM written by a macro of an enclosing MACROLET still has its value masked.
(defun svw-macro-return (a x)
  (declare (type (simple-array (unsigned-byte 8) (*)) a) (fixnum x))
  (setf (aref a 0)
        (ldb (byte 8 0)
             (macrolet ((out (v) (list 'return-from 'b v)))
               (block b (when (> x 0) (out (+ x 300))) 5))))
  (aref a 0))

(deftest store-value-wrappers.return-from-through-a-macro-is-masked
  (list (svw-macro-return (make-array 1 :element-type '(unsigned-byte 8)) 1)
        (svw-macro-return (make-array 1 :element-type '(unsigned-byte 8)) 0))
  (45 5))

(defun svw-sil-of (name)
  (let ((dotcl:*save-sil* t))
    (eval `(defun ,name (src dest)
             (declare (type (simple-array character (*)) src) (type (simple-array (unsigned-byte 8) (*)) dest))
             (dotimes (i (length src) dest)
               (setf (aref dest (+ i 0))
                     (macrolet ((handle () 63))
                       (let ((code (char-code (schar src i))))
                         (declare (type (unsigned-byte 21) code))
                         (block :enc (if (>= code 256) (svw-fallback code) code))))))))
    (with-output-to-string (*standard-output*) (disassemble name))))

(deftest store-value-wrappers.sil-takes-the-raw-store
  (let ((s (svw-sil-of 'svw-sil-probe)))
    ;; An interpreting or emit-free run keeps no SIL to read: nothing to look at there.
    (if (null (search "; disassembly for" s))
        (list t t)
        (list (and (search "stelem-u1" s) t)
              (null (search "Runtime.ArefSetL" s)))))
  (t t))
