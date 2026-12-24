;;; A typed store of a value whose range the compiler cannot prove into a
;;; narrow integer vector signals a TYPE-ERROR outside the element range and
;;; stores the value inside it, at the boundaries of each width.

(defmacro %swc-def (name type)
  `(defun ,name (v i x)
     (declare (type (simple-array ,type (*)) v) (type fixnum i x))
     (setf (aref v i) x)
     (aref v i)))

(%swc-def %swc-u8 (unsigned-byte 8))
(%swc-def %swc-u16 (unsigned-byte 16))
(%swc-def %swc-u32 (unsigned-byte 32))
(%swc-def %swc-s8 (signed-byte 8))
(%swc-def %swc-s16 (signed-byte 16))
(%swc-def %swc-s32 (signed-byte 32))
(%swc-def %swc-u64 (unsigned-byte 64))

(defun %swc-try (fn type x)
  (let ((v (make-array 2 :element-type type :initial-element 0)))
    (handler-case (funcall fn v 1 x)
      (type-error () :type-error))))

(defun %swc-all (fn type xs)
  (mapcar (lambda (x) (%swc-try fn type x)) xs))

(deftest store-width-check.u8
  (%swc-all #'%swc-u8 '(unsigned-byte 8) '(0 1 255 256 -1 4294967296 -4294967296 4611686018427387903 -4611686018427387904))
  (0 1 255 :type-error :type-error :type-error :type-error :type-error :type-error))

(deftest store-width-check.u16
  (%swc-all #'%swc-u16 '(unsigned-byte 16) '(0 65535 65536 -1 256))
  (0 65535 :type-error :type-error 256))

(deftest store-width-check.u32
  (%swc-all #'%swc-u32 '(unsigned-byte 32) '(0 4294967295 4294967296 -1))
  (0 4294967295 :type-error :type-error))

(deftest store-width-check.s8
  (%swc-all #'%swc-s8 '(signed-byte 8) '(-128 127 128 -129 0))
  (-128 127 :type-error :type-error 0))

(deftest store-width-check.s16
  (%swc-all #'%swc-s16 '(signed-byte 16) '(-32768 32767 32768 -32769))
  (-32768 32767 :type-error :type-error))

(deftest store-width-check.s32
  (%swc-all #'%swc-s32 '(signed-byte 32) '(-2147483648 2147483647 2147483648 -2147483649))
  (-2147483648 2147483647 :type-error :type-error))

(deftest store-width-check.u64
  (%swc-all #'%swc-u64 '(unsigned-byte 64) '(0 4611686018427387903 -1 -4611686018427387904))
  (0 4611686018427387903 :type-error :type-error))

;; a non-fixnum or non-integer value is rejected by the declared type of the argument
(deftest store-width-check.nonfixnum
  (list (%swc-try #'%swc-u8 '(unsigned-byte 8) (expt 2 70))
        (%swc-try #'%swc-u8 '(unsigned-byte 8) 1.5)
        (%swc-try #'%swc-u8 '(unsigned-byte 8) "a"))
  (:type-error :type-error :type-error))

;; the condition names the offending value and the element type
(deftest store-width-check.condition
  (let ((v (make-array 2 :element-type '(unsigned-byte 8))))
    (handler-case (progn (%swc-u8 v 0 300) nil)
      (type-error (c) (list (type-error-datum c) (and (search "300" (princ-to-string c)) t)))))
  (300 t))
