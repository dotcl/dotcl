;;; A parameter declared (SIMPLE-ARRAY (UNSIGNED-BYTE 8) (*)) / (UNSIGNED-BYTE 32)
;;; and read with AREF still rejects a value that is not a simple vector of that
;;; element type: the element buffer fetch makes the test the entry check used to.

(defun %acnf-u8 (v i) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type fixnum i))
  (aref v i))
(defun %acnf-u32 (v i) (declare (type (simple-array (unsigned-byte 32) (*)) v) (type fixnum i))
  (aref v i))
(defun %acnf-fixed (v) (declare (type (simple-array (unsigned-byte 8) (4)) v))
  (aref v 0))

(defun %acnf-te (thunk)
  (handler-case (list :value (funcall thunk))
    (type-error () :type-error)))

(deftest arg-check-narrow-fetch.u8
  (list (%acnf-te (lambda () (%acnf-u8 (make-array 3 :element-type '(unsigned-byte 8) :initial-element 9) 1)))
        (%acnf-te (lambda () (%acnf-u8 (make-array 3 :element-type '(unsigned-byte 16) :initial-element 9) 1)))
        (%acnf-te (lambda () (%acnf-u8 (make-array 3 :element-type '(unsigned-byte 8) :adjustable t) 1)))
        (%acnf-te (lambda () (%acnf-u8 (list 1 2) 1)))
        (%acnf-te (lambda () (%acnf-u8 nil 0))))
  ((:value 9) :type-error :type-error :type-error :type-error))

(deftest arg-check-narrow-fetch.u32
  (list (%acnf-te (lambda () (%acnf-u32 (make-array 3 :element-type '(unsigned-byte 32) :initial-element 7) 2)))
        (%acnf-te (lambda () (%acnf-u32 (make-array 3 :element-type '(unsigned-byte 8) :initial-element 7) 2)))
        (%acnf-te (lambda () (%acnf-u32 (make-array 3 :element-type 'fixnum :initial-element 7) 2)))
        (%acnf-te (lambda () (%acnf-u32 "abc" 0))))
  ((:value 7) :type-error :type-error :type-error))

(deftest arg-check-narrow-fetch.fixed-length
  (list (%acnf-te (lambda () (%acnf-fixed (make-array 4 :element-type '(unsigned-byte 8) :initial-element 5))))
        (%acnf-te (lambda () (%acnf-fixed (make-array 5 :element-type '(unsigned-byte 8) :initial-element 5)))))
  ((:value 5) :type-error))
