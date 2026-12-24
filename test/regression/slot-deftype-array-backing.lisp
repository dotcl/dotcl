;;; A structure slot whose :TYPE is a DEFTYPE name that stands for a (SIMPLE-ARRAY (UNSIGNED-BYTE 8) (*)):
;;; a variable bound to the slot's value is treated as declared with the expansion, so its element
;;; buffer is fetched once (as for a slot written with the SIMPLE-ARRAY spelling), and the values and
;;; the errors are those of the per-element path.

(setf dotcl:*save-sil* t)

(deftype sdab-octets (&optional n) `(simple-array (unsigned-byte 8) (,(or n '*))))
(deftype sdab-octets2 () '(simple-array (unsigned-byte 8) (*)))

(defstruct sdab-a (out (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0) :type sdab-octets)
                  (win (make-array 8 :element-type '(unsigned-byte 8) :initial-element 7) :type sdab-octets))
(defstruct sdab-b (out (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0) :type sdab-octets2)
                  (win (make-array 8 :element-type '(unsigned-byte 8) :initial-element 7) :type sdab-octets2))
(defstruct sdab-c (out (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
                       :type (simple-array (unsigned-byte 8) (*)))
                  (win (make-array 8 :element-type '(unsigned-byte 8) :initial-element 7)
                       :type (simple-array (unsigned-byte 8) (*))))

(defun %sdab-copy-a (s n)
  (let ((output (sdab-a-out s)) (src (sdab-a-win s)))
    (dotimes (i n) (setf (aref output i) (aref src i)))
    output))
(defun %sdab-copy-b (s n)
  (let ((output (sdab-b-out s)) (src (sdab-b-win s)))
    (dotimes (i n) (setf (aref output i) (aref src i)))
    output))
(defun %sdab-copy-c (s n)
  (let ((output (sdab-c-out s)) (src (sdab-c-win s)))
    (dotimes (i n) (setf (aref output i) (aref src i)))
    output))
(defun %sdab-sum-a (s)
  (let ((a (sdab-a-win s)) (n 0)) (dotimes (i (length a)) (incf n (aref a i))) n))

(defun %sdab-sil-has (fn text)
  (let ((s (format nil "~s" (dotcl:function-sil fn)))) (and (search text s) t)))

(deftest slot-deftype-array-backing.values
  (list (coerce (%sdab-copy-a (make-sdab-a) 8) 'list)
        (coerce (%sdab-copy-b (make-sdab-b) 5) 'list)
        (coerce (%sdab-copy-c (make-sdab-c) 8) 'list)
        (%sdab-sum-a (make-sdab-a)))
  ((7 7 7 7 7 7 7 7) (7 7 7 7 7 0 0 0) (7 7 7 7 7 7 7 7) 56))

(deftest slot-deftype-array-backing.errors-are-those-of-the-per-element-path
  (list (handler-case (progn (%sdab-copy-a (make-sdab-a) 9) :no-error) (error () :error))
        (handler-case (progn (%sdab-copy-b (make-sdab-b) -1) :no-error) (error () :error))
        ;; a slot that holds something else: the declaration is a hint, the access still signals
        (handler-case (let ((s (make-sdab-a))) (setf (sdab-a-out s) (list 1 2)) (%sdab-copy-a s 2) :no-error)
          (error () :error)))
  (:error :no-error :error))

(deftest-compiled-only slot-deftype-array-backing.buffer-is-fetched
  (list (%sdab-sil-has #'%sdab-copy-a "Runtime.BackingIfU8")
        (%sdab-sil-has #'%sdab-copy-b "Runtime.BackingIfU8")
        (%sdab-sil-has #'%sdab-copy-c "Runtime.BackingIfU8"))
  (t t t))
