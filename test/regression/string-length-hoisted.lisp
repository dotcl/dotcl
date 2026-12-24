;;; (LENGTH S) on a local declared (simple-array character (*)) whose char buffer is hoisted reads the buffer's length
;;; directly; the value is the string's length in every case, and a fill-pointer or non-simple argument is still refused or
;;; handled as before.

(declaim (notinline shl-store shl-count shl-sum))
(defun shl-store (buf)
  (declare (type (simple-array character (*)) buf) (optimize (speed 1)))
  (let ((p 0))
    (declare (fixnum p))
    (dotimes (i 25)
      (when (eql p (length buf)) (setq p 0))
      (setf (schar buf p) #\a)
      (incf p))
    p))
(defun shl-count (s)
  (declare (type (simple-array character (*)) s))
  (let ((n 0))
    (declare (fixnum n))
    (dotimes (i (length s)) (when (char= (schar s i) #\x) (incf n)))
    (+ n (length s))))
(defun shl-sum (s)
  (declare (type (simple-array character (*)) s))
  (let ((n (length s)) (sum 0))
    (declare (fixnum n sum))
    (dotimes (i n) (incf sum (char-code (schar s i))))
    (+ sum (length s))))

(deftest string-length-hoisted.store-wraps
  (list (shl-store (make-string 10)) (shl-store (make-string 25)) (shl-store (make-string 1)) (shl-store (make-string 100)))
  (5 25 1 25))

(deftest string-length-hoisted.empty
  (list (shl-count (make-string 0)) (shl-sum (make-string 0)))
  (0 0))

(deftest string-length-hoisted.values
  (list (shl-count (copy-seq "xaxbx")) (shl-sum (copy-seq "ab")))
  (8 197))

(deftest string-length-hoisted.character-vector
  (let ((v (make-array 4 :element-type 'character :initial-element #\x)))
    (list (shl-count v) (shl-sum v)))
  (8 484))

(deftest string-length-hoisted.after-store
  (let ((s (make-string 3 :initial-element #\a)))
    (shl-store s)
    (list (length s) (shl-count s)))
  (3 3))

(deftest string-length-hoisted.fill-pointer-refused
  (handler-case (shl-count (make-array 5 :element-type 'character :fill-pointer 2 :initial-element #\x))
    (error () :error))
  :error)
