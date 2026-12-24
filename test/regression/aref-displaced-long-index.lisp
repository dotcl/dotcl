;;; AREF and (SETF AREF) of a displaced one-dimensional array with a fixnum subscript read and
;;; store through the displacement without boxing the subscript.

(defun %adl-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defun %adl-sum (d n)
  (declare (fixnum n))
  (let ((s 0))
    (declare (fixnum s))
    (dotimes (i n) (setq s (the fixnum (+ s (the fixnum (aref d i))))))
    s))

(defun %adl-fill (d n)
  (declare (fixnum n))
  (dotimes (i n) (setf (aref d i) 7))
  d)

(defun %adl-make ()
  (let* ((big (make-array 600000 :initial-element 1))
         (d (make-array 400000 :displaced-to big :displaced-index-offset 100000)))
    (values big d)))

(deftest aref-displaced-long-index.values
  (multiple-value-bind (big d) (%adl-make)
    (setf (aref big 100000) 11 (aref big 499999) 13)
    (list (%adl-sum d 400000) (aref d 0) (aref d 399999)
          (progn (%adl-fill d 400000) (list (aref big 99999) (aref big 100000) (aref big 499999) (aref big 500000)))))
  (400022 11 13 (1 7 7 1)))

(deftest aref-displaced-long-index.chain
  (let* ((big (make-array 1000 :initial-element 0))
         (a (make-array 500 :displaced-to big :displaced-index-offset 100))
         (b (make-array 100 :displaced-to a :displaced-index-offset 20)))
    (dotimes (i 100) (setf (aref b i) i))
    (list (aref big 120) (aref big 219) (aref big 220) (aref a 20) (aref a 119)))
  (0 99 0 0 99))

(deftest aref-displaced-long-index.bounds
  (multiple-value-bind (big d) (%adl-make)
    (declare (ignore big))
    (list (handler-case (aref d 400000) (error () :error))
          (handler-case (aref d -1) (error () :error))
          (handler-case (setf (aref d 400000) 1) (error () :error))
          (handler-case (let ((i 400000)) (declare (fixnum i)) (aref d i)) (error () :error))
          (handler-case (let ((i 400000)) (declare (fixnum i)) (setf (aref d i) 1)) (error () :error))))
  (:error :error :error :error :error))

(deftest-compiled-only aref-displaced-long-index.no-boxing-read
  (multiple-value-bind (big d) (%adl-make)
    (declare (ignore big))
    (< (%adl-bytes (lambda () (%adl-sum d 400000))) 100000))
  t)

(deftest-compiled-only aref-displaced-long-index.no-boxing-store
  (multiple-value-bind (big d) (%adl-make)
    (declare (ignore big))
    (< (%adl-bytes (lambda () (%adl-fill d 400000))) 100000))
  t)
