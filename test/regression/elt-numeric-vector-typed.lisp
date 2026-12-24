;;; ELT of a local declared as a numeric vector reads the element as AREF does (unboxed), where it
;;; was a generic call that boxed the subscript and the element: local-time's TRANSITION-POSITION,
;;; a binary search over a (simple-array (signed-byte 32) (*)), took 77 ns a call against 34 ns.
;;; The values must not change: the extremes of each element type, a subscript at the ends, an
;;; out-of-range subscript still an error, and a vector with a fill pointer still stops at it
;;; (only a SIMPLE-ARRAY declaration is read as AREF; (VECTOR ..) and (ARRAY ..) stay ELT).

(defun %enu-sb32 (h i)
  (declare (type (simple-array (signed-byte 32) (*)) h) (fixnum i))
  (elt h i))

(defun %enu-u8 (h i)
  (declare (type (simple-array (unsigned-byte 8) (*)) h) (fixnum i))
  (elt h i))

(defun %enu-fixnum (h i)
  (declare (type (simple-array fixnum (*)) h) (fixnum i))
  (elt h i))

(defun %enu-double (h i)
  (declare (type (simple-array double-float (*)) h) (fixnum i))
  (elt h i))

(defun %enu-compare (needle h i)
  (declare (type (simple-array (signed-byte 32) (*)) h) (integer needle) (fixnum i))
  (< needle (elt h i)))

(defun %enu-search (needle haystack)
  (declare (type integer needle) (type (simple-array (signed-byte 32) (*)) haystack))
  (loop with start of-type (signed-byte 32) = 0
        with end of-type (signed-byte 32) = (length haystack)
        for middle of-type (signed-byte 32) = (floor (+ end start) 2)
        while (< start end)
        do (if (< needle (elt haystack middle)) (setf end middle) (setf start (1+ middle)))
        finally (return (1- start))))

(defun %enu-fill-pointer (v i)
  (declare (type (vector (signed-byte 32)) v) (fixnum i))
  (handler-case (elt v i) (error () :error)))

(defun %enu-fill-pointer-fixnum (v i)
  (declare (type (vector fixnum) v) (fixnum i))
  (handler-case (elt v i) (error () :error)))

(defun %enu-array-double (v i)
  (declare (type (array double-float (*)) v) (fixnum i))
  (handler-case (elt v i) (error () :error)))

(deftest elt-numeric-vector-typed.extremes
  (let ((h (make-array 4 :element-type '(signed-byte 32)
                         :initial-contents (list -2147483648 -1 0 2147483647))))
    (list (%enu-sb32 h 0) (%enu-sb32 h 1) (%enu-sb32 h 2) (%enu-sb32 h 3)))
  (-2147483648 -1 0 2147483647))

(deftest elt-numeric-vector-typed.other-element-types
  (list (%enu-u8 (make-array 2 :element-type '(unsigned-byte 8) :initial-contents '(0 255)) 1)
        (%enu-fixnum (make-array 2 :element-type 'fixnum
                                   :initial-contents (list most-negative-fixnum most-positive-fixnum)) 0)
        (%enu-double (make-array 2 :element-type 'double-float :initial-contents '(1.5d0 -2.25d0)) 1))
  (255 #.most-negative-fixnum -2.25d0))

(deftest elt-numeric-vector-typed.comparison-and-binary-search
  (let ((h (make-array 5 :element-type '(signed-byte 32) :initial-contents '(0 200 400 600 800))))
    (list (%enu-compare 5 h 1) (%enu-compare 200 h 1) (%enu-compare (expt 10 30) h 1)
          (%enu-search -3 h) (%enu-search 0 h) (%enu-search 399 h) (%enu-search 400 h) (%enu-search 9999 h)))
  (t nil nil -1 0 1 2 4))

(deftest elt-numeric-vector-typed.out-of-range-is-an-error
  (let ((h (make-array 3 :element-type '(signed-byte 32) :initial-element 7)))
    (list (handler-case (%enu-sb32 h 3) (error () :error))
          (handler-case (%enu-sb32 h -1) (error () :error))
          (%enu-sb32 h 2)))
  (:error :error 7))

(deftest elt-numeric-vector-typed.fill-pointer-vector
  ;; A (VECTOR ...) or (ARRAY ...) declaration may hold a vector with a fill pointer: ELT stops at it.
  (let ((v (make-array 5 :element-type '(signed-byte 32) :initial-contents '(1 2 3 4 5) :fill-pointer 3))
        (f (make-array 5 :element-type 'fixnum :initial-contents '(10 20 30 40 50) :fill-pointer 2))
        (d (make-array 4 :element-type 'double-float :initial-contents '(1d0 2d0 3d0 4d0) :fill-pointer 1)))
    (list (%enu-fill-pointer v 2) (%enu-fill-pointer v 3) (%enu-fill-pointer v 4)
          (%enu-fill-pointer-fixnum f 1) (%enu-fill-pointer-fixnum f 2)
          (%enu-array-double d 0) (%enu-array-double d 1)))
  (3 :error :error 20 :error 1d0 :error))
