;;; A LET-bound simple array the body assigns still takes its element buffer in an inner loop that does not.

(setf dotcl:*save-sil* t)

(defun %labh-roll (s1 s2)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type simple-base-string s1 s2))
  (let* ((n (length s1))
         (m (length s2))
         (prev (make-array (1+ m) :element-type 'fixnum :initial-element 0))
         (curr (make-array (1+ m) :element-type 'fixnum :initial-element 0)))
    (declare (fixnum n m)
             (type (simple-array fixnum (*)) prev curr))
    (dotimes (j (1+ m)) (setf (aref prev j) j))
    (loop for i fixnum from 1 to n do
      (setf (aref curr 0) i)
      (let ((c1 (schar s1 (1- i))))
        (loop for j fixnum from 1 to m do
          (let ((cost (if (char= c1 (schar s2 (1- j))) 0 1)))
            (declare (fixnum cost))
            (setf (aref curr j)
                  (min (1+ (aref prev j))
                       (1+ (aref curr (1- j)))
                       (+ (aref prev (1- j)) cost))))))
      (rotatef prev curr))
    (aref prev m)))

(defun %labh-let-roll (s1 s2)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type simple-base-string s1 s2))
  (let* ((n (length s1))
         (m (length s2)))
    (let ((prev (make-array (1+ m) :element-type 'fixnum :initial-element 0))
          (curr (make-array (1+ m) :element-type 'fixnum :initial-element 0)))
      (declare (fixnum n m)
               (type (simple-array fixnum (*)) prev curr))
      (dotimes (j (1+ m)) (setf (aref prev j) j))
      (loop for i fixnum from 1 to n do
        (setf (aref curr 0) i)
        (let ((c1 (schar s1 (1- i))))
          (loop for j fixnum from 1 to m do
            (let ((cost (if (char= c1 (schar s2 (1- j))) 0 1)))
              (declare (fixnum cost))
              (setf (aref curr j)
                    (min (1+ (aref prev j))
                         (1+ (aref curr (1- j)))
                         (+ (aref prev (1- j)) cost))))))
        (rotatef prev curr))
      (aref prev m))))

(defun %labh-reference (s1 s2)
  (let* ((n (length s1))
         (m (length s2))
         (prev (make-array (1+ m) :initial-element 0))
         (curr (make-array (1+ m) :initial-element 0)))
    (dotimes (j (1+ m)) (setf (aref prev j) j))
    (loop for i from 1 to n do
      (setf (aref curr 0) i)
      (loop for j from 1 to m do
        (setf (aref curr j)
              (min (1+ (aref prev j))
                   (1+ (aref curr (1- j)))
                   (+ (aref prev (1- j))
                      (if (char= (char s1 (1- i)) (char s2 (1- j))) 0 1)))))
      (rotatef prev curr))
    (aref prev m)))

(defun %labh-count (needle s)
  (let ((k 0) (p 0))
    (loop (let ((q (search needle s :start2 p)))
            (if q (progn (incf k) (setq p (+ q 1))) (return k))))))

(deftest let-array-backing-hoisted-loop.values
  (let ((cases '(("kitten" "sitting") ("intention" "execution")
                 ("" "abc") ("abc" "") ("same" "same"))))
    (loop for (a b) in cases
          collect (list (%labh-roll a b) (%labh-let-roll a b) (%labh-reference a b))))
  ((3 3 3) (5 5 5) (3 3 3) (3 3 3) (0 0 0)))

(deftest-emitting-only let-array-backing-hoisted-loop.shape
  (flet ((check (fn)
           (let ((d (%flat-text (dotcl:function-sil fn))))
             (list (plusp (%labh-count "Runtime.BackingI64" d))
                   (plusp (%labh-count "LDELEM-I8" d))))))
    (list (check #'%labh-roll) (check #'%labh-let-roll)))
  ((t t) (t t)))

(setf dotcl:*save-sil* nil)
