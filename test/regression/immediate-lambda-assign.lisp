;;; ((lambda (x) ...) arg) with plain required parameters is bound as a LET (code generation has done so for a
;;; while); the analysis that decides which variables a closure captures now agrees: a counter the lambda body
;;; assigns is an ordinary local, not a box shared with a closure that is never made. cxml's COLLECT macro is
;;; this shape ((lambda (x) ... (incf i) ...) c).

(setf dotcl:*save-sil* t)

(defun %ila-sum (n) (declare (type fixnum n))
  (let ((i 0)) (declare (type fixnum i))
    (dotimes (k n) ((lambda (x) (incf i x)) k))
    i))
(defun %ila-collect (s)
  (let ((buf (make-array 2 :element-type 'character)) (n 2) (i 0))
    (declare (type fixnum n i))
    (macrolet ((emit (c)
                 `((lambda (x)
                (when (>= i n)
                  (setf n (* 2 n))
                  (let ((nb (make-array n :element-type 'character)))
                    (replace nb buf) (setf buf nb)))
                (setf (aref buf i) x)
                (incf i))
               ,c)))
      (loop for c across s do (emit c)))
    (subseq buf 0 i)))
;; Close by: the lambda body makes a closure of its own over the variable, and the variable stays shared.
(defun %ila-escape ()
  (let ((cnt 0) (fs '()))
    ((lambda (x) (push (lambda () (incf cnt x)) fs)) 5)
    ((lambda (x) (push (lambda () (incf cnt x)) fs)) 7)
    (list (mapcar #'funcall fs) (mapcar #'funcall fs) cnt)))
;; Not plain required parameters: the lambda is still a function that is called.
(defun %ila-optional (n)
  (let ((i 0)) (dotimes (k n) ((lambda (x &optional (y 5)) (incf i (+ x y))) k)) i))
(defun %ila-go ()
  (let ((i 0))
    (tagbody top ((lambda (x) (incf i x) (when (< i 10) (go top))) 3))
    i))
(defun %ila-sil (fn) (%flat-text (dotcl:function-sil fn)))
(defun %ila-bytes (fn &rest args)
  (apply fn args) (apply fn args)
  (floor (min-allocated-bytes-logged (lambda () (dotimes (k 20) (apply fn args)))) 20))

(deftest %ila-values
  (list (%ila-sum 0) (%ila-sum 1) (%ila-sum 100)
        (%ila-collect "hello world, wide enough to grow")
        (%ila-escape)
        (%ila-optional 4)
        (%ila-go))
  (0 0 4950 "hello world, wide enough to grow" ((7 12) (19 24) 24) 26 12))

(deftest-emitting-only %ila-no-box
  (flet ((boxed (fn) (and (or (search "LongBox" (%ila-sil fn)) (search "NewBox" (%ila-sil fn))) t)))
    (list (boxed #'%ila-sum) (boxed #'%ila-collect) (boxed #'%ila-escape) (boxed #'%ila-optional)
          (< (%ila-bytes #'%ila-sum 1000) 100)))
  (nil nil t t t))
(setf dotcl:*save-sil* nil)
