;;; A variable that the body assigns (a LOOP FOR (B . REST) ON variable, a SETQ in the body) and
;;; reads through the raw slots of one structure four or more times has its raw slot array fetched
;;; again at each assignment. The expected answers are those of SBCL: the fetch is a hint, and an
;;; object that is not an instance of the structure takes the code every access had before.

(defstruct (sba (:constructor make-sba (x y z m)))
  (x 0d0 :type double-float) (y 0d0 :type double-float) (z 0d0 :type double-float) (m 0d0 :type double-float))
(defstruct (sba-par (:constructor make-sba-par (x y z m)))
  (x 0d0 :type double-float) (y 0d0 :type double-float) (z 0d0 :type double-float) (m 0d0 :type double-float))
(defstruct (sba-kid (:include sba-par) (:constructor make-sba-kid (x y z m n))) (n 0d0 :type double-float))
;; More than four raw slots: the instance keeps them in an array rather than in fields.
(defstruct (sba7 (:constructor make-sba7 (a b c d e f g)))
  (a 0d0 :type double-float) (b 0d0 :type double-float) (c 0d0 :type double-float) (d 0d0 :type double-float)
  (e 0d0 :type double-float) (f 0d0 :type double-float) (g 0d0 :type double-float))

(defun %sba-list ()
  (list (make-sba 1d0 2d0 3d0 4d0) (make-sba 5d0 6d0 7d0 8d0) (make-sba 9d0 10d0 11d0 12d0)))

(defun %sba-loop (l)
  (let ((r nil))
    (loop for (b . rest) on l
          do (setf (sba-x b) (+ (sba-x b) (sba-y b) (sba-z b) (sba-m b)))
             (push (list (sba-x b) (length rest)) r))
    (nreverse r)))
(defun %sba-setq (a c)
  (let ((b a) (r nil))
    (push (+ (sba-x b) (sba-y b)) r)
    (setq b c)
    (push (+ (sba-x b) (sba-y b) (sba-z b) (sba-m b)) r)
    (setq b a)
    (push (sba-z b) r)
    (nreverse r)))
(defun %sba-read-order (a c)
  (let ((b a))
    (list (sba-x b) (sba-y b) (progn (setq b c) (sba-z b)) (sba-x b) (sba-m b))))
(defun %sba-shadow (a c)
  (let ((b a))
    (list (sba-x b) (sba-y b)
          (let ((b c)) (list (sba-x b) (sba-y b) (sba-z b) (sba-m b)))
          (sba-z b) (sba-m b)
          (progn (setq b c) (sba-x b)))))
(defun %sba-closure (a c)
  (let ((b a))
    (let ((f (lambda () (setq b c))))
      (let ((v1 (+ (sba-x b) (sba-y b))))
        (funcall f)
        (list v1 (sba-x b) (sba-y b) (sba-z b) (sba-m b))))))
(defun %sba-include (l)
  (let ((r nil))
    (loop for (b . rest) on l
          do (push (list (sba-par-x b) (sba-par-y b) (sba-par-z b) (sba-par-m b) (length rest)) r))
    (nreverse r)))
(defun %sba-seven (l)
  (let ((r nil))
    (loop for (b . rest) on l
          do (push (+ (sba7-a b) (sba7-b b) (sba7-c b) (sba7-g b) (length rest)) r))
    (nreverse r)))
(defun %sba-error (thunk)
  (handler-case (progn (funcall thunk) :no-error)
    (type-error (e) (list (type-error-datum e) (type-error-expected-type e)))
    (error (e) (type-of e))))

(deftest struct-backing-assigned.loop-variable
  (%sba-loop (%sba-list))
  ((10d0 2) (26d0 1) (42d0 0)))

(deftest struct-backing-assigned.setq-and-shadow
  (list (%sba-setq (make-sba 1d0 2d0 3d0 4d0) (make-sba 10d0 20d0 30d0 40d0))
        (%sba-read-order (make-sba 1d0 2d0 3d0 4d0) (make-sba 10d0 20d0 30d0 40d0))
        (%sba-shadow (make-sba 1d0 2d0 3d0 4d0) (make-sba 10d0 20d0 30d0 40d0))
        (%sba-closure (make-sba 1d0 2d0 3d0 4d0) (make-sba 10d0 20d0 30d0 40d0)))
  ((3d0 100d0 3d0)
   (1d0 2d0 30d0 10d0 40d0)
   (1d0 2d0 (10d0 20d0 30d0 40d0) 3d0 4d0 10d0)
   (3d0 10d0 20d0 30d0 40d0)))

(deftest struct-backing-assigned.included-and-large
  ;; The parent's accessors on a child instance (another layout), and a structure with seven raw slots.
  (list (%sba-include (list (make-sba-par 1d0 2d0 3d0 4d0) (make-sba-kid 5d0 6d0 7d0 8d0 9d0)
                            (make-sba-par 2d0 3d0 4d0 5d0)))
        (%sba-seven (list (make-sba7 1d0 2d0 3d0 4d0 5d0 6d0 7d0) (make-sba7 2d0 2d0 2d0 2d0 2d0 2d0 2d0))))
  (((1d0 2d0 3d0 4d0 2) (5d0 6d0 7d0 8d0 1) (2d0 3d0 4d0 5d0 0))
   (14d0 8d0)))

(deftest struct-backing-assigned.wrong-type-element
  ;; A list element that is not an instance in the middle of the loop: the same error (datum and
  ;; type) as SBCL, and the elements before it were written.
  (let* ((l (list (make-sba 1d0 2d0 3d0 4d0) 5 (make-sba 1d0 2d0 3d0 4d0)))
         (e1 (%sba-error (lambda () (%sba-loop l)))))
    (list e1
          (sba-x (car l))
          (%sba-error (lambda () (%sba-loop (list nil))))
          (let ((e (%sba-error (lambda () (%sba-loop (list (make-sba 1d0 2d0 3d0 4d0)
                                                          (make-sba-kid 5d0 6d0 7d0 8d0 9d0)))))))
            (and (consp e) (typep (first e) 'sba-kid) (second e)))
          (let ((e (%sba-error (lambda () (%sba-seven (list (make-sba7 1d0 2d0 3d0 4d0 5d0 6d0 7d0)
                                                           (make-sba 1d0 2d0 3d0 4d0)))))))
            (and (consp e) (typep (first e) 'sba) (second e)))))
  ((5 sba) 10d0 (nil sba) sba sba7))

;;; A structure redefined after the function was compiled: the old function and a function with
;;; fewer accesses (no fetch) answer the same, including the error.
(defstruct (sba-rd (:constructor make-sba-rd (x y z m)))
  (x 0d0 :type double-float) (y 0d0 :type double-float) (z 0d0 :type double-float) (m 0d0 :type double-float))
(defun %sba-rd-many (l)
  (let ((r nil))
    (loop for (b . rest) on l do (push (+ (sba-rd-x b) (sba-rd-y b) (sba-rd-z b) (sba-rd-m b)) r))
    (nreverse r)))
(defun %sba-rd-few (l)
  (let ((r nil))
    (loop for (b . rest) on l do (push (+ (sba-rd-x b) (sba-rd-m b)) r))
    (nreverse r)))

(deftest-emitting-only struct-backing-assigned.redefinition
  (let ((before (list (%sba-rd-many (list (make-sba-rd 1d0 2d0 3d0 4d0)))
                      (%sba-rd-few (list (make-sba-rd 1d0 2d0 3d0 4d0)))))
        (kinds nil))
    (eval '(defstruct (sba-rd (:constructor make-sba-rd (m z y x)))
            (m 0d0 :type double-float) (z 0d0 :type double-float) (y 0d0 :type double-float)
            (x 0d0 :type double-float)))
    (let ((new (funcall 'make-sba-rd 1d0 2d0 3d0 4d0)))
      (setq kinds (list (equal (%sba-error (lambda () (%sba-rd-many (list new))))
                               (%sba-error (lambda () (%sba-rd-few (list new)))))
                        (equal (%sba-error (lambda () (%sba-rd-many (list 5))))
                               (%sba-error (lambda () (%sba-rd-few (list 5))))))))
    (list before kinds))
  (((10d0) (5d0)) (t t)))
