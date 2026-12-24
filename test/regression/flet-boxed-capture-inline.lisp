;;; A small local function that assigns a variable of the enclosing function is substituted at its
;;; calls without an INLINE declaration, so the variable is not reached through a closure.

(setf dotcl:*save-sil* t)

(defun %fbci-count (needle fn)
  (let ((s (format nil "~S" (dotcl:function-sil fn))) (k 0) (p 0))
    (loop (let ((q (search needle s :start2 p)))
            (if q (progn (incf k) (setq p (+ q 1))) (return k))))))

(defun %fbci-run (x)
  (let ((c 0))
    (declare (fixnum c))
    (flet ((bump (a)
             (setq c (+ c a))
             (setq c (+ c 1))
             (setq c (+ c 2))
             (setq c (+ c 3))
             (setq c (+ c 4))
             (setq c (+ c 5))))
      (bump x)
      (bump x)
      c)))

(defun %fbci-escape (x)
  (let ((c 0))
    (declare (fixnum c))
    (flet ((bump (a)
             (setq c (+ c a))
             (setq c (+ c 1))
             (setq c (+ c 2))
             (setq c (+ c 3))
             (setq c (+ c 4))
             (setq c (+ c 5))))
      (mapc #'bump (list x x))
      c)))

(deftest flet-boxed-capture-inline.value
  (list (%fbci-run 1) (%fbci-run 10) (%fbci-escape 1))
  (32 50 32))

(deftest-emitting-only flet-boxed-capture-inline.no-closure
  (list (%fbci-count "LispFunction" #'%fbci-run)
        (plusp (%fbci-count "LispFunction" #'%fbci-escape)))
  (0 t))
