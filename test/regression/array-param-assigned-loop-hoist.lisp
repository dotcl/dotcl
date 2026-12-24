;; An array parameter the body assigns (a swap of a source and a destination grid) is still read through the
;; element buffer inside a loop that does not assign it: the loop is wrapped in a LET that rebinds the parameter.
;; Each function is also defined without the declarations, and the two must give the same values; a loop that
;; assigns the parameter itself, a closure over it and a shadowing binding are left alone.

(setf dotcl:*save-sil* t)

(deftype %apl-m2 () '(simple-array double-float (* *)))

(defmacro %apl-defpair (typed untyped (&rest params) decls &body body)
  `(progn (defun ,typed ,params (declare ,@decls) ,@body)
          (defun ,untyped ,params ,@body)))

(%apl-defpair %apl-sweep %apl-sweep-u (src dst n iters)
    ((type %apl-m2 src dst) (type fixnum n iters) (optimize (safety 1)))
  (dotimes (it iters)
    (loop for i of-type fixnum from 1 below (1- n) do
      (loop for j of-type fixnum from 1 below (1- n) do
        (setf (aref dst i j)
              (* 0.25d0 (+ (aref src (1- i) j) (aref src (1+ i) j) (aref src i (1- j)) (aref src i (1+ j)))))))
    (rotatef src dst))
  src)

;; the loop itself swaps the parameters: the buffer of the first array must not be reused
(%apl-defpair %apl-swap-inside %apl-swap-inside-u (src dst n)
    ((type %apl-m2 src dst) (type fixnum n))
  (let ((s 0d0))
    (dotimes (k 3)
      (dotimes (j n)
        (incf s (aref src 0 j))
        (when (= j 1) (rotatef src dst))))
    s))

;; a closure assigns the parameter
(%apl-defpair %apl-closure %apl-closure-u (src dst n)
    ((type %apl-m2 src dst) (type fixnum n))
  (let ((f (lambda () (setq src dst))) (s 0d0))
    (dotimes (j n) (incf s (aref src 0 j)))
    (funcall f)
    (dotimes (j n) (incf s (aref src 0 j)))
    s))

;; a binding of the same name inside the loop
(%apl-defpair %apl-shadow %apl-shadow-u (src dst n)
    ((type %apl-m2 src dst) (type fixnum n))
  (let ((s 0))
    (dotimes (j n)
      (let ((src (list j))) (incf s (car src))))
    (dotimes (j n) (incf s (floor (aref src 0 j))))
    (rotatef src dst)
    (+ s (floor (aref src 0 0)))))

(defun %apl-grid (n fill)
  (let ((a (make-array (list n n) :element-type 'double-float :initial-element fill)))
    (when (zerop fill)
      (dotimes (i n) (dotimes (j n) (setf (aref a i j) (float (mod (+ (* i 7) (* j 3)) 11) 1d0)))))
    a))

(defun %apl-sum (a n) (let ((s 0d0)) (dotimes (i n) (dotimes (j n) (incf s (* (1+ i) (aref a i j))))) s))

(defun %apl-both (typed untyped n &rest more)
  (let ((r1 (apply typed (%apl-grid n 0d0) (%apl-grid n 100d0) n more))
        (r2 (apply untyped (%apl-grid n 0d0) (%apl-grid n 100d0) n more)))
    (list (if (arrayp r1) (%apl-sum r1 n) r1) (if (arrayp r2) (%apl-sum r2 n) r2))))

(deftest array-param-assigned-loop-hoist.values
  (flet ((same (pair) (and (= (first pair) (second pair)) (/= (first pair) 0))))
    (list (same (%apl-both #'%apl-sweep #'%apl-sweep-u 12 5))
          (same (%apl-both #'%apl-sweep #'%apl-sweep-u 12 6))
          (same (%apl-both #'%apl-swap-inside #'%apl-swap-inside-u 4))
          (same (%apl-both #'%apl-closure #'%apl-closure-u 4))
          (same (%apl-both #'%apl-shadow #'%apl-shadow-u 4))
          (let ((p (%apl-both #'%apl-swap-inside #'%apl-swap-inside-u 4))) (not (= (first p) (* 3 (+ 0 1 2 3) 1d0))))))
  (t t t t t t))

(defun %apl-count (needle fn)
  (let ((s (%flat-text (dotcl:function-sil fn))) (k 0) (p 0))
    (loop (let ((q (search needle s :start2 p)))
            (if q (progn (incf k) (setq p (+ q 1))) (return k))))))

(deftest-emitting-only array-param-assigned-loop-hoist.shape
  (list (%apl-count "Runtime.ArefNum2DD" #'%apl-sweep)
        (%apl-count "Runtime.ArefSetNum2DD" #'%apl-sweep)
        (plusp (%apl-count "Runtime.ArefNum2DD" #'%apl-swap-inside)))
  (0 0 t))

;; The iteration form inside a macro: the buffer is fetched for the expansion too, with and without the swap.
(defmacro %apl-pass (s d n)
  `(loop for i of-type fixnum from 1 below (1- ,n) do
     (loop for j of-type fixnum from 1 below (1- ,n) do
       (setf (aref ,d i j) (* 0.5d0 (+ (aref ,s (1- i) j) (aref ,s (1+ i) j)))))))

(%apl-defpair %apl-macro-sweep %apl-macro-sweep-u (src dst n iters)
    ((type %apl-m2 src dst) (type fixnum n iters) (optimize (safety 1)))
  (dotimes (it iters) (%apl-pass src dst n) (rotatef src dst))
  src)

(%apl-defpair %apl-macro-once %apl-macro-once-u (src dst n)
    ((type %apl-m2 src dst) (type fixnum n) (optimize (safety 1)))
  (%apl-pass src dst n)
  dst)

;; a macro that swaps the parameters itself
(defmacro %apl-pass-swap (s d n)
  `(progn (loop for i of-type fixnum from 1 below (1- ,n) do (setf (aref ,d i 1) (aref ,s i 1)))
          (rotatef ,s ,d)
          (loop for i of-type fixnum from 1 below (1- ,n) do (setf (aref ,d i 2) (+ 1d0 (aref ,s i 2))))))
(%apl-defpair %apl-macro-swap %apl-macro-swap-u (src dst n)
    ((type %apl-m2 src dst) (type fixnum n))
  (%apl-pass-swap src dst n)
  (list src dst))

;; a MACROLET of the same name as a global macro: the local definition is the one that counts
(%apl-defpair %apl-local-macro %apl-local-macro-u (src dst n)
    ((type %apl-m2 src dst) (type fixnum n))
  (macrolet ((%apl-pass (s d n) `(dotimes (i ,n) (setf (aref ,d 0 i) 7d0))))
    (%apl-pass src dst n))
  (rotatef src dst)
  dst)

(deftest array-param-assigned-loop-hoist.macro-values
  (flet ((same (typed untyped n &rest more)
           (let ((p (apply #'%apl-both typed untyped n more)))
             (and (= (first p) (second p)) (/= (first p) 0)))))
    (list (same #'%apl-macro-sweep #'%apl-macro-sweep-u 9 3)
          (same #'%apl-macro-sweep #'%apl-macro-sweep-u 9 4)
          (same #'%apl-macro-once #'%apl-macro-once-u 9)
          (let ((a (%apl-macro-swap (%apl-grid 6 0d0) (%apl-grid 6 100d0) 6))
                (b (%apl-macro-swap-u (%apl-grid 6 0d0) (%apl-grid 6 100d0) 6)))
            (and (= (%apl-sum (first a) 6) (%apl-sum (first b) 6)) (= (%apl-sum (second a) 6) (%apl-sum (second b) 6))))
          (same #'%apl-local-macro #'%apl-local-macro-u 6)))
  (t t t t t))

(deftest-emitting-only array-param-assigned-loop-hoist.macro-shape
  (list (%apl-count "Runtime.ArefNum2DD" #'%apl-macro-sweep)
        (%apl-count "Runtime.ArefSetNum2DD" #'%apl-macro-sweep)
        (%apl-count "Runtime.ArefNum2DD" #'%apl-macro-once)
        (%apl-count "Runtime.ArefNum2DD" #'%apl-macro-swap))
  (0 0 0 0))
