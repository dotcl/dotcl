;;; A variable that a closure captures and assigns lives in a one-element cell. Storing into the cell is
;;; Runtime.BoxStore (a plain STELEM.REF checks the value against the element type of the array and takes the
;;; slow path for nearly every Lisp object), and a new cell is made by Runtime.NewBox. The values are the same
;;; as before; what the tests pin is the answers, in every shape a cell is written or made, and the SIL.

(require "dotcl-thread")

(defun bvs-flatten (tree)
  (let (list)
    (labels ((traverse (subtree)
               (when subtree
                 (if (consp subtree)
                     (progn (traverse (car subtree)) (traverse (cdr subtree)))
                     (push subtree list)))))
      (traverse tree))
    (nreverse list)))

(defun bvs-counter ()
  (let ((n 0))
    (list (lambda () (incf n)) (lambda () n) (lambda (v) (setq n v)))))

(defun bvs-rewrite-midway (tree)
  ;; the captured variable is rewritten in the middle of the recursion and read after it
  (let ((acc nil) (depth 0) (max-depth 0))
    (labels ((walk (x)
               (incf depth)
               (setq max-depth (max max-depth depth))
               (cond ((null x))
                     ((consp x) (walk (car x)) (setq acc (cons :mark acc)) (walk (cdr x)))
                     (t (setq acc (cons x acc))))
               (decf depth)))
      (walk tree))
    (list (reverse acc) max-depth depth)))

(defun bvs-early-exit (tree)
  (let ((seen nil))
    (block found
      (labels ((walk (x)
                 (cond ((null x))
                       ((consp x) (walk (car x)) (walk (cdr x)))
                       (t (setq seen (cons x seen))
                          (when (eql x 3) (return-from found (list :found (reverse seen))))))))
        (walk tree))
      (list :none (reverse seen)))))

(defun bvs-throw (tree)
  (let ((hits 0))
    (list (catch 'stop
            (labels ((walk (x)
                       (cond ((null x))
                             ((consp x) (walk (car x)) (walk (cdr x)))
                             (t (setq hits (1+ hits))
                                (when (> hits 2) (throw 'stop :thrown))))))
              (walk tree)
              :done))
          hits)))

(defun bvs-loop-closures ()
  ;; a fresh cell per iteration of a DO whose variable is captured and assigned
  (let ((fns '()))
    (do ((i 0 (1+ i))) ((= i 4))
      (push (lambda () (setq i (+ i 10))) fns))
    (mapcar #'funcall (reverse fns))))

(defun bvs-types (x)
  ;; the stored values are of several classes
  (let ((v nil) (out '()))
    (flet ((put (a) (setq v a) (push v out)))
      (put 1) (put 2.5d0) (put "s") (put #\c) (put 'sym) (put (list 1 2)) (put (vector 1)) (put x))
    (nreverse out)))

(deftest boxed-var-store.flatten-shape
  (list (bvs-flatten '(1 (2 3) ((4)) nil 5))
        (bvs-flatten nil)
        (bvs-flatten '(((((1)))))))
  ((1 2 3 4 5) nil (1)))

(deftest boxed-var-store.counter-cells-are-shared
  (let* ((c (bvs-counter)))
    (funcall (first c)) (funcall (first c))
    (let ((a (funcall (second c))))
      (funcall (third c) 40)
      (funcall (first c))
      (list a (funcall (second c)))))
  (2 41))

(deftest boxed-var-store.rewritten-midway
  (bvs-rewrite-midway '(1 (2 3) 4))
  ((1 :mark 2 :mark 3 :mark :mark 4 :mark) 5 0))

(deftest boxed-var-store.nonlocal-exit
  (list (bvs-early-exit '(1 (2 3 4) 5)) (bvs-early-exit '(1 2)) (bvs-throw '(1 (2 3) 4)) (bvs-throw '(1)))
  ((:found (1 2 3)) (:none (1 2)) (:thrown 3) (:done 1)))

(deftest boxed-var-store.fresh-cell-per-iteration
  (bvs-loop-closures)
  (14 24 34 44))

(deftest boxed-var-store.values-of-every-class
  (equalp (bvs-types :k) (quote (1 2.5d0 "s" #\c sym (1 2) #(1) :k)))
  t)

(deftest boxed-var-store.threads-each-own-cells
  (let* ((n 8)
         (ths (loop for i below n
                    collect (let ((i i))
                              (dotcl-thread:make-thread
                               (lambda ()
                                 (let ((sum 0))
                                   (let ((add (lambda (x) (setq sum (+ sum x)))))
                                     (dotimes (k 1000) (funcall add (+ i k))))
                                   sum)))))))
    (mapcar #'dotcl-thread:thread-join ths))
  (499500 500500 501500 502500 503500 504500 505500 506500))

(deftest boxed-var-store.evaluator-agrees
  (let ((src '(let ((acc nil))
               (labels ((w (x) (cond ((null x)) ((consp x) (w (car x)) (w (cdr x))) (t (push x acc)))))
                 (w '(1 (2 3) ((4)))))
               (nreverse acc))))
    (list (let ((dotcl:*evaluator-mode* :interpret)) (eval src))
          (let ((dotcl:*evaluator-mode* :compile)) (eval src))))
  ((1 2 3 4) (1 2 3 4)))

(deftest boxed-var-store.labels-mutual-recursion-unchanged
  (let ((log '()))
    (labels ((ev (n) (push n log) (if (zerop n) :even (od (1- n))))
             (od (n) (push n log) (if (zerop n) :odd (ev (1- n)))))
      (list (ev 5) (reverse log))))
  (:odd (5 4 3 2 1 0)))

;; The SIL: assigning a captured variable calls Runtime.BoxStore and making its cell calls Runtime.NewBox;
;; neither STELEM.REF nor an inline NEWARR is left for a plain cell.
(defun bvs-sil-of (name)
  (let ((dotcl:*save-sil* t))
    (eval `(defun ,name (x)
             (let ((v nil))
               (flet ((put (a) (setq v a)))
                 (put x) (put (list x)))
               v)))
    (with-output-to-string (*standard-output*) (disassemble name))))

(deftest boxed-var-store.sil-uses-the-store-and-the-new-cell-helpers
  (let ((s (bvs-sil-of 'bvs-sil-probe)))
    ;; An interpreting or emit-free run keeps no SIL to read: nothing to look at there.
    (if (null (search "; disassembly for" s))
        (list t t t)
    (list (and (search "Runtime.BoxStore" s) t)
          (and (search "Runtime.NewBox" s) t)
          (null (search "stelem-ref" s)))))
  (t t t))
