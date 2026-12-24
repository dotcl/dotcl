;;; RETURN-FROM and GO inside the cleanup forms of an UNWIND-PROTECT, to a block or tagbody the
;;; cleanup itself establishes (a DOLIST, a LOOP, a BLOCK, a TAGBODY), are jumps within the cleanup,
;;; not .NET exceptions; to a block or tagbody outside the cleanup they still unwind.

(setf dotcl:*save-sil* t)

(defvar *uce-n* 0)
(defun uce-dolist (l) (unwind-protect 1 (dolist (x l) (incf *uce-n* x))))
(defun uce-block (l) (unwind-protect 1 (block b (when l (return-from b 2)) (incf *uce-n* 100) 3)))
(defun uce-tagbody (n) (unwind-protect 1 (let ((i 0)) (tagbody top (incf i) (when (< i n) (go top))) (incf *uce-n* i))))
(defun uce-loop (l) (unwind-protect :ok (loop for x in l do (when (> x 2) (return)) (incf *uce-n* x))))

(deftest-emitting-only unwind-protect-cleanup-exits.no-exception-in-the-sil
  (flet ((throws (f) (and (search "BlockReturnException" (%flat-text (dotcl:function-sil f))) t))
         (goes (f) (and (search "GoException" (%flat-text (dotcl:function-sil f))) t)))
    (list (throws #'uce-dolist) (throws #'uce-block) (goes #'uce-tagbody) (throws #'uce-loop)))
  (nil nil nil nil))

(deftest unwind-protect-cleanup-exits.values-and-effects
  (progn
    (setq *uce-n* 0)
    (list (uce-dolist '(1 2 3)) *uce-n*
          (progn (setq *uce-n* 0) (uce-dolist nil)) *uce-n*
          (progn (setq *uce-n* 0) (uce-block '(1))) *uce-n*
          (progn (setq *uce-n* 0) (uce-block nil)) *uce-n*
          (progn (setq *uce-n* 0) (uce-tagbody 5)) *uce-n*
          (progn (setq *uce-n* 0) (uce-loop '(1 2 3 4))) *uce-n*))
  (1 6 1 0 1 0 1 100 1 5 :ok 3))

(deftest unwind-protect-cleanup-exits.cleanup-runs-on-a-non-local-exit
  (progn
    (setq *uce-n* 0)
    (list (block out (unwind-protect (return-from out :left) (dolist (x '(1 2 3)) (incf *uce-n* x))))
          *uce-n*
          (catch 'k (unwind-protect (throw 'k :thrown) (dolist (x '(10 20)) (incf *uce-n* x))))
          *uce-n*))
  (:left 6 :thrown 36))

(deftest unwind-protect-cleanup-exits.exit-from-a-cleanup-to-an-outer-block
  (list (block outer
          (unwind-protect :body
            (dolist (x '(1 2 3))
              (when (= x 2) (return-from outer :from-cleanup)))))
        (block outer2
          (let ((i 0))
            (tagbody
             top
               (unwind-protect (incf i)
                 (when (< i 3) (go top)))
               (return-from outer2 i)))))
  (:from-cleanup 3))

(deftest unwind-protect-cleanup-exits.nested-cleanups
  (let ((log '()))
    (unwind-protect
         (unwind-protect :inner
           (dolist (x '(a b)) (push x log))
           (block z (unwind-protect (return-from z 1) (push :z log))))
      (dolist (x '(c d)) (push x log)))
    (reverse log))
  (a b :z c d))

(deftest unwind-protect-cleanup-exits.multiple-values-survive
  (multiple-value-list
   (unwind-protect (values 1 2 3)
     (dolist (x '(1 2)) x)))
  (1 2 3))

(deftest unwind-protect-cleanup-exits.cleanup-in-a-closure
  (let ((n 0))
    (funcall (lambda ()
               (unwind-protect nil
                 (dolist (x '(1 2 3)) (incf n x)))))
    n)
  6)
