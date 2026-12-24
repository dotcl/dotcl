;;; A LABELS function named like a small FLET function of the same form, with the
;;; LABELS group compiled as closures inside a BLOCK / CATCH / UNWIND-PROTECT: a call
;;; of the name inside a sibling closure means the LABELS function, not the FLET one.

(defun %lsi-block (b)
  (flet ((f (n) (* n 3)))
    (block bk
      (let ((acc 0))
        (labels ((f (n) (incf acc b) (if (> n 0) (g (1- n)) acc))
                 (g (n) (f n)))
          (f 1))))))

(defun %lsi-block-g (b)
  (flet ((f (n) (* n 3)))
    (block bk
      (let ((acc 0))
        (labels ((f (n) (incf acc b) (if (> n 0) (g (1- n)) acc))
                 (g (n) (f n)))
          (g 1))))))

(defun %lsi-catch (b)
  (flet ((f (n) (* n 3)))
    (catch 'lsi
      (let ((acc 0))
        (labels ((f (n) (incf acc b) (if (> n 0) (g (1- n)) acc))
                 (g (n) (f n)))
          (g 1))))))

(defun %lsi-unwind (b)
  (flet ((f (n) (* n 3)))
    (unwind-protect
         (let ((acc 0))
           (labels ((f (n) (incf acc b) (if (> n 0) (g (1- n)) acc))
                    (g (n) (f n)))
             (g 1)))
      nil)))

;; The FLET function is not hidden here: the closure still calls it.
(defun %lsi-unshadowed (b)
  (flet ((f (n) (* n 3)))
    (block bk
      (let ((acc 0))
        (labels ((h (n) (incf acc b) (if (> n 0) (k (1- n)) (+ acc (f n))))
                 (k (n) (h n)))
          (k 2))))))

;; The FLET function is called in the body of the LABELS, outside its definitions.
(defun %lsi-after (b)
  (flet ((f (n) (* n 3)))
    (block bk
      (let ((acc 0))
        (flet ((f (n) (+ n 100)))
          (labels ((h (n) (incf acc b) (if (> n 0) (k (1- n)) (+ acc (f n))))
                   (k (n) (h n)))
            (k 1)))))))

(deftest labels-shadows-inline-flet-in-closure.block-f
  (%lsi-block 7) 14)

(deftest labels-shadows-inline-flet-in-closure.block-g
  (%lsi-block-g 7) 14)

(deftest labels-shadows-inline-flet-in-closure.catch
  (%lsi-catch 7) 14)

(deftest labels-shadows-inline-flet-in-closure.unwind-protect
  (%lsi-unwind 7) 14)

(deftest labels-shadows-inline-flet-in-closure.unshadowed-flet-still-called
  (%lsi-unshadowed 7) 21)

(deftest labels-shadows-inline-flet-in-closure.inner-flet
  (%lsi-after 7) 114)
