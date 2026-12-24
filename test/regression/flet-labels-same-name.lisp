;;; A local function that hides another of the same name (an FLET function hidden by a LABELS function, the other
;;; way round, three deep) is the one a call reaches. A small FLET function that can be substituted at its calls
;;; was also being substituted into the closures of a LABELS function of the same name, so a call of the LABELS
;;; function inside a closure ran the hidden FLET function (a LABELS pair with an assigned variable, inside a
;;; BLOCK, returned 0 instead of the value).

(defun fln-hidden-by-labels (b)
  (flet ((f (n) (* n 3)))
    (block bk
      (let ((acc 0))
        (labels ((f (n) (incf acc b) (if (> n 0) (g (1- n)) acc))
                 (g (n) (f n)))
          (f 1))))))

(defun fln-hidden-by-labels-no-block (b)
  (flet ((f (n) (* n 3)))
    (let ((acc 0))
      (labels ((f (n) (incf acc b) (if (> n 0) (g (1- n)) acc))
               (g (n) (f n)))
        (f 1)))))

(defun fln-hidden-by-labels-recursion (b)
  (flet ((f (n) (* n 3)))
    (block bk
      (let ((acc 0))
        (labels ((f (n) (incf acc b) (if (> n 0) (g (1- n)) acc))
                 (g (n) (f n)))
          (list (f 3) (f 0) acc))))))

(defun fln-flet-hides-labels (b)
  (block bk
    (let ((acc 0))
      (labels ((f (n) (incf acc b) (if (> n 0) (g (1- n)) acc))
               (g (n) (f n)))
        (flet ((f (n) (* n 100)))
          (list (f 2) (g 2) acc))))))

(defun fln-three-deep (b)
  (flet ((f (n) (* n 3)))
    (block bk
      (let ((acc 0))
        (labels ((f (n) (incf acc b) (if (> n 0) (g (1- n)) acc))
                 (g (n) (f n)))
          (flet ((f (n) (+ n 1000)))
            (let ((acc2 0))
              (labels ((f (n) (incf acc2 n) (if (> n 0) (g (1- n)) (list acc2 acc)))
                       (g (n) (f n)))
                (f 3)))))))))

(defun fln-inner-value (b)
  (flet ((f (n) (* n 3)))
    (block bk
      (let ((acc 0))
        (labels ((f (n) (incf acc b) (if (> n 0) (g (1- n)) (labels ((f () (+ acc 1))) (f))))
                 (g (n) (f n)))
          (f 2))))))

(defun fln-different-name (b)
  (flet ((h (n) (* n 3)))
    (block bk
      (let ((acc 0))
        (labels ((f (n) (incf acc b) (if (> n 0) (g (1- n)) acc))
                 (g (n) (f n)))
          (list (f 1) (h 2)))))))

(deftest flet-labels-same-name.hidden-by-labels
  (list (fln-hidden-by-labels 7) (fln-hidden-by-labels-no-block 7) (fln-hidden-by-labels-recursion 7)
        (fln-different-name 7))
  (14 14 (28 35 35) (14 6)))

(deftest flet-labels-same-name.nested
  (list (fln-flet-hides-labels 7) (fln-three-deep 7) (fln-inner-value 7))
  ((200 21 21) (6 0) 22))
