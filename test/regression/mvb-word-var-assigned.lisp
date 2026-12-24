;;; The split of a MULTIPLE-VALUE-BIND over branches ending in VALUES keeps a value in a u64
;;; temporary only when its variable cannot have been assigned something else: by a later init
;;; form of the same LET*, or, for a special variable, by a function called in between.

(defun mwa-later-init (x y)
  (declare (type (unsigned-byte 64) x))
  (multiple-value-bind (a b)
      (if y
          (let* ((v (logand x 255))
                 (z (progn (setq v -5) 1)))
            (values v z))
          (values 1 2))
    (list a b)))

(defvar *mwa-v* 0)

(defun mwa-assign () (setq *mwa-v* -5) 1)
(declaim (notinline mwa-assign))

(defun mwa-special (x y)
  (declare (type (unsigned-byte 64) x))
  (multiple-value-bind (a b)
      (if y
          (let ((*mwa-v* (logand x 255)))
            (let ((z (mwa-assign)))
              (values *mwa-v* z)))
          (values 1 2))
    (list a b)))

;;; The neighbouring shape that stays in words.
(defun mwa-word (x y)
  (declare (type (unsigned-byte 64) x))
  (multiple-value-bind (a b)
      (if y
          (let* ((v (logand x #xffffffffffffffff))
                 (z (logand v 255)))
            (values v z))
          (values 1 2))
    (list a b)))

(deftest mvb-word-var-assigned-by-later-init (mwa-later-init 7 t) (-5 1))
(deftest mvb-word-var-special-assigned (mwa-special 7 t) (-5 1))
(deftest mvb-word-var-kept (mwa-word #xfffffffffffffff7 t) (18446744073709551607 247))
