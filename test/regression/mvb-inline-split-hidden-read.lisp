;;; A MULTIPLE-VALUE-BIND of a call to an INLINE function is split into the function's LET around
;;; the body. A macro or symbol macro in the body can name a parameter of the function without
;;; showing it, and the split must not capture the caller's variable of that name.

(declaim (inline mih-pair))
(defun mih-pair (x y) (values (+ x y) x))

(defvar *mih-trace* '())
(defun mih-note (x) (push x *mih-trace*) x)
(declaim (notinline mih-note))

(defmacro mih-getx () 'x)

(defun mih-macro ()
  (funcall (lambda (x)
             (multiple-value-bind (a b) (mih-pair (mih-note 2) (mih-note 3))
               (list a b (mih-getx))))
           77))

(defun mih-symbol-macro ()
  (let ((x 77))
    (symbol-macrolet ((mine x))
      (multiple-value-bind (a b) (mih-pair (mih-note 2) (mih-note 3))
        (list a b mine)))))

;;; The neighbouring shape that is still split.
(defun mih-plain (p q)
  (multiple-value-bind (a b) (mih-pair p q)
    (list a b p)))

(deftest mvb-inline-split-macro-reads-parameter-name (mih-macro) (5 2 77))
(deftest mvb-inline-split-symbol-macro-reads-parameter-name (mih-symbol-macro) (5 2 77))
(deftest mvb-inline-split-plain (mih-plain 2 3) (5 2 2))
