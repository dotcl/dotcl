;;; A CASE or ECASE whose value is discarded (a statement of a loop body) is compiled for effect, as COND and IF
;;; already were: the last form of a clause, an (INCF N) nobody reads, is not boxed. Same answers as before for the
;;; value of the loop, for the CASE used for its value, for ECASE's error, and for characters outside the BMP.

(defun %cfe-alloc () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(defun %cfe-scan (s start)
  (declare (type simple-string s) (type fixnum start))
  (let ((n start))
    (declare (type fixnum n))
    (dotimes (i (length s))
      (let ((c (char s i)))
        (case c
          ((#\Space #\Tab) (incf n))
          (#\" (incf n 2))
          (#\\ (incf n 3))
          (t (when (char<= #\0 c #\9) (incf n 4))))))
    n))

(defun %cfe-undeclared (s)
  (let ((n 300000) (m 0))
    (dotimes (i (length s))
      (case (char s i) (#\a (incf n)) (#\b (decf m)) (#\c (setq n (+ n 2)))))
    (list n m)))

(defun %cfe-ecase (codes)
  (let ((n 0))
    (dolist (c codes) (ecase c (1 (incf n)) ((2 3) (incf n 10))))
    n))

(defun %cfe-value (x) (case x (1 :one) ((2 3) :few) (t :many)))
(defun %cfe-value-in-progn (x) (let ((r nil)) (case x (1 (setq r 1)) (t (setq r 2))) r))
(defun %cfe-closure (s)
  (let ((n 0) (fs '()))
    (dotimes (i (length s))
      (case (char s i) (#\a (let ((k i)) (push (lambda () (incf n k)) fs))) (t nil)))
    (dolist (f fs) (funcall f))
    n))
(defvar *cfe-special* 0)
(defun %cfe-special (s)
  (let ((*cfe-special* 5))
    (dotimes (i (length s)) (case (char s i) (#\a (incf *cfe-special*)) (#\b (setq *cfe-special* (* 2 *cfe-special*)))))
    *cfe-special*))
(defun %cfe-retyped (s)
  (let ((c #\a) (r '()))
    (dotimes (i (length s))
      (case (char s i) (#\a (setq c 5)) (#\b (setq c "str")) (t nil))
      (push c r))
    (nreverse r)))

(deftest case-for-effect.values
  (let ((big (coerce (list #\Space #\a #\" #\\ #\5 #\x (code-char #xD83D) (code-char #xDE00) (code-char #xD7FF) #\Tab) 'simple-string)))
    (list (%cfe-scan big 0) (%cfe-scan big 300000) (%cfe-scan "" 7)
          (%cfe-undeclared "abcabxc") (%cfe-ecase '(1 2 3 1))
          (mapcar #'%cfe-value '(1 2 3 4)) (mapcar #'%cfe-value-in-progn '(1 5))
          (%cfe-closure "abab") (%cfe-special "aab") (%cfe-retyped "abx")))
  (11 300011 7 (300006 -2) 22 (:one :few :few :many) (1 2) 2 14 (5 "str" "str")))

(deftest case-for-effect.errors
  (list (handler-case (%cfe-ecase '(1 9)) (error () :error))
        (handler-case (%cfe-scan (make-string 3) 0) (error () :error))
        (handler-case (let ((s "ab")) (dotimes (i 3) (case (char s i) (#\a 1) (t 2)))) (error () :error)))
  (:error 0 :error))

(deftest-compiled-only case-for-effect.allocation
  (let ((s (make-string 100000 :initial-element #\Space)))
    (%cfe-scan s 300000)
    (< (min-allocated-bytes-logged (lambda () (%cfe-scan s 300000))) 2000))
  t)
