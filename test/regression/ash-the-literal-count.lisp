;;; (ash X (the fixnum N)) with N a literal is the shift by N: the shape closure-common's and cxml's fixnum macros
;;; (%ash a 5) leave. With the range of X proven (here a LOGAND with a constant mask) the shift is a raw shl, not
;;; Runtime.AshLeftLong plus a box and an unbox per call.

(setf dotcl:*save-sil* t)

(defmacro %atl-fx-op (op &rest xs) `(the fixnum (,op ,@(mapcar (lambda (x) `(the fixnum ,x)) xs))))
(defmacro %atl-and (&rest xs) `(%atl-fx-op logand ,@xs))
(defmacro %atl-ior (&rest xs) `(%atl-fx-op logior ,@xs))
(defmacro %atl-xor (&rest xs) `(%atl-fx-op logxor ,@xs))
(defmacro %atl-ash (&rest xs) `(%atl-fx-op ash ,@xs))

(declaim (inline %atl-stir))
(defun %atl-stir (a b)
  (%atl-and #x3fffffffffffffff
            (%atl-xor (%atl-ior (%atl-ash (%atl-and a #x1ffffffffffffff) 5) (%atl-ash a -57)) b)))

(defun %atl-hash (a b) (declare (type fixnum a b)) (logxor 1 (%atl-stir a b)))
(defun %atl-plain (a b) (declare (type fixnum a b))
  (logxor 1 (logand #x3fffffffffffffff (logxor (logior (ash (logand a #x1ffffffffffffff) 5) (ash a -57)) b))))
(defun %atl-count (a n) (declare (type fixnum a n)) (logxor 1 (the fixnum (ash (the fixnum (logand a #xffff)) (the fixnum n)))))
(defun %atl-sil (fn) (%flat-text (dotcl:function-sil fn)))

(deftest %atl-values
  (let ((as (list 0 1 -1 12345 #x1ffffffffffffff #x3fffffffffffffff (- #x3fffffffffffffff) 987654321987)))
    (list (loop for a in as collect (= (%atl-hash a 77) (%atl-plain a 77)))
          (loop for a in as collect (%atl-count a 3))
          (list (%atl-hash 1 0) (%atl-hash 12345 77))))
  ((t t t t t t t t) (1 9 524281 98761 524281 524281 9 506393)
   (33 395116)))

(deftest-emitting-only %atl-sil-raw-shift
  (flet ((checked (fn) (and (search "Runtime.AshLeftLong" (%atl-sil fn)) t)))
    (list (checked #'%atl-hash) (checked #'%atl-plain)))
  (nil nil))
(setf dotcl:*save-sil* nil)
