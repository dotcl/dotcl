;;; An undeclared variable assigned in a loop is a raw integer when its init and every assigned value are
;;; proven to fit, also when the assignments go through an inline function whose body is written with
;;; fixnum macros ((%and a mask) is (the fixnum (logand (the fixnum a) (the fixnum mask))) -- closure-common
;;; and cxml's rod hash): the variable is not boxed once per iteration.

(defmacro %mwa-fx (op &rest xs) `(the fixnum (,op ,@(mapcar (lambda (x) `(the fixnum ,x)) xs))))
(defmacro %mwa-and (&rest xs) `(%mwa-fx logand ,@xs))
(defmacro %mwa-ior (&rest xs) `(%mwa-fx logior ,@xs))
(defmacro %mwa-xor (&rest xs) `(%mwa-fx logxor ,@xs))
(defmacro %mwa-ash (&rest xs) `(%mwa-fx ash ,@xs))

(declaim (inline %mwa-stir))
(defun %mwa-stir (a b)
  (%mwa-and #x3fffffffffffffff
            (%mwa-xor (%mwa-ior (%mwa-ash (%mwa-and a #x1ffffffffffffff) 5) (%mwa-ash a -57)) b)))

(defun %mwa-ref (n seed)
  (let ((res seed))
    (dotimes (i n) (setf res (logand #x3fffffffffffffff
                                     (logxor (logior (ash (logand res #x1ffffffffffffff) 5) (ash res -57)) i))))
    res))
(defun %mwa-hash (n seed) (declare (type fixnum n seed))
  (let ((res seed))
    (do ((i 0 (+ i 1))) ((= i n) res) (declare (type fixnum i))
      (setf res (%mwa-stir res i)))))
;; Close by: values that leave the range, a closure that assigns, a GO that re-enters.
(defun %mwa-grow (n) (declare (type fixnum n))
  (let ((res 1)) (dotimes (i n) (setf res (* res 3))) res))
(defun %mwa-closure (n) (declare (type fixnum n))
  (let ((res 0)) (flet ((bump () (setf res (%mwa-and #xffff (+ res 7))))) (dotimes (i n) (bump))) res))
(defun %mwa-go (n) (declare (type fixnum n))
  (let ((res 5) (i 0))
    (tagbody top (when (>= i n) (go done)) (setf res (%mwa-stir res i)) (incf i) (go top) done)
    res))

(defun %mwa-bytes (fn &rest args)
  (apply fn args) (apply fn args)
  (floor (min-allocated-bytes-logged (lambda () (dotimes (k 20) (apply fn args)))) 20))

(deftest %mwa-values
  (list (loop for n in '(0 1 7 100 1000) collect (= (%mwa-hash n 77) (%mwa-ref n 77)))
        (= (%mwa-hash 50 #x3fffffffffffffff) (%mwa-ref 50 #x3fffffffffffffff))
        (= (%mwa-hash 50 0) (%mwa-ref 50 0))
        (%mwa-grow 50)
        (%mwa-closure 10)
        (= (%mwa-go 40) (%mwa-ref 40 5)))
  ((t t t t t) t t 717897987691852588770249 70 t))

(deftest-emitting-only %mwa-no-box-per-iteration
  (list (< (%mwa-bytes #'%mwa-hash 1000 77) 200)
        (> (%mwa-bytes #'%mwa-grow 50) 200))
  (t t))
