;;; TYPEP, TYPECASE and CHECK-TYPE with a DEFTYPE written with arguments, ((index 5000)): the type is taken apart at compile
;;; time as the bare DEFTYPE name is, and every test answers as the expanded type does.

(deftype tda-index (&optional (max 1000)) `(integer 0 ,max))
(deftype tda-pair (a b) `(cons ,a ,b))
(deftype tda-either (&rest types) `(or ,@types))
(deftype tda-range (&key (lo 0) (hi 10)) `(integer ,lo ,hi))
(deftype tda-vec (n) `(simple-array (unsigned-byte 8) (,n)))
(deftype tda-nested (n) `(and (tda-index ,n) (not (eql 3))))
(deftype tda-broken (n) (error "no expansion ~a" n))

(declaim (notinline tda-1 tda-2 tda-3 tda-4 tda-5 tda-6 tda-7 tda-case tda-check tda-broken-p))
(defun tda-1 (x) (typep x '(tda-index 5000)))
(defun tda-2 (x) (typep x '(tda-index)))
(defun tda-3 (x) (typep x '(tda-pair integer string)))
(defun tda-4 (x) (typep x '(tda-either fixnum symbol (member :z))))
(defun tda-5 (x) (typep x '(tda-range :lo -5 :hi 5)))
(defun tda-6 (x) (typep x '(tda-vec 4)))
(defun tda-7 (x) (typep x '(tda-nested 10)))
(defun tda-case (x)
  (typecase x
    ((tda-index 5) :small) ((tda-index 5000) :medium) ((tda-pair integer integer) :pair) ((tda-range :lo -9 :hi -1) :neg)
    (t :other)))
(defun tda-check (x) (check-type x (tda-index 100)) x)
(defun tda-broken-p (x) (handler-case (typep x '(tda-broken 3)) (error () :error)))

(deftest typep-deftype-args.index-edges
  (mapcar #'tda-1 (list -1 0 1 4999 5000 5001 (expt 2 62) (expt 2 70) 1.0 "5" nil))
  (nil t t t t nil nil nil nil nil nil))
(deftest typep-deftype-args.default-argument
  (mapcar #'tda-2 (list -1 0 1000 1001))
  (nil t t nil))
(deftest typep-deftype-args.pair
  (mapcar #'tda-3 (list (cons 1 "a") (cons 1 1) (cons "a" "a") 5 nil))
  (t nil nil nil nil))
(deftest typep-deftype-args.rest-and-key
  (list (mapcar #'tda-4 (list 1 'a :z "s" 1.5)) (mapcar #'tda-5 (list -6 -5 0 5 6)))
  ((t t t nil nil) (nil t t t nil)))
(deftest typep-deftype-args.sized-vector
  (mapcar #'tda-6 (list (make-array 4 :element-type '(unsigned-byte 8)) (make-array 5 :element-type '(unsigned-byte 8))
                        (make-array 4) "abcd"))
  (t nil nil nil))
(deftest typep-deftype-args.nested
  (mapcar #'tda-7 (list 0 3 4 10 11 -1))
  (t nil t t nil nil))
(deftest typep-deftype-args.typecase
  (mapcar #'tda-case (list 3 5 6 5000 5001 (cons 1 2) -4 -10 "x"))
  (:small :small :medium :medium :other :pair :neg :other :other))
(deftest typep-deftype-args.check-type
  (list (tda-check 100) (handler-case (tda-check 101) (type-error () :type-error)) (handler-case (tda-check -1) (type-error () :type-error)))
  (100 :type-error :type-error))
(deftest typep-deftype-args.expander-error
  (tda-broken-p 1)
  :error)

;; The deftype stays live: a later DEFTYPE of the same name changes the answers of code compiled earlier.
(deftype tda-live (n) `(integer 0 ,n))
(declaim (notinline tda-live-p tda-live-case))
(defun tda-live-p (x) (typep x '(tda-live 10)))
(defun tda-live-case (x) (typecase x ((tda-live 10) :in) (t :out)))
(deftest typep-deftype-args.redefined
  (let ((before (list (tda-live-p 5) (tda-live-p 50) (tda-live-case 5) (tda-live-case 50))))
    (eval '(deftype tda-live (n) `(integer ,n 100)))
    (list before (list (tda-live-p 5) (tda-live-p 50) (tda-live-case 5) (tda-live-case 50))))
  ((t nil :in :out) (nil t :out :in)))
