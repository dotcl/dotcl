;;; A generic function called with keyword arguments takes the loose-argument path
;;; (3 or 4 arguments) or the array fast path (more); both must keep the keyword checks.

(defclass clk-a () ())
(defclass clk-b (clk-a) ())
(defgeneric clk-g (o x &key k))
(defmethod clk-g ((o clk-a) x &key k) (list :a x k))
(defmethod clk-g ((o clk-b) x &key k j) (declare (ignore j)) (list :b x k (call-next-method)))
(defgeneric clk-h (o &key k))
(defmethod clk-h ((o clk-a) &key k) (list :h k))
(defgeneric clk-w (o a b c &key k))
(defmethod clk-w ((o clk-a) a b c &key k) (list a b c k))
(defgeneric clk-r (o &rest r))
(defmethod clk-r ((o clk-a) &rest r) r)

(defun %clk-err (thunk) (handler-case (progn (funcall thunk) :no-error) (error () :error)))

(deftest clos-loose-keywords.values
  (let ((a (make-instance 'clk-a)))
    (dotimes (i 3) (clk-g a 1 :k 2) (clk-h a :k 3) (clk-w a 1 2 3 :k 4))
    (list (clk-g a 1 :k 2) (clk-g a 1) (clk-h a :k 3) (clk-w a 1 2 3 :k 4) (clk-w a 1 2 3)
          (clk-r a :x 1 :y 2)))
  ((:a 1 2) (:a 1 nil) (:h 3) (1 2 3 4) (1 2 3 nil) (:x 1 :y 2)))

(deftest clos-loose-keywords.errors-after-warmup
  (let ((a (make-instance 'clk-a)))
    (dotimes (i 3) (clk-g a 1 :k 2) (clk-h a :k 3) (clk-w a 1 2 3 :k 4))
    (list (%clk-err (lambda () (clk-g a 1 :z 2)))
          (%clk-err (lambda () (clk-h a :z 2)))
          (%clk-err (lambda () (clk-h a :k)))
          (%clk-err (lambda () (clk-w a 1 2 3 :z 4)))
          (%clk-err (lambda () (clk-w a 1 2 3 :k)))
          (%clk-err (lambda () (clk-h a :z 2 :allow-other-keys t)))
          (%clk-err (lambda () (clk-h a :k 1 :allow-other-keys nil)))))
  (:error :error :error :error :error :no-error :no-error))

(deftest clos-loose-keywords.method-keys-per-entry
  ;; :j is accepted by the CLK-B method only, so it is valid for a CLK-B argument and not for a CLK-A one.
  (let ((a (make-instance 'clk-a)) (b (make-instance 'clk-b)))
    (dotimes (i 3) (clk-g b 1 :j 2) (clk-g a 1 :k 2))
    (list (%clk-err (lambda () (clk-g b 1 :j 2)))
          (%clk-err (lambda () (clk-g a 1 :j 2)))
          (clk-g b 1 :k 5)))
  (:no-error :error (:b 1 5 (:a 1 5))))
