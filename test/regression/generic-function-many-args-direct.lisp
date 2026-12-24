;;; A generic function called with 5 to 8 arguments keeps the arguments in locals: no argument array is built for a method that
;;; does not use CALL-NEXT-METHOD (it was 72 to 88 B a call; cl-ppcre's SCAN with :START :END :REAL-START-POS). The
;;; classes and the keywords are looked up in place; a keyword accepted once is remembered by identity. Every other shape
;;; (CALL-NEXT-METHOD, :AROUND, :BEFORE / :AFTER, EQL methods, an unknown or odd keyword, :ALLOW-OTHER-KEYS, 9 arguments)
;;; takes the array path and gives the same results as before.
(require "dotcl-thread")

(defun %gd-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defgeneric %gd-k (a b &key k1 k2 k3))
(defmethod %gd-k ((a fixnum) b &key k1 k2 k3) (declare (ignorable k3)) (values a b k1 k2))
(defgeneric %gd-p5 (a b c d e))
(defmethod %gd-p5 ((a fixnum) b c d e) (values a b c d e))
(defgeneric %gd-p8 (a b c d e f g h))
(defmethod %gd-p8 ((a fixnum) b c d e f g h) (values a b c d))

(defun %gd-run-k (n) (dotimes (i n) (multiple-value-bind (a b c d) (%gd-k 1 2 :k1 3 :k2 4 :k3 5) (declare (ignore a b c d)))))
(defun %gd-run-p5 (n) (dotimes (i n) (multiple-value-bind (a b c d e) (%gd-p5 1 2 3 4 5) (declare (ignore a b c d e)))))
(defun %gd-run-p8 (n) (dotimes (i n) (multiple-value-bind (a b c d) (%gd-p8 1 2 3 4 5 6 7 8) (declare (ignore a b c d)))))

(deftest-compiled-only generic-direct.no-argument-array
  (list (< (%gd-bytes (lambda () (%gd-run-k 10000))) 50000)
        (< (%gd-bytes (lambda () (%gd-run-p5 10000))) 50000)
        (< (%gd-bytes (lambda () (%gd-run-p8 10000))) 50000))
  (t t t))

(defgeneric %gd-ak (a &key x y))
(defmethod %gd-ak ((a fixnum) &key (x :dx) (y :dy)) (list a x y))
(defgeneric %gd-ak6 (a b c &key x y))
(defmethod %gd-ak6 ((a fixnum) b c &key (x :dx) (y :dy)) (list a b c x y))
(defgeneric %gd-rk (a b c &rest r &key x y))
(defmethod %gd-rk ((a fixnum) b c &rest r &key x y) (declare (ignorable x y)) (list a b c r))
(defgeneric %gd-rest (a b c d e &rest r))
(defmethod %gd-rest ((a fixnum) b c d e &rest r) (list a b c d e r))
(defgeneric %gd-opt (a &optional b c d e f g))
(defmethod %gd-opt ((a fixnum) &optional (b :b) (c :c) d e f g) (list a b c d e f g))
(defgeneric %gd-cnm (a b c d e f))
(defmethod %gd-cnm ((a fixnum) b c d e f) (list :base a f))
(defmethod %gd-cnm ((a (eql 5)) b c d e f) (list :eql5 (call-next-method)))
(defmethod %gd-cnm :around ((a fixnum) b c d e f) (list :around (call-next-method)))
(defgeneric %gd-ba (a b c d e f))
(defvar *%gd-log* nil)
(defmethod %gd-ba :before ((a fixnum) b c d e f) (push :before *%gd-log*))
(defmethod %gd-ba ((a fixnum) b c d e f) (push :primary *%gd-log*) (values a f))
(defmethod %gd-ba :after ((a fixnum) b c d e f) (push :after *%gd-log*))
(defgeneric %gd-eq (a b c d e f))
(defmethod %gd-eq ((a (eql 7)) b c d e f) :seven)
(defmethod %gd-eq ((a fixnum) b c d e f) :fixnum)
(defgeneric %gd-str (a b c d e f))
(defmethod %gd-str ((a string) b c d e f) (list :string a f))
(defmethod %gd-str ((a symbol) b c d e f) (list :symbol a f))
(defmethod %gd-str ((a function) b c d e f) (list :function (funcall a f)))

(deftest generic-direct.keywords
  (list (%gd-ak6 1 2 3 :x 10 :y 20)
        (%gd-ak6 1 2 3 :y 20)
        (%gd-ak6 1 2 3 :x 1 :x 2)
        (%gd-ak6 1 2 3 :x 1 :y 2 :x 3)
        (%gd-ak6 1 2 3 :allow-other-keys t :zz 9 :x 4)
        (%gd-ak6 1 2 3 :x 4 :allow-other-keys nil)
        (handler-case (%gd-ak6 1 2 3 :zz 9) (error () :unknown-key))
        (handler-case (%gd-ak6 1 2 3 :x) (error () :odd-keywords))
        (handler-case (%gd-ak6 1 2 3 "x" 1) (error () :non-symbol-key))
        (%gd-ak6 1 2 3 :x 5 :y 6) (%gd-ak6 1 2 3 :x 5 :y 6)
        (multiple-value-list (%gd-k 1 2 :k1 3 :k2 4 :k3 5))
        (multiple-value-list (%gd-k 1 2 :k3 5 :k1 3))
        (multiple-value-list (%gd-k 1 2 :k1 1 :k1 2 :k2 3))
        (%gd-rk 1 2 3 :x 1 :y 2) (%gd-rk 1 2 3))
  ((1 2 3 10 20) (1 2 3 :dx 20) (1 2 3 1 :dy) (1 2 3 1 2)
   (1 2 3 4 :dy) (1 2 3 4 :dy) :unknown-key :odd-keywords :non-symbol-key
   (1 2 3 5 6) (1 2 3 5 6)
   (1 2 3 4) (1 2 3 nil) (1 2 1 3)
   (1 2 3 (:x 1 :y 2)) (1 2 3 nil)))

(deftest generic-direct.lambda-list-shapes
  (list (%gd-rest 1 2 3 4 5) (%gd-rest 1 2 3 4 5 6 7 8 9)
        (%gd-opt 1) (%gd-opt 1 2 3) (%gd-opt 1 2 3 4 5 6 7)
        (%gd-p5 1 2 3 4 5 )
        (multiple-value-list (%gd-p5 1 2 3 4 5))
        (multiple-value-list (%gd-p8 1 2 3 4 5 6 7 8))
        (handler-case (%gd-p5 1 2 3 4) (error () :too-few))
        (handler-case (%gd-p5 1 2 3 4 5 6) (error () :too-many))
        (handler-case (%gd-p8 :x 2 3 4 5 6 7 8) (error () :no-method)))
  ((1 2 3 4 5 nil) (1 2 3 4 5 (6 7 8 9))
   (1 :b :c nil nil nil nil) (1 2 3 nil nil nil nil) (1 2 3 4 5 6 7)
   1 (1 2 3 4 5) (1 2 3 4) :too-few :too-many :no-method))

(deftest generic-direct.method-combination-and-specializers
  (progn (setq *%gd-log* nil)
  (list (%gd-cnm 1 2 3 4 5 6) (%gd-cnm 5 2 3 4 5 6)
        (multiple-value-list (%gd-ba 1 2 3 4 5 6)) (reverse *%gd-log*)
        (%gd-eq 7 2 3 4 5 6) (%gd-eq 8 2 3 4 5 6)
        (%gd-str "s" 2 3 4 5 6) (%gd-str 'sym 2 3 4 5 6) (%gd-str #'1+ 2 3 4 5 6) (%gd-str (lambda (x) (* 2 x)) 2 3 4 5 6)))
  ((:around (:base 1 6)) (:around (:eql5 (:base 5 6)))
   (1 6) (:before :primary :after)
   :seven :fixnum
   (:string "s" 6) (:symbol sym 6) (:function 7) (:function 12)))

(deftest generic-direct.redefinition
  (list (%gd-eq 8 2 3 4 5 6)
        (progn (defmethod %gd-eq ((a (eql 8)) b c d e f) :eight) (%gd-eq 8 2 3 4 5 6))
        (progn (defmethod %gd-eq ((a fixnum) b c d e f) :fixnum-2) (%gd-eq 9 2 3 4 5 6))
        (progn (remove-method #'%gd-eq (find-method #'%gd-eq nil (list '(eql 8) t t t t t))) (%gd-eq 8 2 3 4 5 6))
        (progn (defgeneric %gd-eq (a b c d e f)) (%gd-eq 9 2 3 4 5 6)))
  (:fixnum :eight :fixnum-2 :fixnum-2 :fixnum-2))

(deftest generic-direct.threads
  (let* ((ths (loop for k below 4
                    collect (let ((k k))
                              (dotcl-thread:make-thread
                               (lambda ()
                                 (let ((ok t))
                                   (dotimes (i 2000)
                                     (multiple-value-bind (a b c d) (%gd-k k i :k1 i :k2 1 :k3 2)
                                       (unless (and (= a k) (= b i) (= c i) (= d 1)) (setq ok nil)))
                                     (multiple-value-bind (a b) (%gd-p8 k i 3 4 5 6 7 8)
                                       (unless (and (= a k) (= b i)) (setq ok nil))))
                                   ok)))))))
    (mapcar #'dotcl-thread:thread-join ths))
  (t t t t))

;; The debugger frame of the generic function: one frame, named for it, whether it links its own (the arity it was
;; defined with) or the caller does (any other count of arguments), and none left after a non-local exit.
(defun %gd-depth () (length (dotcl:backtrace)))
(defgeneric %gd-bt6 (a b c d e f))
(defmethod %gd-bt6 ((a integer) b c d e f) (declare (ignore b c d e f)) (dotcl:backtrace))
(defgeneric %gd-bt8 (a b c d e f g h))
(defmethod %gd-bt8 ((a integer) b c d e f g h) (declare (ignore b c d e f g h)) (dotcl:backtrace))
(defgeneric %gd-btr (&rest r))
(defmethod %gd-btr (&rest r) (declare (ignore r)) (dotcl:backtrace))
(defgeneric %gd-throw6 (a b c d e f))
(defmethod %gd-throw6 ((a integer) b c d e f) (declare (ignore b c d e f)) (throw :gd-out :thrown))

(deftest generic-direct.debugger-frames
  (let ((base (%gd-depth)))
    (loop repeat 2
          collect (list (first (%gd-bt6 1 2 3 4 5 6)) (- (length (%gd-bt6 1 2 3 4 5 6)) base)
                        (first (%gd-bt8 1 2 3 4 5 6 7 8)) (- (length (%gd-bt8 1 2 3 4 5 6 7 8)) base)
                        (first (%gd-btr 1 2 3 4 5 6)) (- (length (%gd-btr 1 2 3 4 5 6)) base)
                        (catch :gd-out (%gd-throw6 1 2 3 4 5 6))
                        (- (%gd-depth) base))))
  (("%GD-BT6" 0 "%GD-BT8" 0 "%GD-BTR" 0 :thrown 0)
   ("%GD-BT6" 0 "%GD-BT8" 0 "%GD-BTR" 0 :thrown 0)))
