;;; A generic function called with 5 to 8 arguments whose methods reach CALL-NEXT-METHOD, or that has :around /
;;; :before / :after methods, keeps the arguments in the next-method state instead of an argument array (an
;;; :around + CALL-NEXT-METHOD call of 5 arguments took 176 B, flexi-streams' WRITE-SEQUENCE* 174000 calls in a
;;; test run). Same values for every argument count, call-next-method with and without arguments, nested :around,
;;; keywords, method addition and removal, and threads.

(require "dotcl-thread")

(defun %gc-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defvar *gc-log* nil)
(defvar *gc-count* 0)

(defgeneric %gc-a4 (a b c d))
(defmethod %gc-a4 ((a fixnum) b c d) (+ a b c d))
(defmethod %gc-a4 :around ((a fixnum) b c d) (call-next-method))
(defgeneric %gc-a5 (a b c d e))
(defmethod %gc-a5 ((a fixnum) b c d e) (+ a b c d e))
(defmethod %gc-a5 :around ((a fixnum) b c d e) (call-next-method))
(defgeneric %gc-a6 (a b c d e f))
(defmethod %gc-a6 ((a fixnum) b c d e f) (+ a b c d e f))
(defmethod %gc-a6 :around ((a fixnum) b c d e f) (call-next-method))
(defgeneric %gc-a7 (a b c d e f g))
(defmethod %gc-a7 ((a fixnum) b c d e f g) (+ a b c d e f g))
(defmethod %gc-a7 :around ((a fixnum) b c d e f g) (call-next-method))
(defgeneric %gc-a8 (a b c d e f g h))
(defmethod %gc-a8 ((a fixnum) b c d e f g h) (+ a b c d e f g h))
(defmethod %gc-a8 :around ((a fixnum) b c d e f g h) (call-next-method))
(defgeneric %gc-a9 (a b c d e f g h i))
(defmethod %gc-a9 ((a fixnum) b c d e f g h i) (+ a b c d e f g h i))
(defmethod %gc-a9 :around ((a fixnum) b c d e f g h i) (call-next-method))
;; a primary that calls the next primary, no :around
(defgeneric %gc-p6 (a b c d e f))
(defmethod %gc-p6 ((a number) b c d e f) (+ a b c d e f))
(defmethod %gc-p6 ((a fixnum) b c d e f) (1+ (call-next-method)))
;; :before / :after
(defgeneric %gc-ba (a b c d e f))
(defmethod %gc-ba ((a fixnum) b c d e f) (+ a b c d e f))
(defmethod %gc-ba :before ((a fixnum) b c d e f) (setq *gc-count* (logior *gc-count* 1)))
(defmethod %gc-ba :after ((a fixnum) b c d e f) (setq *gc-count* (logior *gc-count* 10)))

(defun %gc-run4 (n) (let ((s 0)) (dotimes (i n) (incf s (%gc-a4 1 2 3 4))) s))
(defun %gc-run5 (n) (let ((s 0)) (dotimes (i n) (incf s (%gc-a5 1 2 3 4 5))) s))
(defun %gc-run6 (n) (let ((s 0)) (dotimes (i n) (incf s (%gc-a6 1 2 3 4 5 6))) s))
(defun %gc-run7 (n) (let ((s 0)) (dotimes (i n) (incf s (%gc-a7 1 2 3 4 5 6 7))) s))
(defun %gc-run8 (n) (let ((s 0)) (dotimes (i n) (incf s (%gc-a8 1 2 3 4 5 6 7 8))) s))
(defun %gc-runp6 (n) (let ((s 0)) (dotimes (i n) (incf s (%gc-p6 1 2 3 4 5 6))) s))
(defun %gc-runba (n) (let ((s 0)) (dotimes (i n) (incf s (%gc-ba 1 2 3 4 5 6))) s))

;; 10000 calls: the array path took 64 B or more a call, the state in the frame takes none.
(deftest-compiled-only generic-many-args-chain.no-array
  (list (< (%gc-bytes (lambda () (%gc-run4 10000))) 100000)
        (< (%gc-bytes (lambda () (%gc-run5 10000))) 100000)
        (< (%gc-bytes (lambda () (%gc-run6 10000))) 100000)
        (< (%gc-bytes (lambda () (%gc-run7 10000))) 100000)
        (< (%gc-bytes (lambda () (%gc-run8 10000))) 100000)
        (< (%gc-bytes (lambda () (%gc-runp6 10000))) 100000)
        (< (%gc-bytes (lambda () (%gc-runba 10000))) 100000))
  (t t t t t t t))

(deftest generic-many-args-chain.values
  (list (%gc-a4 1 2 3 4) (%gc-a5 1 2 3 4 5) (%gc-a6 1 2 3 4 5 6) (%gc-a7 1 2 3 4 5 6 7)
        (%gc-a8 1 2 3 4 5 6 7 8) (%gc-a9 1 2 3 4 5 6 7 8 9)
        (%gc-p6 1 2 3 4 5 6) (%gc-p6 1.5 2 3 4 5 6)
        (progn (setq *gc-count* 0) (list (%gc-ba 1 2 3 4 5 6) *gc-count*)))
  (10 15 21 28 36 45 22 21.5 (21 11)))

;; CALL-NEXT-METHOD with arguments, nested :around, and the order of the three kinds of method
(defgeneric %gc-n (a b c d e f g))
(defmethod %gc-n ((a number) b c d e f g) (list :num a b c d e f g))
(defmethod %gc-n ((a integer) b c d e f g) (list :int (call-next-method)))
(defmethod %gc-n :around ((a number) b c d e f g) (list :around-num (call-next-method)))
(defmethod %gc-n :around ((a fixnum) b c d e f g) (list :around-fix (call-next-method a (1+ b) c d e f (* 2 g))))
(defmethod %gc-n :before ((a number) b c d e f g) (push (list :before-num b g) *gc-log*))
(defmethod %gc-n :after ((a number) b c d e f g) (push (list :after-num b g) *gc-log*))
(defmethod %gc-n :before ((a fixnum) b c d e f g) (push (list :before-fix b g) *gc-log*))
(defmethod %gc-n :after ((a fixnum) b c d e f g) (push (list :after-fix b g) *gc-log*))

(deftest generic-many-args-chain.next-method
  (progn (setq *gc-log* nil)
         (list (%gc-n 1 2 3 4 5 6 7)
               (reverse *gc-log*)
               (progn (setq *gc-log* nil) (%gc-n 1.5 2 3 4 5 6 7))
               (reverse *gc-log*)))
  ((:around-fix (:around-num (:int (:num 1 3 3 4 5 6 14))))
   ((:before-fix 3 14) (:before-num 3 14) (:after-num 3 14) (:after-fix 3 14))
   (:around-num (:num 1.5 2 3 4 5 6 7))
   ((:before-num 2 7) (:after-num 2 7))))

(deftest generic-many-args-chain.no-next-method
  (list (handler-case (%gc-n :x 2 3 4 5 6 7) (error () :no-method))
        (let ((r (handler-case (%gc-n 1 2 3 4 5 6) (error () :wrong-args)))) r))
  (:no-method :wrong-args))

;; Keywords after four required arguments: the positions past the fourth are checked in place
(defgeneric %gc-k (a b c d &key k1 k2))
(defmethod %gc-k ((a fixnum) b c d &key k1 k2) (list a k1 k2))
(defmethod %gc-k :around ((a fixnum) b c d &key k1 k2) (declare (ignorable k1 k2)) (cons :around (call-next-method)))
(defgeneric %gc-ko (a b c d &key k1))
(defmethod %gc-ko ((a fixnum) b c d &key (k1 :none)) (list a k1))
(defmethod %gc-ko :around ((a fixnum) b c d &key k1) (declare (ignore k1)) (call-next-method))

(deftest generic-many-args-chain.keywords
  (list (%gc-k 1 2 3 4 :k1 5 :k2 6)
        (%gc-k 1 2 3 4 :k2 6)
        (%gc-k 1 2 3 4)
        (%gc-k 1 2 3 4 :k1 5 :k1 7)
        (handler-case (%gc-k 1 2 3 4 :bad 1) (error () :bad-key))
        (handler-case (%gc-k 1 2 3 4 :k1) (error () :odd))
        (%gc-k 1 2 3 4 :bad 1 :allow-other-keys t)
        (%gc-k 1 2 3 4 :k1 5 :allow-other-keys nil)
        (%gc-ko 1 2 3 4 :k1 9)
        (%gc-ko 1 2 3 4)
        (handler-case (%gc-ko 1 2 3 4 :k2 9) (error () :bad-key)))
  ((:around 1 5 6) (:around 1 nil 6) (:around 1 nil nil) (:around 1 5 nil) :bad-key :odd
   (:around 1 nil nil) (:around 1 5 nil) (1 9) (1 :none) :bad-key))

;; A method added or removed between calls changes the chain
(defgeneric %gc-m (a b c d e))
(defmethod %gc-m ((a fixnum) b c d e) (list :prim a))

(deftest generic-many-args-chain.redefinition
  (let ((r '()))
    (push (%gc-m 1 2 3 4 5) r)
    (let ((m (defmethod %gc-m :around ((a fixnum) b c d e) (list :around (call-next-method)))))
      (push (%gc-m 1 2 3 4 5) r)
      (remove-method #'%gc-m m))
    (push (%gc-m 1 2 3 4 5) r)
    (let ((m (defmethod %gc-m :after ((a fixnum) b c d e) (setq *gc-count* 99))))
      (setq *gc-count* 0)
      (push (list (%gc-m 1 2 3 4 5) *gc-count*) r)
      (remove-method #'%gc-m m))
    (setq *gc-count* 0)
    (push (list (%gc-m 1 2 3 4 5) *gc-count*) r)
    (nreverse r))
  ((:prim 1) (:around (:prim 1)) (:prim 1) ((:prim 1) 99) ((:prim 1) 0)))

(deftest generic-many-args-chain.threads
  (let* ((ths (loop for k below 4
                    collect (let ((k k))
                              (dotcl-thread:make-thread
                               (lambda ()
                                 (let ((ok t))
                                   (dotimes (i 2000)
                                     (unless (= (%gc-a8 k i 3 4 5 6 7 8) (+ k i 3 4 5 6 7 8)) (setq ok nil))
                                     (unless (= (%gc-p6 k i 3 4 5 6) (+ 1 k i 3 4 5 6)) (setq ok nil))
                                     (unless (equal (%gc-k k 2 3 4 :k1 i) (list :around k i nil)) (setq ok nil)))
                                   ok))))))
         (results (mapcar #'dotcl-thread:thread-join ths)))
    results)
  (t t t t))
