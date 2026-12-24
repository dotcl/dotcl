;;; A local function (FLET, or a LABELS that does not name itself) whose body is larger than the
;;; small-function limit, with at most 3 calls and a body size times calls within the total limit, is
;;; substituted at its calls: no closure, no boxed arguments or result. The answers, the order of
;;; side effects and the values returned are those of the called function.

(setf dotcl:*save-sil* t)
(defvar *mlfi-log* nil)
(defvar *mlfi-special* 10)

(defun mlfi-three-sites (n)
  (declare (fixnum n))
  (flet ((f (a b c) (declare (type fixnum a b c))
           (let* ((x (logand (+ a b) #xffff)) (y (logxor x c)) (z (logand (* y 3) #xffff))
                  (w (logior (ash z -1) (logand a 7))))
             (declare (type fixnum x y z w))
             (the fixnum (logand (+ (if (evenp w) (+ x z) (- y z)) (logand c 255) (ash w -2) (logxor a b)) #xffffff)))))
    (let ((s 0) (u 1) (v 2)) (declare (type fixnum s u v))
      (dotimes (i n (list s u v)) (setf s (f s u i)) (setf u (f u v s)) (setf v (f v s u))))))

(defun mlfi-nine-sites (n)
  (declare (fixnum n))
  (flet ((f (a b c) (declare (type fixnum a b c))
           (let* ((x (logand (+ a b) #xffff)) (y (logxor x c)) (z (logand (* y 3) #xffff))
                  (w (logior (ash z -1) (logand a 7))))
             (declare (type fixnum x y z w))
             (the fixnum (logand (+ (if (evenp w) (+ x z) (- y z)) (logand c 255) (ash w -2) (logxor a b)) #xffffff)))))
    (let ((s 0) (u 1) (v 2)) (declare (type fixnum s u v))
      (dotimes (i n (list s u v))
        (setf s (f s u i)) (setf u (f u v s)) (setf v (f v s u)) (setf s (f s v i)) (setf u (f u s i))
        (setf v (f v u i)) (setf s (f s u v)) (setf u (f u v i)) (setf v (f v s i))))))

(defun mlfi-four-sites (n)
  (declare (fixnum n))
  (flet ((f (a b c) (declare (type fixnum a b c))
           (let* ((x (logand (+ a b) #xffff)) (y (logxor x c)) (z (logand (* y 3) #xffff))
                  (w (logior (ash z -1) (logand a 7))))
             (declare (type fixnum x y z w))
             (the fixnum (logand (+ (if (evenp w) (+ x z) (- y z)) (logand c 255) (ash w -2) (logxor a b)) #xffffff)))))
    (let ((s 0) (u 1) (v 2)) (declare (type fixnum s u v))
      (dotimes (i n (list s u v)) (setf s (f s u i)) (setf u (f u v s)) (setf v (f v s u)) (setf s (f s v i))))))

;; (a) a special variable, a lexical read and a lexical assigned by the function
(defun mlfi-captures (k)
  (let ((count 0) (base 5))
    (flet ((f (x)
             (let* ((a (+ x base *mlfi-special*)) (b (* a 2)) (c (- b x)) (d (logand (+ a b c) #xfff)) (e (list a b c d)))
               (incf count)
               (setf base (+ base 1))
               (list (car e) (cadr e) (caddr e) (cadddr e) count base *mlfi-special*))))
      (let ((r1 (f k)) (r2 (let ((*mlfi-special* 100)) (f (+ k 1)))) (r3 (f (+ k 2))))
        (list r1 r2 r3 count base)))))

;; (b) return-from / go leaving the function
(defun mlfi-return-from (list)
  (block outer
    (flet ((check (x)
             (let* ((a (* x x)) (b (+ a 1)) (c (list a b x)) (d (length c)) (e (+ a b d)))
               (when (> e 50) (return-from outer (list :big x e)))
               (push e *mlfi-log*)
               e)))
      (let ((sum 0))
        (dolist (x list (list :done sum))
          (incf sum (check x)))))))

(defun mlfi-go (n)
  (let ((acc nil) (i 0))
    (tagbody
       (flet ((step-fn (x)
                (let* ((a (* x 2)) (b (+ a 1)) (c (list a b)) (d (apply #'+ c)) (e (+ d x)))
                  (push e acc)
                  (when (> e 20) (go done))
                  e)))
         (loop (when (>= i n) (go done))
               (step-fn i)
               (incf i)))
     done)
    (list (reverse acc) i)))

;; (c) the function also used as a value
(defun mlfi-as-value (xs)
  (flet ((f (x) (let* ((a (+ x 1)) (b (* a a)) (c (list a b x)) (d (reduce #'+ c)) (e (+ d a b)))
                  (+ e (length c)))))
    (list (f 1) (f 2) (mapcar #'f xs) (funcall #'f 5))))

;; (d) an inner FLET with the same name, and a parameter named like the function
(defun mlfi-shadow (x)
  (flet ((f (y) (let* ((a (+ y 1)) (b (* a a)) (c (list a b y)) (d (reduce #'+ c)) (e (+ d a b)))
                  (flet ((f (z) (* z 1000))) (+ (f 1) e)))))
    (list (f x) (f (+ x 1)))))

;; (e) multiple values returned
(defun mlfi-values (x)
  (flet ((f (y) (let* ((a (+ y 1)) (b (* a a)) (c (list a b y)) (d (reduce #'+ c)) (e (+ d a b)))
                  (values e (length c) a))))
    (multiple-value-bind (p q r) (f x) (list p q r (multiple-value-list (f (+ x 1))) (f 7)))))

(defun mlfi-values-tail (x)
  (flet ((f (y) (let* ((a (+ y 1)) (b (* a a)) (c (list a b y)) (d (reduce #'+ c)) (e (+ d a b)))
                  (values e (length c) a))))
    (f x)))

(defun mlfi-no-values (x)
  (flet ((f (y) (let* ((a (+ y 1)) (b (* a a)) (c (list a b y)) (d (reduce #'+ c)) (e (+ d a b)))
                  (push e *mlfi-log*) (values))))
    (list (multiple-value-list (f x)) (multiple-value-list (f x)))))

;; the order of side effects of the arguments and the body
(defun mlfi-order ()
  (let ((log nil))
    (flet ((f (a b) (let* ((x (+ a b)) (y (* x 2)) (z (list x y)) (w (reduce #'+ z)) (v (+ w x y)))
                      (push (list :body a b v) log) v))
           )
      (list (f (progn (push :a1 log) 1) (progn (push :b1 log) 2))
            (f (progn (push :a2 log) 3) (progn (push :b2 log) 4))
            (reverse log)))))

;; a LABELS that does not name itself, and one that does
(defun mlfi-labels-plain (n)
  (labels ((f (x) (let* ((a (+ x 1)) (b (* a a)) (c (list a b x)) (d (reduce #'+ c)) (e (+ d a b)))
                    (+ e (length c)))))
    (list (f n) (f (* 2 n)))))

(defun mlfi-labels-recursive (n)
  (labels ((f (x) (let* ((a (+ x 1)) (b (* a a)) (c (list a b x)) (d (reduce #'+ c)))
                    (if (> x 3) (+ d (length c)) (+ d (f (+ x 2)))))))
    (list (f n) (f (+ n 1)))))

(deftest medium-local-function-inline.arithmetic
  (list (mlfi-three-sites 0) (mlfi-three-sites 1) (mlfi-three-sites 5) (equal (mlfi-three-sites 1000) (mlfi-four-sites 1000)))
  ((0 1 2) (16777215 16720136 16697942) (16711708 103422 16671338) nil))

(deftest medium-local-function-inline.captures
  (list (mlfi-captures 1) *mlfi-special*)
  (((16 32 31 79 1 6 10) (108 216 214 538 2 7 100) (20 40 37 97 3 8 10) 3 8) 10))

(deftest medium-local-function-inline.exits
  (let ((*mlfi-log* nil))
    (list (mlfi-return-from '(1 2 3)) (mlfi-return-from '(1 2 3 4 5 6)) (reverse *mlfi-log*)
          (mlfi-go 3) (mlfi-go 100)))
  ((:done 40) (:big 5 54) (6 12 22 6 12 22 36) ((1 6 11) 3) ((1 6 11 16 21) 4)))

(deftest medium-local-function-inline.as-value
  (mlfi-as-value '(3 4))
  (16 29 (46 67) 92))

(deftest medium-local-function-inline.shadow
  (list (mlfi-shadow 2) (mlfi-shadow 5))
  ((1026 1043) (1089 1118)))

(deftest medium-local-function-inline.values
  (let ((*mlfi-log* nil))
    (list (mlfi-values 2) (multiple-value-list (mlfi-values-tail 3)) (mlfi-no-values 1) *mlfi-log*))
  ((26 3 3 (43 3 4) 151) (43 3 4) (nil nil) (13 13)))

(deftest medium-local-function-inline.order
  (mlfi-order)
  (18 42 (:a1 :b1 (:body 1 2 18) :a2 :b2 (:body 3 4 42))))

(deftest medium-local-function-inline.labels
  (list (mlfi-labels-plain 3) (mlfi-labels-recursive 0) (mlfi-labels-recursive 2))
  ((46 121) (53 80) (51 73)))

(deftest-compiled-only medium-local-function-inline.substituted
  (flet ((closures (fn) (let ((s (%flat-text (dotcl:function-sil fn))) (n 0) (p 0))
                          (loop (let ((q (search "MAKE-FUNCTION" s :start2 p))) (if q (setf n (1+ n) p (1+ q)) (return n)))))))
    (list (closures #'mlfi-three-sites) (closures #'mlfi-four-sites) (> (closures #'mlfi-nine-sites) 0)
          (closures #'mlfi-captures) (closures #'mlfi-return-from) (closures #'mlfi-values)
          (> (closures #'mlfi-as-value) 0)))
  (0 0 t 0 0 0 t))

(setf dotcl:*save-sil* nil)

;;; The shape of a library's sequence writer: three LABELS functions with docstrings that call each
;;; other and assign variables of the enclosing function, called from a few places, one of them
;;; reached only through a macro. None of them needs a closure.
(setf dotcl:*save-sil* t)
(defun mlfi-writer (seq start end)
  (declare (fixnum start end))
  (let* ((octet-seen-p nil) (buffer-pos 0) (buffer-size (max 1 (min 4 (- end start))))
         (buffer (make-array buffer-size :element-type '(unsigned-byte 8)))
         (out nil))
    (declare (fixnum buffer-pos buffer-size) (type (array (unsigned-byte 8) *) buffer))
    (macrolet ((octet-writer (form) `(write-octet ,form)))
      (labels ((flush-buffer ()
                 "Sends all octets in BUFFER."
                 (push (coerce (subseq buffer 0 buffer-pos) 'list) out)
                 (setq buffer-pos 0))
               (write-octet (octet)
                 "Adds one octet to the buffer and flushes it if necessary."
                 (declare (type (unsigned-byte 8) octet))
                 (when (>= buffer-pos buffer-size) (flush-buffer))
                 (setf (aref buffer buffer-pos) octet)
                 (incf buffer-pos))
               (write-object (object)
                 "Dispatches on the type of OBJECT."
                 (etypecase object
                   ((unsigned-byte 8) (setq octet-seen-p t) (write-octet object))
                   (character (let ((octet (char-code object)))
                                (when (> octet 255) (error "not latin-1: ~S" object))
                                (octet-writer octet))))))
        (macrolet ((iterate (&body forms)
                     `(loop for index of-type fixnum from start below end
                            do (progn ,@forms)
                            finally (when (plusp buffer-pos) (flush-buffer)))))
          (etypecase seq
            (string (iterate (octet-writer (char-code (char seq index)))))
            (list (iterate (write-object (nth index seq))))))
        (list (nreverse out) octet-seen-p)))))

(deftest medium-local-function-inline.writer
  (flet ((err (thunk) (handler-case (progn (funcall thunk) :none) (error () :error))))
    (list (mlfi-writer "" 0 0) (mlfi-writer "a" 0 1) (mlfi-writer "abcd" 0 4) (mlfi-writer "abcde" 0 5)
          (mlfi-writer "abcdefghij" 2 9) (mlfi-writer (list 1 2 3 4 5 6) 0 6) (mlfi-writer (list #\a 200 #\b) 0 3)
          (mlfi-writer (list 255 0) 0 2) (err (lambda () (mlfi-writer (list (code-char 300)) 0 1)))
          (err (lambda () (mlfi-writer (list 256) 0 1)))))
  ((nil nil) (((97)) nil) (((97 98 99 100)) nil) (((97 98 99 100) (101)) nil) (((99 100 101 102) (103 104 105)) nil) (((1 2 3 4) (5 6)) t) (((97 200 98)) t) (((255 0)) t) :error :error))

(deftest-compiled-only medium-local-function-inline.writer-no-closures
  (flet ((closures (fn) (let ((s (%flat-text (dotcl:function-sil fn))) (n 0) (p 0))
                          (loop (let ((q (search "MAKE-FUNCTION" s :start2 p))) (if q (setf n (1+ n) p (1+ q)) (return n)))))))
    (list (closures #'mlfi-writer)
          (<= (min-allocated-bytes (lambda () (dotimes (i 1000) (mlfi-writer "Content-Type" 0 12)))) 1300000)))
  (0 t))

(setf dotcl:*save-sil* nil)
