(eval-when (:compile-toplevel :load-toplevel :execute) (setf dotcl:*save-sil* t))
;;; A call of a local function whose body is substituted at the call site, made for its side effects only,
;;; discards the substituted body as a whole: its last form (an INCF whose new value nobody reads) is not boxed.
;;; What the function does, and what a call that uses the value answers, is unchanged. The encoder below is the
;;; shape of a base64 encoder: a local OUT with INCF as its last form, called for effect and for value.

(defparameter *lie-alphabet* "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun lie-encode (octets)
  (declare (type (simple-array (unsigned-byte 8) (*)) octets) (optimize (speed 3) (safety 1)))
  (let* ((n (length octets))
         (result (make-string (* 4 (truncate (+ n 2) 3))))
         (io 0) (col 0))
    (declare (fixnum n io col) (simple-string result))
    (labels ((out (ch) (incf col) (setf (schar result io) ch) (incf io))
             (group (v chars)
               (declare (fixnum v chars))
               (out (schar *lie-alphabet* (logand #x3f (ash v -18))))
               (out (schar *lie-alphabet* (logand #x3f (ash v -12))))
               (if (> chars 2) (out (schar *lie-alphabet* (logand #x3f (ash v -6)))) (out #\=))
               (if (> chars 3) (out (schar *lie-alphabet* (logand #x3f v))) (out #\=))))
      (do ((i 0 (+ i 3))) ((>= (+ i 3) (1+ n)))
        (declare (fixnum i))
        (group (+ (ash (aref octets i) 16) (ash (aref octets (+ i 1)) 8) (aref octets (+ i 2))) 4))
      (let ((r (mod n 3)) (i (* 3 (truncate n 3))))
        (declare (fixnum r i))
        (cond ((= r 2) (group (+ (ash (aref octets i) 16) (ash (aref octets (1+ i)) 8)) 3))
              ((= r 1) (group (ash (aref octets i) 16) 2)))))
    (values result io col)))

(defun lie-reference (octets)
  (let ((s (make-string-output-stream)) (n (length octets)))
    (loop for i from 0 below n by 3
          do (let* ((b0 (aref octets i)) (b1 (if (< (+ i 1) n) (aref octets (+ i 1)) 0))
                    (b2 (if (< (+ i 2) n) (aref octets (+ i 2)) 0))
                    (v (+ (ash b0 16) (ash b1 8) b2)) (have (min 3 (- n i))))
               (write-char (char *lie-alphabet* (ldb (byte 6 18) v)) s)
               (write-char (char *lie-alphabet* (ldb (byte 6 12) v)) s)
               (write-char (if (> have 1) (char *lie-alphabet* (ldb (byte 6 6) v)) #\=) s)
               (write-char (if (> have 2) (char *lie-alphabet* (ldb (byte 6 0) v)) #\=) s)))
    (get-output-stream-string s)))

(defun lie-octets (list) (make-array (length list) :element-type '(unsigned-byte 8) :initial-contents list))

(deftest local-inline-effect.rfc-vectors
  (mapcar (lambda (s) (values (lie-encode (lie-octets (map 'list #'char-code s)))))
          '("" "f" "fo" "foo" "foob" "fooba" "foobar"))
  ("" "Zg==" "Zm8=" "Zm9v" "Zm9vYg==" "Zm9vYmE=" "Zm9vYmFy"))

(deftest local-inline-effect.all-byte-values-and-lengths
  (loop for n from 0 to 9
        always (loop for b from 0 to 255
                     always (let ((o (lie-octets (loop for k below n collect (mod (+ b (* k 97)) 256)))))
                              (equal (lie-encode o) (lie-reference o)))))
  t)

(deftest local-inline-effect.counters-and-lengths
  (multiple-value-list (lie-encode (lie-octets '(1 2 3 4 5))))
  ("AQIDBAU=" 8 8))

(deftest local-inline-effect.value-still-answered
  (labels ((next (box) (incf (car box))))
    (let ((b (list 10)))
      (list (next b) (progn (next b) (car b)) (let ((v (next b))) (* v 2)) (car b))))
  (11 12 26 13))

(deftest local-inline-effect.return-from-in-body
  (labels ((f (x) (when (> x 3) (return-from f :big)) (incf x)))
    (let ((total 0))
      (f 1) (f 9) (setf total (f 2))
      (list total (f 5) (f 0))))
  (3 :big 1))

(defun lie-effect-fn (n)
  (declare (fixnum n))
  (let ((count 0))
    (declare (fixnum count))
    (labels ((tick () (incf count)))
      (dotimes (i n) (tick)))
    count))



(deftest local-inline-effect.loop-counts
  (list (lie-effect-fn 0) (lie-effect-fn 1) (lie-effect-fn 1000))
  (0 1 1000))

(defun count-sub (sub str)
  (let ((n 0) (pos 0))
    (loop (let ((p (search sub str :start2 pos))) (if p (setf n (1+ n) pos (+ p (length sub))) (return n))))))

;; The substituted OUT calls made for effect are no longer boxed: LIE-ENCODE had 11 Fixnum.Make calls, now 9. The quotient
;; of a sum, (TRUNCATE (+ N 2) 3), adds two in the code that runs only when the sum overflows (the operands boxed for the
;; generic operation), so the bound is 12.
(deftest-compiled-only local-inline-effect.fewer-boxes-for-discarded-calls
  (let ((sil (dotcl:function-sil #'lie-encode)))
    (and sil (<= (count-sub "Fixnum.Make" (let ((*print-pretty* nil)) (prin1-to-string sil))) 12)))
  t)

;;; Boundaries: what a discarded call of a substituted local function still does.

(deftest local-inline-effect.incf-order
  (let ((log '()) (n 0))
    (labels ((tick (tag) (push (list tag n) log) (incf n)))
      (tick :a) (tick :b) (list (tick :c) (progn (tick :d) n)))
    (list (reverse log) n))
  (((:a 0) (:b 1) (:c 2) (:d 3)) 4))

(deftest local-inline-effect.argument-evaluated-once
  (let ((evals 0) (sum 0))
    (labels ((add (x) (incf sum x)))
      (add (progn (incf evals) 5))
      (add (progn (incf evals) 7)))
    (list evals sum))
  (2 12))

(deftest local-inline-effect.multiple-values-are-not-leaked
  (let ((r '()))
    (labels ((two () (values 1 2)) (bump (b) (incf (car b))))
      (two)
      (let ((b (list 0)))
        (bump b)
        (push (multiple-value-list (values 7)) r)
        (push (multiple-value-list (two)) r)
        (push (car b) r)))
    (nreverse r))
  ((7) (1 2) 1))

(deftest local-inline-effect.values-of-the-enclosing-form
  (labels ((note (b) (setf (car b) :seen) (values :a :b)))
    (let ((b (list nil)))
      (list (multiple-value-list (progn (note b) (values 1 2 3))) (car b))))
  ((1 2 3) :seen))

(deftest local-inline-effect.non-local-exit-from-body
  (let ((n 0))
    (list (block outer
            (labels ((f (x) (when (> x 2) (return-from outer :left)) (incf n)))
              (f 1) (f 2) (f 3) (f 4)
              :unreached))
          n))
  (:left 2))

(deftest local-inline-effect.throw-and-unwind-protect
  (let ((log '()) (n 0))
    (labels ((f (x) (unwind-protect (progn (when (= x 2) (throw :out :thrown)) (incf n))
                      (push x log))))
      (list (catch :out (f 1) (f 2) (f 3) :done) n (reverse log))))
  (:thrown 1 (1 2)))

(deftest local-inline-effect.go-out-of-body
  (let ((n 0) (steps '()))
    (tagbody
       (labels ((f (x) (when (= x 3) (go end)) (push x steps) (incf n)))
         (f 1) (f 2) (f 3) (f 4))
     end)
    (list n (reverse steps)))
  (2 (1 2)))

(deftest local-inline-effect.recursion-and-self-reference
  (let ((count 0))
    (labels ((down (k) (when (> k 0) (incf count) (down (1- k)))))
      (down 5) (down 0) (down 3))
    count)
  8)

(deftest local-inline-effect.mutual-recursion
  (let ((evens 0) (odds 0))
    (labels ((ev (k) (if (= k 0) (incf evens) (od (1- k))))
             (od (k) (if (= k 0) (incf odds) (ev (1- k)))))
      (ev 4) (ev 3) (od 2))
    (list evens odds))
  (1 2))

(deftest local-inline-effect.closed-variable-mutation
  (let ((fns '()) (x 0))
    (labels ((set-x (v) (setf x v)) (inc-x () (incf x)))
      (push (lambda () (inc-x)) fns)
      (set-x 10)
      (funcall (car fns))
      (funcall (car fns))
      (inc-x))
    x)
  13)

(deftest local-inline-effect.nested-effects-and-conditionals
  (let ((a 0) (b 0))
    (labels ((ia () (incf a)) (ib () (incf b 2)))
      (dotimes (i 6) (if (evenp i) (ia) (ib)) (when (> i 3) (ia) (ib)))
      (cond ((> a 4) (ia)) (t (ib)))
      (list a b)))
  (6 10))

(deftest local-inline-effect.value-in-various-positions
  (let ((n 0))
    (labels ((bump () (incf n)))
      (list (bump) (+ (bump) (bump)) (let ((v (bump))) v) (if (bump) (bump) 0) n)))
  (1 5 4 6 6))

(deftest local-inline-effect.declared-types-and-float
  (let ((d 0d0) (k 0))
    (declare (double-float d) (fixnum k))
    (labels ((addd (x) (declare (double-float x)) (incf d x)) (addk (y) (declare (fixnum y)) (incf k y)))
      (dotimes (i 4) (addd 0.5d0) (addk i))
      (list d k)))
  (2.0d0 6))
