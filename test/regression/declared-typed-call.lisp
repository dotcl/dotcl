;;; regression: skip-under-interp
;;; A call of a global function whose own DEFUN gave it a typed entry from its parameter
;;; declarations (see declared-typed-entry.lisp) passes an index the compiler knows to be a
;;; fixnum raw, not boxed: a Fixnum above the small-integer cache is 24 bytes per call.
;;; The answers do not change, and every case that cannot rely on the entry (a call compiled
;;; before the DEFUN, a redefinition, FUNCALL / APPLY / #'F / MAPCAR, TRACE, a function with
;;; &optional / &key / &rest, more than six arguments, a declaimed FTYPE that disagrees) goes the
;;; ordinary way.

(require "dotcl-thread")

(defvar *dtc-buf* (make-array 2100000 :element-type '(unsigned-byte 8) :initial-element 7))
(defvar *dtc-blk* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))

(defun %dtc-sig (name) (dotcl::%typed-entry-signature (fdefinition name)))
(defun %dtc-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

;; A caller compiled before the callee's DEFUN: the ordinary call.
(defun %dtc-early-caller (blk buf)
  (declare (type (simple-array (unsigned-byte 32) (4)) blk) (type (simple-array (unsigned-byte 8) (*)) buf))
  (let ((off 1000000)) (declare (type fixnum off))
    (dotimes (i 100) (%dtc-get blk buf off) (incf off 64)))
  (aref blk 0))

(defun %dtc-get (blk buf off)
  (declare (type (simple-array (unsigned-byte 32) (4)) blk)
           (type (simple-array (unsigned-byte 8) (*)) buf)
           (type (integer 0 4000000) off))
  (setf (aref blk 0) (+ (aref buf off) (aref buf (+ off 1))))
  nil)

(defun %dtc-call-many (n blk buf)
  (declare (type (simple-array (unsigned-byte 32) (4)) blk) (type (simple-array (unsigned-byte 8) (*)) buf)
           (type fixnum n))
  (let ((off 1000000)) (declare (type fixnum off))
    (dotimes (i n) (%dtc-get blk buf off) (incf off 4))
    (aref blk 0)))

(deftest-emitting-only declared-typed-call.signature
  (list (%dtc-sig '%dtc-get) (%dtc-sig '%dtc-early-caller))
  ("OOL>O" nil))

(deftest-compiled-only declared-typed-call.no-allocation
  (list (< (%dtc-bytes (lambda () (%dtc-call-many 100000 *dtc-blk* *dtc-buf*))) 100000)
        (%dtc-call-many 1000 *dtc-blk* *dtc-buf*)
        (> (%dtc-bytes (lambda () (%dtc-early-caller *dtc-blk* *dtc-buf*))) 0))
  (t 14 t))

;; Ranges: the callee's declared range still rejects a value the caller computed.
(defun %dtc-small (v k) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type (integer 0 3) k)) (aref v k))
(defun %dtc-use-small (v k) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type fixnum k)) (%dtc-small v k))
(defun %dtc-use-small0 (v k) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type fixnum k) (optimize (safety 0))) (%dtc-small v k))
(defun %dtc-use-small3 (v k) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type fixnum k) (optimize (safety 3))) (%dtc-small v k))

(defmacro %dtc-err (form)
  `(handler-case ,form (type-error (c) (list :type-error (type-error-datum c))) (error (c) (list :error (type-of c)))))

(deftest declared-typed-call.ranges
  (let ((v (make-array 8 :element-type '(unsigned-byte 8) :initial-contents '(10 11 12 13 14 15 16 17))))
    (list (%dtc-use-small v 0) (%dtc-use-small v 3) (%dtc-use-small3 v 2) (%dtc-use-small0 v 1)
          (%dtc-err (%dtc-use-small v 4)) (%dtc-err (%dtc-use-small v -1))
          (%dtc-err (%dtc-use-small3 v 7)) (%dtc-err (%dtc-use-small v (expt 2 40)))))
  (10 13 12 11 (:type-error 4) (:type-error -1) (:type-error 7) (:type-error 1099511627776)))

;; Indirect calls reach the ordinary entry and give the same answers.
(deftest declared-typed-call.indirect
  (let ((v (make-array 8 :element-type '(unsigned-byte 8) :initial-contents '(10 11 12 13 14 15 16 17))))
    (list (funcall #'%dtc-small v 1) (apply #'%dtc-small (list v 2)) (funcall '%dtc-small v 3)
          (mapcar (lambda (k) (%dtc-small v k)) '(0 1 2 3))
          (mapcar #'%dtc-small (list v v) '(1 2))
          (%dtc-err (funcall #'%dtc-small v 9))
          (%dtc-err (apply #'%dtc-small v '(-2)))))
  (11 12 13 (10 11 12 13) (11 12) (:type-error 9) (:type-error -2)))

;; Redefinition: a caller compiled while the entry existed still works when the function
;; is redefined with no declarations, with others, or as an ordinary function of other arity.
(defun %dtc-redef (v k) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type (integer 0 7) k)) (aref v k))
(defun %dtc-redef-caller (v k) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type fixnum k)) (%dtc-redef v k))

;; EVAL of a DEFUN under :INTERPRET is interpreted: no typed entry to read back.
(deftest-compiled-only declared-typed-call.redefinition
  (let ((v (make-array 8 :element-type '(unsigned-byte 8) :initial-contents '(10 11 12 13 14 15 16 17))))
    (list (%dtc-sig '%dtc-redef) (%dtc-redef-caller v 2)
          (progn (eval '(defun %dtc-redef (v k) (aref v (- 7 k)))) (%dtc-sig '%dtc-redef))
          (%dtc-redef-caller v 2)
          (progn (eval '(defun %dtc-redef (v k) (declare (type (integer 0 1) k)) (aref v (+ k 4))))
                 (%dtc-sig '%dtc-redef))
          (%dtc-redef-caller v 1) (%dtc-err (%dtc-redef-caller v 2))
          (progn (eval '(defun %dtc-redef (v k) (declare (type (integer 0 7) k) (type (simple-array (unsigned-byte 8) (*)) v)) (aref v k)))
                 (%dtc-sig '%dtc-redef))
          (%dtc-redef-caller v 3)))
  ("OL>O" 12 nil 15 "OL>O" 15 (:type-error 2) "OL>O" 13))

;; TRACE replaces the function under the name; UNTRACE puts it back.
(defun %dtc-traced (v k) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type (integer 0 7) k)) (aref v k))
(defun %dtc-traced-caller (v k) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type fixnum k)) (%dtc-traced v k))

(deftest declared-typed-call.trace
  (let ((v (make-array 8 :element-type '(unsigned-byte 8) :initial-contents '(10 11 12 13 14 15 16 17)))
        (out (make-string-output-stream)))
    (list (%dtc-traced-caller v 1)
          (progn (eval '(trace %dtc-traced)) (let ((*trace-output* out)) (%dtc-traced-caller v 2)))
          (progn (eval '(untrace %dtc-traced)) (%dtc-traced-caller v 3))
          (plusp (length (get-output-stream-string out)))))
  (11 12 13 t))

;; Not eligible: &optional / &key / &rest, more than six arguments; a declaimed FTYPE decides.
(defun %dtc-opt (v k &optional (d 0)) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type fixnum k)) (+ d (aref v k)))
(defun %dtc-key (v k &key (d 0)) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type fixnum k)) (+ d (aref v k)))
(defun %dtc-rest (v k &rest r) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type fixnum k)) (+ (length r) (aref v k)))
(defun %dtc-seven (v a b c d e k) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type fixnum k)) (+ a b c d e (aref v k)))
(declaim (ftype (function ((simple-array (unsigned-byte 8) (*)) fixnum) t) %dtc-ft))
(defun %dtc-ft (v k) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type (integer 0 3) k)) (aref v k))
(defun %dtc-use-all (v k) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type fixnum k))
  (list (%dtc-opt v k) (%dtc-opt v k 5) (%dtc-key v k :d 2) (%dtc-rest v k 1 2) (%dtc-seven v 1 1 1 1 1 k) (%dtc-ft v k)))

(deftest-emitting-only declared-typed-call.not-eligible
  (let ((v (make-array 8 :element-type '(unsigned-byte 8) :initial-contents '(10 11 12 13 14 15 16 17))))
    (list (mapcar #'%dtc-sig '(%dtc-opt %dtc-key %dtc-rest %dtc-seven))
          (%dtc-sig '%dtc-ft)
          (%dtc-use-all v 2)
          (%dtc-err (%dtc-use-all v 5))))
  ((nil nil nil nil) "OL>O" (12 17 14 14 17 12) (:type-error 5)))

;; A (SETF F) function and a function called from two threads.
(defun (setf %dtc-set) (val v k) (declare (type (simple-array (unsigned-byte 8) (*)) v) (type fixnum k)) (setf (aref v k) val))
(deftest declared-typed-call.setf-function
  (let ((v (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (%dtc-set v 2) 9)
    (list (coerce v 'list) (ignore-errors (dotcl::%typed-entry-signature (fdefinition '(setf %dtc-set))))))
  ((0 0 9 0) nil))

(defun %dtc-sum (buf start n)
  (declare (type (simple-array (unsigned-byte 8) (*)) buf) (type fixnum start n))
  (let ((blk (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)) (s 0))
    (declare (type fixnum s))
    (dotimes (i n) (%dtc-get blk buf (+ start (* 2 i))) (incf s (aref blk 0)))
    s))

(deftest declared-typed-call.threads
  (let* ((results (make-array 4 :initial-element nil))
         (ths (loop for k below 4
                    collect (let ((k k))
                              (dotcl-thread:make-thread
                               (lambda () (setf (svref results k) (loop repeat 20 sum (%dtc-sum *dtc-buf* (+ 1000000 (* k 1000)) 1000)))))))))
    (dolist (th ths) (dotcl-thread:thread-join th))
    (coerce results 'list))
  (280000 280000 280000 280000))

;; A function loaded from a fasl got its entry in another process, so the compiler's table does
;; not know it: a caller compiled afterwards finds the entry on the function itself.
(defun %dtc-live-callee (blk buf off)
  (declare (type (simple-array (unsigned-byte 32) (4)) blk)
           (type (simple-array (unsigned-byte 8) (*)) buf) (type (integer 0 4000000) off))
  (setf (aref blk 1) (+ (aref buf off) 1))
  nil)
;; The same function under a name the compiler recorded nothing for.
(setf (symbol-function '%dtc-live-callee2) #'%dtc-live-callee)
(defun %dtc-live-caller (n blk buf)
  (declare (type (simple-array (unsigned-byte 32) (4)) blk) (type (simple-array (unsigned-byte 8) (*)) buf)
           (type fixnum n))
  (let ((off 1000000)) (declare (type fixnum off))
    (dotimes (i n) (%dtc-live-callee2 blk buf off) (incf off 4))
    (aref blk 1)))

(deftest-compiled-only declared-typed-call.entry-found-on-the-function
  (list (%dtc-sig '%dtc-live-callee2)
        (< (%dtc-bytes (lambda () (%dtc-live-caller 100000 *dtc-blk* *dtc-buf*))) 100000)
        (%dtc-live-caller 10 *dtc-blk* *dtc-buf*))
  ("OOL>O" t 8))
