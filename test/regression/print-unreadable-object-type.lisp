;;; PRINT-UNREADABLE-OBJECT :TYPE T prints the type name with the printer variables of the caller where they
;;; matter, and a symbol type name needs no keyword arguments to WRITE.

(defclass puo-c () ())
(defstruct puo-s)

(defvar *puo-stream* (make-string-output-stream))
(defun puo-run (x n) (dotimes (i n) (print-unreadable-object (x *puo-stream* :type t)) (get-output-stream-string *puo-stream*)))
(defun puo-string (x) (with-output-to-string (s) (print-unreadable-object (x s :type t))))
(defun puo-bytes (thunk) (min-allocated-bytes thunk 5))

(deftest-compiled-only print-unreadable-object-type.allocates-little
  (let* ((x (make-instance 'puo-c))
         (base (puo-bytes (lambda () (dotimes (i 1000) (get-output-stream-string *puo-stream*)))))
         (got (- (puo-bytes (lambda () (puo-run x 1000))) base)))
    (<= got (* 1000 100)))
  t)

(deftest print-unreadable-object-type.values
  (let ((x (make-instance 'puo-c)))
    (list (puo-string x)
          (puo-string (make-puo-s))
          (let ((*print-escape* nil)) (puo-string x))
          (let ((*print-circle* t) (*print-level* 0) (*print-length* 0)) (puo-string x))
          (let ((*print-case* :downcase)) (puo-string x))
          (let ((*package* (find-package "KEYWORD"))) (puo-string x))))
  ("#<PUO-C >" "#<PUO-S >" "#<PUO-C >" "#<PUO-C >" "#<puo-c >" "#<COMMON-LISP-USER::PUO-C >"))

(deftest print-unreadable-object-type.list-type-names-ignore-the-caller-limits
  (list (let ((*print-level* 0) (*print-length* 0)) (puo-string (make-array 3)))
        (let ((*print-circle* t)) (puo-string (make-array 3)))
        (puo-string 'a))
  ("#<(SIMPLE-VECTOR 3) >" "#<(SIMPLE-VECTOR 3) >" "#<SYMBOL >"))

(deftest print-unreadable-object-type.identity-and-body
  (let ((x (make-instance 'puo-c)))
    (list (with-output-to-string (s) (print-unreadable-object (x s :type t) (write-string "body" s)))
          (with-output-to-string (s) (print-unreadable-object (x s) (write-string "body" s)))
          (search "#<PUO-C " (with-output-to-string (s) (print-unreadable-object (x s :type t :identity t))))))
  ("#<PUO-C body>" "#<body>" 0))
