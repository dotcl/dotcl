;;; A tail self-call into a parameter held in a raw Int64 slot computes the
;;; argument as an int64 (overflow-checked), also through LET and VALUES around
;;; it, instead of boxing it and unboxing it again.

(setf dotcl:*save-sil* t)

(defun %trla-count (i n acc)
  (declare (fixnum i n acc))
  (if (>= i n)
      (list acc)
      (%trla-count (let ((a i) (b 1)) (values (+ a b))) n (+ acc i))))

(defun %trla-labels (n)
  (declare (fixnum n))
  (labels ((rec (i acc)
             (declare (fixnum i acc))
             (if (>= i n) acc (rec (let ((a i)) (values (1+ a))) (+ acc i)))))
    (rec 0 0)))

(defun %trla-overflow (i)
  (declare (fixnum i))
  (if (< i 0) i (%trla-overflow (+ i most-positive-fixnum))))

(deftest tco-raw-long-args.values
  (list (%trla-count 0 10 0) (%trla-labels 10)
        (handler-case (%trla-overflow 5) (error () :error)))
  ((45) 45 :error))

;; %TRLA-COUNT has the typed entry its declarations give it (a self-recursive function of integer
;; parameters, result an object). Its argument (let ... (values (+ a b))) is not an expression the
;; typed body lowers to a raw add, so the promoting add stays: a known gap of the typed body, not
;; of the ordinary one this file is about. The plain argument form below is lowered.
(defun %trla-count2 (i n acc)
  (declare (fixnum i n acc))
  (if (>= i n)
      (list acc)
      (%trla-count2 (1+ i) n (+ acc i))))

(deftest-compiled-only tco-raw-long-args.raw
  (list (and (search "Runtime.AddFixnum)" (%flat-text (dotcl:function-sil #'%trla-count))) t)
        (and (search "Runtime.AddFixnum)" (%flat-text (dotcl:function-sil #'%trla-count2))) t)
        (%trla-count2 0 10 0))
  (t nil (45)))

(setf dotcl:*save-sil* nil)
