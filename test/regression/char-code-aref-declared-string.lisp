;;; (char-code (aref S I)) on a variable declared a string takes the typed CHAR-CODE entry,
;;; as (char-code (char S I)) does, and reads the same characters.

(setf dotcl:*save-sil* t)

(defun %ccas-count (needle fn)
  (let ((s (format nil "~S" (dotcl:function-sil fn))) (k 0) (p 0))
    (loop (let ((q (search needle s :start2 p)))
            (if q (progn (incf k) (setq p (+ q 1))) (return k))))))

(defun %ccas-sum (s)
  (declare (type string s) (optimize (speed 3) (safety 1)))
  (let ((n 0))
    (declare (fixnum n))
    (dotimes (i (length s)) (incf n (char-code (aref s i))))
    n))

(defun %ccas-sum-simple (s)
  (declare (type simple-string s))
  (let ((n 0))
    (declare (fixnum n))
    (dotimes (i (length s)) (incf n (char-code (aref s i))))
    n))

(defun %ccas-sum-untyped (s)
  (let ((n 0))
    (dotimes (i (length s)) (incf n (char-code (aref s i))))
    n))

(deftest char-code-aref-declared-string.values
  (list (%ccas-sum "abc")
        (%ccas-sum (make-array 3 :element-type 'character :adjustable t :fill-pointer 3
                                 :initial-contents "abc"))
        (%ccas-sum-simple (coerce (list (code-char 955) (code-char 66)) 'simple-string))
        (%ccas-sum-untyped "abc")
        (handler-case (char-code (aref (the string (copy-seq "ab")) 5)) (error () :error)))
  (294 294 1021 294 :error))

(deftest-emitting-only char-code-aref-declared-string.typed-entry
  (list (%ccas-count "CharCodeAtL" #'%ccas-sum)
        (%ccas-count "Runtime.ArefL" #'%ccas-sum)
        (%ccas-count "Runtime.ArefL" #'%ccas-sum-simple))
  (1 0 0))

;; A union of string types declared in an inner LOCALLY (what a portable ETYPECASE-unrolling
;; macro expands to) is still a string type: same typed entry, same characters.
(defun %ccas-sum-or (s)
  (declare (type string s) (optimize (speed 3) (safety 1)))
  (let ((n 0))
    (declare (fixnum n))
    (locally (declare (type (or simple-base-string simple-string string) s))
      (dotimes (i (length s)) (incf n (char-code (aref s i)))))
    n))

(defun %ccas-sum-or-mixed (s)
  (declare (type (or string null) s))
  (let ((n 0))
    (declare (fixnum n))
    (when s (dotimes (i (length s)) (incf n (char-code (aref s i)))))
    n))

(deftest char-code-aref-declared-string.or-values
  (list (%ccas-sum-or "abc")
        (%ccas-sum-or "")
        (%ccas-sum-or (coerce "abc" 'simple-base-string))
        (%ccas-sum-or (make-array 3 :element-type 'character :adjustable t :fill-pointer 3
                                    :initial-contents "abc"))
        (%ccas-sum-or (coerce (list (code-char 955) (code-char 66)) 'simple-string))
        (%ccas-sum-or-mixed nil)
        (%ccas-sum-or-mixed "ab"))
  (294 0 294 294 1021 0 195))

(deftest-emitting-only char-code-aref-declared-string.or-typed-entry
  (list (%ccas-count "CharCodeAtL" #'%ccas-sum-or)
        (%ccas-count "Runtime.ArefL" #'%ccas-sum-or)
        (%ccas-count "CharCodeAtL" #'%ccas-sum-or-mixed))
  (1 0 0))
