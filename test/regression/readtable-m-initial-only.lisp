;;; #M is defined in no readtable (a decimal is the number token 1.50m0, read in every readtable), so a program or
;;; library can define #M itself.

(defun %rmio-reader-error-p (thunk)
  (handler-case (progn (funcall thunk) nil)
    (reader-error () t)
    (error () :other-error)))

#+dotcl
(deftest readtable-m-initial-only.initial-has-no-m
  (list (null (get-dispatch-macro-character #\# #\M))
        (null (get-dispatch-macro-character #\# #\m))
        (%rmio-reader-error-p (lambda () (read-from-string "#m1.50")))
        (%rmio-reader-error-p (lambda () (read-from-string "#M\"1.50\"")))
        (dotcl:decimalp (read-from-string "1.50m0"))
        (dotcl:decimalp (let ((*readtable* (copy-readtable nil))) (read-from-string "1.50m0")))
        (dotcl:decimalp (with-standard-io-syntax (read-from-string "1.50m0"))))
  (t t t t t t t))

(deftest readtable-m-initial-only.standard-has-no-m
  (list (null (get-dispatch-macro-character #\# #\M (copy-readtable nil)))
        (null (get-dispatch-macro-character #\# #\m (copy-readtable nil)))
        (with-standard-io-syntax (null (get-dispatch-macro-character #\# #\M)))
        (%rmio-reader-error-p
         (lambda () (let ((*readtable* (copy-readtable nil))) (read-from-string "#m1.5"))))
        (%rmio-reader-error-p
         (lambda () (with-standard-io-syntax (read-from-string "#M1.5")))))
  (t t t t t))

;; a library's own #M, defined on a copy of the standard readtable, is not a conflict
(deftest readtable-m-initial-only.own-m-on-standard-copy
  (let ((rt (copy-readtable nil)))
    (set-dispatch-macro-character #\# #\M (lambda (s c n) (declare (ignore s c n)) :own) rt)
    (let ((*readtable* rt)) (list (read-from-string "#M1") (read-from-string "#m2"))))
  (:own :own))

;; a program that overrides #M on a copy of the current readtable (as SERIES does)
(deftest readtable-m-initial-only.override-on-current-copy
  (let ((rt (copy-readtable)))
    (set-dispatch-macro-character #\# #\M (lambda (s c n) (declare (ignore s c n)) :series) rt)
    (let ((*readtable* rt)) (values (read-from-string "#M(lambda (x) x)"))))
  :series)
