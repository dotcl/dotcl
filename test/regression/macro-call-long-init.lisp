;;; (SETQ U (CONSUME)) with CONSUME a MACROLET (or global) macro that expands into a LET around an IF is compiled for the
;;; raw int64 slot of U like the expansion written out: the byte is not boxed (Fixnum.Make) and unboxed again.
;;; babel's UTF-8 decoder reads every continuation byte this way.

(setf dotcl:*save-sil* t)
(declaim (notinline %mcl-err))
(defun %mcl-err (n) n)

(defmacro %mcl-global-consume (src i end)
  `(let ((n (incf ,i))) (if (= n ,end) (return-from b (%mcl-err 1)) (aref ,src n))))

(defun %mcl-local (src i end)
  (declare (type (simple-array (unsigned-byte 8) (*)) src) (fixnum i end))
  (macrolet ((consume () `(let ((n (incf i))) (if (= n end) (return-from b (%mcl-err 1)) (aref src n)))))
    (let ((u2 0)) (declare (type (unsigned-byte 8) u2))
      (the fixnum (block b (setq u2 (consume)) (+ u2 1))))))

(defun %mcl-global (src i end)
  (declare (type (simple-array (unsigned-byte 8) (*)) src) (fixnum i end))
  (let ((u2 0)) (declare (type (unsigned-byte 8) u2))
    (the fixnum (block b (setq u2 (%mcl-global-consume src i end)) (+ u2 1)))))

(deftest macro-call-long-init.values
  (let ((src (coerce '(10 20 30) '(simple-array (unsigned-byte 8) (*)))))
    (list (%mcl-local src 0 3) (%mcl-local src 1 3) (%mcl-local src 2 3)
          (%mcl-global src 0 3) (%mcl-global src 1 3) (%mcl-global src 2 3)))
  (21 31 1 21 31 1))

(deftest-compiled-only macro-call-long-init.no-box-of-the-byte
  (flet ((count-of (f key)
           (let ((sil (%flat-text (dotcl:function-sil f))) (c 0) (p 0))
             (loop (let ((q (search key sil :start2 p))) (if q (progn (incf c) (setq p (1+ q))) (return c)))))))
    ;; the error arm's argument is the one Fixnum.Make left
    (list (<= (count-of #'%mcl-local "Fixnum.Make") 1) (<= (count-of #'%mcl-global "Fixnum.Make") 1)))
  (t t))
