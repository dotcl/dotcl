;;; (LET ((V INIT)) (DECLARE (TYPE T V)) V) -- and the same under a BLOCK nobody returns from, a LOCALLY, or a MACROLET
;;; none of whose macros it uses (a library's generated code wraps a value so: babel's decoders) -- is its INIT when the
;;; range the compiler proves for INIT lies inside T, so (CODE-CHAR it) and the store of it stay on the raw path.
;;; The compiler counts the folds it made (*IDENTITY-LET-FOLDS*, *WRAPPER-FOLDS*): a form that is not that shape, or
;;; whose INIT is not proved inside T, or whose variable is assigned, captured or special, must not be folded.

(defun %ilf-counts (lambda-form)
  (let ((a dotcl-internal::*identity-let-folds*) (w dotcl-internal::*wrapper-folds*))
    (let ((fn (compile nil lambda-form)))
      (list fn (- dotcl-internal::*identity-let-folds* a) (- dotcl-internal::*wrapper-folds* w)))))

(defmacro %ilf-case (body)
  `(let* ((r (%ilf-counts '(lambda (a)
                            (declare (type (simple-array (unsigned-byte 8) (*)) a) (optimize (safety 1)))
                            (let ((s (make-string 2 :initial-element #\a)))
                              (declare (type (simple-array character (*)) s))
                              (setf (schar s 1) (code-char ,body))
                              (char-code (schar s 1))))))
          (a (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(3 200 5 250))))
     (list (handler-case (funcall (first r) a) (error () :error))
           (plusp (second r)) (plusp (third r)))))

(deftest-emitting-only identity-let-fold.folds-what-it-proves
  (list (%ilf-case (let ((o (aref a 1))) (declare (type (unsigned-byte 8) o)) o))
        (%ilf-case (let ((o (aref a 1))) (declare (type (unsigned-byte 8) o)) (block b o)))
        (%ilf-case (macrolet ((h () 1)) (let ((o (aref a 1))) (declare (type (unsigned-byte 8) o)) (block b o))))
        (%ilf-case (locally (aref a 1)))
        (%ilf-case (let ((o (aref a 1))) (declare (type (unsigned-byte 8) o) (type (unsigned-byte 9) o)) o)))
  ((200 t nil) (200 t nil) (200 t t) (200 nil t) (200 t nil)))

(deftest-emitting-only identity-let-fold.leaves-the-rest
  (list (%ilf-case (let ((o (aref a 1))) (declare (type (unsigned-byte 8) o)) (setq o 7) o))
        (%ilf-case (let ((o (aref a 1))) (declare (type (unsigned-byte 8) o)) (funcall (lambda () o))))
        (%ilf-case (let ((o (aref a 1))) (declare (special o) (type (unsigned-byte 8) o)) o))
        (%ilf-case (let ((o (aref a 1))) (declare (type fixnum o)) o))
        (%ilf-case (let ((o (aref a 1))) (declare (type (or null (unsigned-byte 8)) o)) o))
        (%ilf-case (let ((o (aref a 1)) (p 1)) (declare (type (unsigned-byte 8) o)) o))
        (%ilf-case (let ((p 3)) (let ((o (aref a 1))) (declare (type (unsigned-byte 4) p)) o)))
        (%ilf-case (let ((o (aref a 1))) (declare (type (unsigned-byte 4) o)) o))
        (%ilf-case (macrolet ((h () 7)) (let ((o (aref a 1))) (declare (type (unsigned-byte 8) o)) (if (> o 250) (h) o)))))
  ((7 nil nil) (200 nil nil) (200 nil nil) (200 nil nil) (200 nil nil) (200 nil nil) (200 nil nil) (:error nil nil) (200 nil nil)))
