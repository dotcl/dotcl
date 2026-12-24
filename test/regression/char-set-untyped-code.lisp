;;; (SETF (CHAR S I) (CODE-CHAR X)) with a fixnum subscript and a code X of no known
;;; type stores the code without building a character when it is a fixnum below 65536,
;;; and otherwise behaves as CODE-CHAR followed by the store.

(setf dotcl:*save-sil* t)

(defun %csu-store (s i x)
  (declare (fixnum i) (type (simple-array character (*)) s))
  (setf (schar s i) (code-char x))
  s)

(defun %csu-value (s i x)
  (declare (fixnum i) (type (simple-array character (*)) s))
  (setf (schar s i) (code-char x)))

(defun %csu-block (s i x)
  (declare (fixnum i) (type (simple-array character (*)) s))
  (setf (schar s i) (code-char (block b (if (< x 0) (return-from b 65) x)))))

(defun %csu-err (thunk)
  (handler-case (progn (funcall thunk) :no-error)
    (type-error () :type-error)))

(deftest char-set-untyped-code.values
  (list (%csu-store (make-string 3 :initial-element #\-) 1 97)
        (%csu-value (make-string 3 :initial-element #\-) 2 65)
        (%csu-block (make-string 3 :initial-element #\-) 0 -5)
        (%csu-block (make-string 3 :initial-element #\-) 0 66)
        (char-code (%csu-value (make-string 2 :initial-element #\-) 0 65535)))
  ("-a-" #\A #\A #\B 65535))

(deftest char-set-untyped-code.errors
  (list (%csu-err (lambda () (%csu-store (make-string 3) 1 "x")))
        (%csu-err (lambda () (%csu-store (make-string 3) 1 -1)))
        (%csu-err (lambda () (%csu-store (make-string 3) 1 70000)))
        (%csu-err (lambda () (%csu-store (make-string 3) 1 1.5)))
        (%csu-err (lambda () (%csu-store (make-string 3) 3 65))))
  (:type-error :type-error :type-error :type-error :type-error))

(deftest-emitting-only char-set-untyped-code.no-code-char-call
  (let ((d (%flat-text (dotcl:function-sil #'%csu-store))))
    (list (not (null (search "Runtime.CharSetCodeObjVoidL" d)))
          (null (search "Runtime.CodeChar" d))))
  (t t))
