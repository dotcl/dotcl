;;; (TYPEP x 'BASE-CHAR) and 'STANDARD-CHAR compile to a character test and a compare of the
;;; code: the SIL has no call of the general type interpreter (Runtime.Typep).

(setf dotcl:*save-sil* t)

(defun %tbc-base (c) (if (typep c 'base-char) :base :no))
(defun %tbc-std (c) (if (typep c 'standard-char) :std :no))
(defun %tbc-value (c) (typep c 'base-char))

(deftest-compiled-only typep-base-char.no-type-interpreter
  (flet ((sil (f) (%flat-text (dotcl:function-sil f))))
    (list (null (search "Runtime.Typep" (sil #'%tbc-base)))
          (null (search "Runtime.Typep" (sil #'%tbc-std)))
          (null (search "Runtime.Typep" (sil #'%tbc-value)))))
  (t t t))

(deftest typep-base-char.values
  (list (mapcar #'%tbc-base (list #\a (code-char 127) (code-char 128) (code-char 955) 65 nil "a"))
        (mapcar #'%tbc-std (list #\a #\Newline #\Tab (code-char 126) (code-char 127) #\Space (code-char 31) 7))
        (%tbc-value #\a) (%tbc-value (code-char 200)))
  ((:base :base :no :no :no :no :no) (:std :std :no :std :no :std :no :no) t nil))
