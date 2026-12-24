;;; (IF (NOT (< a b c)) ...) with a three-operand comparison (a UTF-8 continuation-byte check: (not (< #x7f byte #xc0))) is a
;;; branch on the two compares, not a T or NIL object made and tested; and CmpSum, the call a sum compared with a
;;; bound (< (+ i 2) end) makes, is open-coded by the JIT.

(setf dotcl:*save-sil* t)

(defun %nnb-bad-p (u)
  (declare (type (unsigned-byte 8) u))
  (if (not (< #x7f u #xc0)) :bad :ok))

(defun %nnb-when (u)
  (declare (type (unsigned-byte 8) u))
  (let ((n 0))
    (declare (fixnum n))
    (when (not (<= #x80 u #xbf)) (incf n 10))
    (unless (not (< 0 u 255)) (incf n 1))
    n))

(deftest not-nary-branch.values
  (list (mapcar #'%nnb-bad-p '(0 127 128 150 191 192 255))
        (mapcar #'%nnb-when '(0 127 128 150 191 192 255)))
  ((:bad :bad :ok :ok :ok :bad :bad)
   (10 11 1 1 1 11 10)))

(deftest-compiled-only not-nary-branch.no-boolean-object
  (let ((sil (%flat-text (dotcl:function-sil #'%nnb-bad-p))))
    (list (null (search "T.Instance" sil)) (null (search "Runtime.IsNotNil" sil))))
  (t t))

(deftest-compiled-only not-nary-branch.cmpsum-is-open-coded
  ;; MethodImplOptions.AggressiveInlining is 256
  (let* ((type (dotnet:static "System.Type" "GetType" "DotCL.Runtime, DotCL.Runtime"))
         (m (dotnet:invoke type "GetMethod" "CmpSum")))
    (/= 0 (logand 256 (dotnet:invoke (dotnet:invoke m "GetMethodImplementationFlags") "GetHashCode"))))
  t)
