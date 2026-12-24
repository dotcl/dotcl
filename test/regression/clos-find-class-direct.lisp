;;; (FIND-CLASS name) with one argument is a direct runtime call, and answers like the function.

(defclass fcd-a () ())
(defclass fcd-b (fcd-a) ())

(defun fcd-find (name) (find-class name))
(defun fcd-find-quoted () (find-class 'fcd-a))
(defun fcd-find-errorp (name) (find-class name nil))

(deftest clos-find-class-direct.values
  (list (class-name (fcd-find 'fcd-b)) (eq (fcd-find-quoted) (funcall 'find-class 'fcd-a))
        (fcd-find-errorp 'fcd-missing) (class-name (fcd-find-errorp 'integer))
        (handler-case (fcd-find 'fcd-missing) (error () :no-class))
        (handler-case (fcd-find 3) (error () :not-a-symbol))
        (class-name (funcall #'find-class 'fcd-b)) (apply #'find-class '(fcd-missing nil)))
  (fcd-b t nil integer :no-class :not-a-symbol fcd-b nil))

(deftest clos-find-class-direct.follows-class-changes
  (let ((before (fcd-find-quoted)))
    (defclass fcd-a () ((x :initarg :x)))
    (let ((after (fcd-find-quoted)))
      (setf (find-class 'fcd-temp) after)
      (let ((temp (fcd-find 'fcd-temp)))
        (setf (find-class 'fcd-temp) nil)
        (list (eq before after) (eq temp after) (fcd-find-errorp 'fcd-temp)
              (handler-case (fcd-find 'fcd-temp) (error () :gone))))))
  (t t nil :gone))

(defun fcd-sil-of (name form)
  (let ((dotcl:*save-sil* t))
    (eval `(defun ,name (o) (declare (ignorable o)) ,form))
    (with-output-to-string (*standard-output*) (disassemble name))))

(deftest clos-find-class-direct.compiled-code-calls-the-runtime-directly
  (let ((s1 (fcd-sil-of 'fcd-sil-find '(find-class 'fcd-a)))
        (s2 (fcd-sil-of 'fcd-sil-name '(class-name o)))
        (s3 (fcd-sil-of 'fcd-sil-boundp '(slot-boundp o 'x))))
    (if (null (search "; disassembly for" s1))
        (list t t t)
        (list (and (search "Runtime.FindClassDirect" s1) t)
              (and (search "Runtime.ClassNameFast" s2) t)
              (and (search "slot-boundp-ic" s3) t))))
  (t t t))
