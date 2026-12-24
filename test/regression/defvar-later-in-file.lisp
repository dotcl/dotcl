;;; COMPILE-FILE: a variable that a DEFVAR / DEFPARAMETER / DECLAIM SPECIAL makes special LATER in
;;; the file is lexical in the code compiled before it, also when a later form in the file calls it.

(defvar *cfdl-result* nil)

(defun cfdl-run (name lines)
  (let* ((src (regression-temp-file (format nil "cfdl-~A.lisp" name)))
         (fasl nil))
    (with-open-file (o src :direction :output :if-exists :supersede :if-does-not-exist :create)
      (dolist (l lines) (write-line l o)))
    (unwind-protect
         (progn (setf fasl (compile-file src :output-file (regression-temp-file (format nil "cfdl-~A.fasl" name))))
                (setf *cfdl-result* :unset)
                (load fasl)
                *cfdl-result*)
      (ignore-errors (delete-file src))
      (when fasl (ignore-errors (delete-file fasl))))))

(deftest-emitting-only defvar-later-in-file.later-defvar-is-lexical-before
  (list (cfdl-run "a" '("(defun cfdl-f1 () (let ((cfdl-s1 5)) (cfdl-g1)))"
                        "(defvar cfdl-s1 1)"
                        "(defun cfdl-g1 () cfdl-s1)"
                        "(setf *cfdl-result* (cfdl-f1))"))
        (cfdl-run "e" '("(defun cfdl-f2 () (let ((cfdl-s2 5)) (cfdl-g2)))"
                        "(defparameter cfdl-s2 1)"
                        "(defun cfdl-g2 () cfdl-s2)"
                        "(setf *cfdl-result* (cfdl-f2))"))
        (cfdl-run "f" '("(defun cfdl-f3 () (let ((cfdl-s3 5)) (cfdl-g3)))"
                        "(defvar cfdl-s3 1)"
                        "(defun cfdl-g3 () cfdl-s3)"
                        "(setf *cfdl-result* (list (cfdl-f3) (cfdl-f3)))"))
        (cfdl-run "g" '("(defun cfdl-f4 () (let* ((cfdl-s4 5)) (cfdl-g4)))"
                        "(defvar cfdl-s4 1)"
                        "(defun cfdl-g4 () cfdl-s4)"
                        "(setf *cfdl-result* (cfdl-f4))"))
        (cfdl-run "h" '("(defun cfdl-f5 (cfdl-s5) (cfdl-g5))"
                        "(defvar cfdl-s5 1)"
                        "(defun cfdl-g5 () cfdl-s5)"
                        "(setf *cfdl-result* (cfdl-f5 7))"))
        (cfdl-run "d" '("(defun cfdl-f6 () (let ((cfdl-s6 5)) (cfdl-g6)))"
                        "(declaim (special cfdl-s6))"
                        "(defun cfdl-g6 () (symbol-value 'cfdl-s6))"
                        "(setf (symbol-value 'cfdl-s6) 1)"
                        "(setf *cfdl-result* (cfdl-f6))")))
  (1 1 (1 1) 1 1 1))

(deftest-emitting-only defvar-later-in-file.special-before-is-dynamic
  (list (cfdl-run "b" '("(defvar cfdl-s7 1)"
                        "(defun cfdl-f7 () (let ((cfdl-s7 5)) (cfdl-g7)))"
                        "(defun cfdl-g7 () cfdl-s7)"
                        "(setf *cfdl-result* (cfdl-f7))"))
        (cfdl-run "p" '("(defvar cfdl-s8 1)"
                        "(defun cfdl-f8 (cfdl-s8) (cfdl-g8))"
                        "(defun cfdl-g8 () cfdl-s8)"
                        "(setf *cfdl-result* (cfdl-f8 7))"))
        (cfdl-run "r" '("(defun cfdl-f9 () (list cfdl-s9))"
                        "(defvar cfdl-s9 1)"
                        "(setf *cfdl-result* (cfdl-f9))")))
  (5 7 (1)))

(deftest-emitting-only defvar-later-in-file.unrelated-inline-still-works
  (cfdl-run "i" '("(defun cfdl-f10 (x) (+ x 1))"
                  "(defvar cfdl-s10 1)"
                  "(setf *cfdl-result* (list (cfdl-f10 1) (cfdl-f10 cfdl-s10)))"))
  (2 2))
