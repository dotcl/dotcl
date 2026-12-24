;;; STREAM has a built TYPEP test: a stream, whatever its class, is answered by one class test, not by
;;; the general TYPEP. shasht's reader declares its stream argument (type stream) and checks it for every
;;; character: 350000 general TYPEPs for one 400 KB document.

(deftest typep-stream-built-test.answers
  (let ((in (make-string-input-stream "abc")) (out (make-string-output-stream)))
    (list (typep in 'stream) (typep out 'stream) (typep *standard-output* 'stream) (typep (make-broadcast-stream) 'stream)
          (typep nil 'stream) (typep 5 'stream) (typep "s" 'stream) (typep (list 1) 'stream)
          (typep in 'input-stream) (typep in 'output-stream) (typep out 'output-stream)))
  (t t t t nil nil nil nil t nil t))

(defun tsbt-check-stream (x) (declare (type stream x)) x)
(defun tsbt-check-package (x) (declare (type package x)) x)
(declaim (notinline tsbt-check-stream tsbt-check-package))

;;; Checking a declared STREAM argument (and a PACKAGE one, for comparison) runs no general TYPEP: the
;;; count of general interpretations does not move over a thousand checks (before: one each).
(defun tsbt-general () (dotnet:static "DotCL.Runtime" "TypepGeneralCallCount"))

(deftest typep-stream-built-test.declared-argument-is-not-slow
  (let* ((in (make-string-input-stream "abc")))
    (dotimes (i 10) (tsbt-check-stream in) (tsbt-check-package *package*))
    (let ((g0 (tsbt-general)))
      (dotimes (i 1000) (tsbt-check-stream in))
      (let ((g1 (tsbt-general)))
        (dotimes (i 1000) (tsbt-check-package *package*))
        (list (- g1 g0) (- (tsbt-general) g1)))))
  (0 0))
