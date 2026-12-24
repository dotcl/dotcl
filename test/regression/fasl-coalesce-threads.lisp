;;; regression: skip-under-interp
;;; The first run of each quoted list literal of a fasl coalesces it with the equal ones of the
;;; file through one table of the file. Several threads running different literals of one
;;; loaded file for the first time at the same time must not corrupt that table.

(require "dotcl-thread")

(deftest-compiled-only fasl-coalesce-threads.first-runs-at-once
  (let* ((n 4000) (nthreads 4)
         (tmp (format nil "~a/dotcl-coalesce-thr-~a" (regression-temp-dir) (get-internal-real-time)))
         (src (format nil "~a/src.lisp" tmp)))
    (ensure-directories-exist (concatenate 'string tmp "/"))
    (with-open-file (s src :direction :output :if-exists :supersede)
      (format s "(defpackage #:coalesce-thr (:use :cl))~%(in-package #:coalesce-thr)~%")
      (dotimes (i n)
        (format s "(defun f~d () '(~d (~d ~d) \"s~d\" #\\c ~d))~%" i i (mod i 7) (mod i 13) (mod i 11) i)))
    (compile-file src)
    (load (concatenate 'string (subseq src 0 (- (length src) 5)) ".fasl"))
    (let* ((go nil)
           (threads
             (loop for k below nthreads
                   collect (let ((k k))
                             (dotcl-thread:make-thread
                              (lambda ()
                                (loop until go do (dotcl-thread:thread-yield))
                                (let ((errors 0) (bad 0))
                                  (loop for i from k below n by nthreads
                                        do (handler-case
                                               (let ((v (funcall (find-symbol (format nil "F~d" i) "COALESCE-THR"))))
                                                 (unless (and (eql (first v) i) (equal (second v) (list (mod i 7) (mod i 13))))
                                                   (incf bad)))
                                             (error () (incf errors))))
                                  (list errors bad))))))))
      (setf go t)
      (let ((results (mapcar #'dotcl-thread:thread-join threads)))
        (list (reduce #'+ results :key #'first) (reduce #'+ results :key #'second)))))
  (0 0))
