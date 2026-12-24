;;; FIND-SYMBOL reads a package's external and internal tables without its lock, external first. EXPORT, UNEXPORT and
;;; SHADOWING-IMPORT moved a symbol by removing it from one table and then adding it to the other (or removed both and then
;;; added), so for a moment the symbol was in neither: another thread's FIND-SYMBOL answered "not accessible" for a
;;; symbol the package has had all along (about 1000 of 1.4 million calls with eight threads). The new entry now goes in
;;; before the old one goes out. The count of calls that missed a symbol must be 0.

(require "dotcl-thread")

(defvar *pea-pkg* (or (find-package "PEA-P") (make-package "PEA-P" :use nil)))
(defvar *pea-names* (loop for i below 40 collect (format nil "S~D" i)))
(dolist (n *pea-names*) (intern n *pea-pkg*))

(defun pea-missing (mode rounds)
  (let* ((stop nil)
         (workers
           (loop for i below 8
                 collect (let ((i i))
                           (dotcl-thread:make-thread
                            (lambda ()
                              (let ((n 0) (missing 0) (wrong 0))
                                (loop until stop
                                      do (dolist (nm *pea-names*)
                                           (multiple-value-bind (s st) (find-symbol nm *pea-pkg*)
                                             (incf n)
                                             (cond ((null st) (incf missing))
                                                   ((not (and (symbolp s) (string= (symbol-name s) nm))) (incf wrong))))))
                                (list n missing wrong i))))))))
    (sleep 0.05)
    (dotimes (k rounds)
      (dolist (nm *pea-names*)
        (let ((s (find-symbol nm *pea-pkg*)))
          (ecase mode
            (:export-unexport (export s *pea-pkg*) (unexport s *pea-pkg*))
            (:shadowing-import (shadowing-import s *pea-pkg*))))))
    (setf stop t)
    (let ((rs (mapcar #'dotcl-thread:thread-join workers)))
      (list (reduce #'+ rs :key #'second) (reduce #'+ rs :key #'third) (every (lambda (r) (> (first r) 0)) rs)))))

(deftest-emitting-only package-export-atomic.export-and-unexport-never-hide-the-symbol
  (pea-missing :export-unexport 150)
  (0 0 t))

(deftest-emitting-only package-export-atomic.shadowing-import-never-hides-the-symbol
  (pea-missing :shadowing-import 150)
  (0 0 t))

(deftest package-export-atomic.statuses-are-as-before
  (let* ((p (make-package "PEA-Q" :use nil)) (a (intern "A" p)) (b (intern "B" p)) (log '()))
    (flet ((st (s) (nth-value 1 (find-symbol (symbol-name s) p))))
      (push (st a) log)
      (export a p) (push (st a) log)
      (export a p) (push (st a) log)
      (unexport a p) (push (st a) log)
      (unexport a p) (push (st a) log)
      (let ((other (make-symbol "A")))
        (shadowing-import other p)
        (push (list (st other) (eq (find-symbol "A" p) other) (symbol-package a)) log))
      (export b p)
      (shadowing-import b p)
      (push (st b) log))
    (nreverse log))
  (:internal :external :external :internal :internal (:internal t nil) :external))
