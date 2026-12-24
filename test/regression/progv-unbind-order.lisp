;;; PROGV unbinds its symbols last bound, first unbound: each POP takes the top entry of the binding
;;; stack. In source order every POP but the last took an entry from below the top, shifted the entries
;;; above it and rebuilt the stack index, so a PROGV of N symbols cost N squared (cl-json's decoders bind
;;; about thirty variables with one).

(defvar *pgv-a* :a0) (defvar *pgv-b* :b0) (defvar *pgv-c* :c0)

(deftest progv-unbind-order.values-restored
  (let ((inside nil))
    (progv '(*pgv-a* *pgv-b* *pgv-c*) '(1 2 3) (setq inside (list *pgv-a* *pgv-b* *pgv-c*)))
    (list inside *pgv-a* *pgv-b* *pgv-c*))
  ((1 2 3) :a0 :b0 :c0))

(deftest progv-unbind-order.duplicate-symbol-and-fewer-values
  (let ((r nil))
    (progv '(*pgv-a* *pgv-b* *pgv-a*) '(1 2 3)
      (setq r (list *pgv-a* *pgv-b*)))
    (let ((s nil))
      (progv '(*pgv-a* *pgv-b*) '(9)
        (setq s (list *pgv-a* (boundp '*pgv-b*))))
      (list r s *pgv-a* *pgv-b*)))
  ((3 2) (9 nil) :a0 :b0))

(deftest progv-unbind-order.nested-and-non-local-exit
  (list (block out
          (progv '(*pgv-a*) '(1)
            (progv '(*pgv-a* *pgv-b*) '(2 3)
              (return-from out (list *pgv-a* *pgv-b*)))))
        *pgv-a* *pgv-b*
        (catch 'x (progv '(*pgv-b* *pgv-c*) '(5 6) (throw 'x (list *pgv-b* *pgv-c*))))
        *pgv-b* *pgv-c*)
  ((2 3) :a0 :b0 (5 6) :b0 :c0))

(dotimes (i 150) (let ((s (intern (format nil "PGV-S~D" i)))) (proclaim `(special ,s)) (setf (symbol-value s) 0)))
(defparameter *pgv-many* (loop for i below 150 collect (intern (format nil "PGV-S~D" i))))
(defparameter *pgv-many-vals* (make-list 150 :initial-element 1))
(defparameter *pgv-few* (subseq *pgv-many* 0 6))
(defparameter *pgv-few-vals* (make-list 6 :initial-element 1))

(defun pgv-best (n fn)
  (let ((best nil))
    (dotimes (r 5 best)
      (let ((t0 (dotnet:static "System.Diagnostics.Stopwatch" "GetTimestamp")))
        (dotimes (i n) (funcall fn))
        (let ((dt (- (dotnet:static "System.Diagnostics.Stopwatch" "GetTimestamp") t0)))
          (when (or (null best) (< dt best)) (setq best dt)))))))

;;; One PROGV of 150 symbols costs about what twenty-five PROGVs of 6 do (linear; a quadratic unbind makes it
;;; about twenty-five times as much, so the threshold is far from both and a noisy run does not flip it).
(deftest progv-unbind-order.linear-in-the-symbols
  (let ((many (pgv-best 500 (lambda () (progv *pgv-many* *pgv-many-vals* (symbol-value 'pgv-s0)))))
        (few (pgv-best 500 (lambda () (dotimes (k 25) (progv *pgv-few* *pgv-few-vals* (symbol-value 'pgv-s0)))))))
    (< many (* 5 few)))
  t)
