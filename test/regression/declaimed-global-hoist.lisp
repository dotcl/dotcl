;;; A function that only does arithmetic and element access reads the declaimed numeric globals it uses
;;; once, on entry. A function that may be waiting for another thread to set a global number reads the
;;; number at every use. A function that calls anything, or assigns or binds the variable, reads it where it is
;;; used, as before. The answers are those of reading the variable at each use.

(setf dotcl:*save-sil* t)

(deftype dgh-vec () '(simple-array double-float (6)))
(declaim (type dgh-vec *dgh-a* *dgh-b*) (type (simple-array (unsigned-byte 8) (*)) *dgh-bytes*)
         (type (simple-array double-float (* *)) *dgh-m*) (type double-float *dgh-scale*) (type fixnum *dgh-count*))
(defvar *dgh-a* (make-array 6 :element-type 'double-float :initial-contents '(1d0 2d0 3d0 4d0 5d0 6d0)))
(defvar *dgh-b* (make-array 6 :element-type 'double-float :initial-element 0.5d0))
(defvar *dgh-bytes* (make-array 8 :element-type '(unsigned-byte 8) :initial-contents '(1 2 3 4 5 6 7 255)))
(defvar *dgh-m* (make-array '(2 3) :element-type 'double-float :initial-contents '((1d0 2d0 3d0) (4d0 5d0 6d0))))
(defvar *dgh-scale* 2d0)
(defvar *dgh-count* 10)

(defun dgh-dot () (let ((s 0d0)) (declare (type double-float s)) (dotimes (i 6) (incf s (* (aref *dgh-a* i) (aref *dgh-b* i)))) s))
(defun dgh-scale () (dotimes (i 6) (setf (aref *dgh-a* i) (* *dgh-scale* (aref *dgh-a* i)))) (aref *dgh-a* 5))
(defun dgh-bytes () (let ((s 0)) (declare (type fixnum s)) (dotimes (i 8) (incf s (aref *dgh-bytes* i))) s))
(defun dgh-matrix () (let ((s 0d0)) (declare (type double-float s)) (dotimes (i 2) (dotimes (j 3) (incf s (aref *dgh-m* i j)))) s))
(defun dgh-count-plus (n) (declare (type fixnum n)) (+ n *dgh-count*))

;; calls another function, assigns, binds
(defun dgh-swap-in-the-middle ()
  (let ((first (aref *dgh-a* 0)))
    (setf *dgh-a* (make-array 6 :element-type 'double-float :initial-element 100d0))
    (+ first (aref *dgh-a* 0))))
(defun dgh-replace-a () (setf *dgh-a* (make-array 6 :element-type 'double-float :initial-element 7d0)) nil)
(defun dgh-calls-then-reads () (let ((x (aref *dgh-a* 0))) (dgh-replace-a) (+ x (aref *dgh-a* 0))))
(defun dgh-binds () (let ((*dgh-a* (make-array 6 :element-type 'double-float :initial-element 9d0))) (dgh-dot)))
(defun dgh-incf-count () (incf *dgh-count*) (dgh-count-plus 0))

(defun %dgh-count (needle fn)
  (let ((s (%flat-text (dotcl:function-sil fn))) (n 0) (p 0))
    (loop (let ((q (search needle s :start2 p))) (if q (setf n (1+ n) p (1+ q)) (return n))))))

(defun %dgh-reset ()
  (setf *dgh-a* (make-array 6 :element-type 'double-float :initial-contents '(1d0 2d0 3d0 4d0 5d0 6d0))
        *dgh-scale* 2d0 *dgh-count* 10))

(deftest declaimed-global-hoist.answers
  (progn (%dgh-reset)
         (list (dgh-dot) (dgh-scale) (progn (dgh-scale) (aref *dgh-a* 0)) (dgh-bytes) (dgh-matrix) (dgh-count-plus 5)))
  (10.5d0 12d0 4d0 283 21d0 15))

(deftest declaimed-global-hoist.rebinding-and-assignment
  (let ((saved (progn (%dgh-reset) *dgh-a*)))
    (unwind-protect
         (progn
           (%dgh-reset)
           (setf *dgh-a* (make-array 6 :element-type 'double-float :initial-element 1d0))
           (list (dgh-swap-in-the-middle)
                 (progn (setf *dgh-a* (make-array 6 :element-type 'double-float :initial-element 1d0)) (dgh-calls-then-reads))
                 (progn (setf *dgh-a* saved) (dgh-binds))
                 (dgh-dot)
                 (let ((*dgh-a* (make-array 6 :element-type 'double-float :initial-element 3d0))) (dgh-dot))
                 (dgh-incf-count) (dgh-incf-count)))
      (setf *dgh-a* saved *dgh-count* 10)))
  (101d0 8d0 27d0 10.5d0 9d0 11 12))

(defun dgh-noop () nil)
(defun dgh-dot-ref () (dgh-noop) (let ((s 0d0)) (declare (type double-float s)) (dotimes (i 6) (incf s (* (aref *dgh-a* i) (aref *dgh-b* i)))) s))
(defun dgh-same-double (a b) (or (eql a b) (and (/= a a) (/= b b))))

(deftest declaimed-global-hoist.special-values
  (let ((saved-a *dgh-a*) (saved-s *dgh-scale*)
        (inf (dotnet:static "System.Double" "PositiveInfinity")) (nan (dotnet:static "System.Double" "NaN")))
    (unwind-protect
         (loop for contents in (list (list 1d0 -0d0 nan 4d0 5d0 6d0) (list inf 1d0 2d0 3d0 4d0 5d0) (list -0d0 -0d0 -0d0 -0d0 -0d0 -0d0)
                                     (list (- inf) 0d0 1d0 1d0 1d0 1d0))
               always (progn (setf *dgh-a* (make-array 6 :element-type (quote double-float) :initial-contents contents))
                             (and (dgh-same-double (dgh-dot) (dgh-dot-ref))
                                  (let ((r (dgh-dot-ref))) (or (/= r r) (eql (float-sign r) (float-sign (dgh-dot))))))))
      (setf *dgh-a* saved-a *dgh-scale* saved-s)))
  t)

(deftest declaimed-global-hoist.type-error-on-wrong-value
  (flet ((err (thunk) (handler-case (progn (funcall thunk) :no-error) (type-error () :type-error))))
    (let ((saved (progn (%dgh-reset) *dgh-a*)))
      (unwind-protect
          (list (err (lambda () (setf *dgh-a* (make-array 3 :element-type 'double-float))))
                (err (lambda () (setf *dgh-a* "not an array")))
                (progn (setf *dgh-a* saved) (dgh-dot)))
        (setf *dgh-a* saved))))
  (:type-error :type-error 10.5d0))

(deftest declaimed-global-hoist.threads
  (let ((saved *dgh-a*) (result nil))
    (unwind-protect
         (progn
           (setf *dgh-a* (make-array 6 :element-type 'double-float :initial-element 2d0))
           (let ((th (dotcl:make-thread (lambda () (setf result (list (dgh-dot) (dgh-bytes)))))))
             (dotcl-internal::%thread-join th))
           (setf *dgh-a* (make-array 6 :element-type 'double-float :initial-element 4d0))
           (let ((th (dotcl:make-thread (lambda () (push (dgh-dot) result)))))
             (dotcl-internal::%thread-join th))
           result)
      (setf *dgh-a* saved)))
  (12d0 6d0 283))

;; The variable is unbound when the functions are compiled and set later: no read on entry.
(declaim (type (simple-array double-float (*)) *dgh-late*))
(defun dgh-late-read (x) (when x (aref *dgh-late* 0)))
(defun dgh-late-sum () (let ((s 0d0)) (declare (type double-float s)) (dotimes (i 3) (incf s (aref *dgh-late* i))) s))
(defvar *dgh-late* (make-array 3 :element-type 'double-float :initial-contents '(1d0 2d0 3d0)))

(deftest declaimed-global-hoist.unbound-at-compile-time
  (list (dgh-late-read nil) (dgh-late-read t) (dgh-late-sum))
  (nil 1d0 6d0))

(defun %dgh-gets (fn) (%dgh-count "DynamicBindings.Get" fn))

(deftest-compiled-only declaimed-global-hoist.read-once
  (list (%dgh-gets #'dgh-dot) (%dgh-gets #'dgh-scale) (%dgh-gets #'dgh-bytes) (%dgh-gets #'dgh-matrix) (%dgh-gets #'dgh-count-plus)
        ;; assignment, binding and a call keep the read where the variable is used
        (> (%dgh-count "SetChecked" #'dgh-swap-in-the-middle) 0)
        (> (%dgh-gets #'dgh-calls-then-reads) 1)
        ;; the elements are read from the buffers fetched on entry
        (> (%dgh-count "Backing" #'dgh-dot) 0) (> (%dgh-count "Backing" #'dgh-matrix) 0))
  (2 2 1 1 1 t t t t))

;; A loop that waits for another thread to change a declaimed number ends when it does.
(declaim (type fixnum *dgh-flag*) (type double-float *dgh-level*))
(defvar *dgh-flag* 0)
(defvar *dgh-level* 0d0)
(defun dgh-wait-flag () (loop while (= *dgh-flag* 0)))
(defun dgh-wait-level () (tagbody again (if (< *dgh-level* 1d0) (go again))))
(defun dgh-wait-recursive () (if (= *dgh-flag* 1) (dgh-wait-recursive) nil))
(defmacro dgh-until (test) `(loop until ,test))
(defun dgh-wait-macro () (dgh-until (= *dgh-flag* 3)))

(defun %dgh-wait (fn set)
  (let* ((done nil)
         (th (dotcl:make-thread (lambda () (funcall fn) (setf done t)))))
    (sleep 0.05)
    (funcall set)
    (loop repeat 500 until done do (sleep 0.01))
    (if done (dotcl-internal::%thread-join th) (dotcl:destroy-thread th))
    done))

(deftest declaimed-global-hoist.waiting-for-another-thread
  (list (%dgh-wait #'dgh-wait-flag (lambda () (setf *dgh-flag* 1)))
        (%dgh-wait #'dgh-wait-level (lambda () (setf *dgh-level* 1d0)))
        (%dgh-wait #'dgh-wait-recursive (lambda () (setf *dgh-flag* 2)))
        (%dgh-wait #'dgh-wait-macro (lambda () (setf *dgh-flag* 3))))
  (t t t t))

(setf dotcl:*save-sil* nil)
