;;; DOTCL:GC accepts the SBCL-style keywords :FULL and :GEN. (GC) still runs a
;;; full collection with the pending finalizers; :FULL T does the same, :FULL
;;; NIL and :GEN N collect only up to the requested generation. An unknown
;;; keyword is still a program error.

;;; The targets are only referenced by the weak pointers once this returns. Many of them, because a register or
;;; a temporary of a frame that is still running can keep the last one or two alive.
(defun %gckw-make-weak-pointers (n)
  (let ((r '()))
    (dotimes (i n r)
      (push (dotcl:make-weak-pointer (list :gckw-unreferenced i)) r))))

(deftest gc-keyword-args.no-args
  (dotcl:gc)
  nil)

(deftest gc-keyword-args.full-t
  (dotcl:gc :full t)
  nil)

(deftest gc-keyword-args.full-nil
  (dotcl:gc :full nil)
  nil)

(deftest gc-keyword-args.gen-minimum
  (dotcl:gc :gen 0)
  nil)

(deftest gc-keyword-args.gen-maximum
  (dotcl:gc :gen 2)
  nil)

(deftest gc-keyword-args.full-clears-weak-pointer
  (let ((wps (%gckw-make-weak-pointers 32)))
    (dotcl:gc :full t)
    (<= 16 (count nil wps :key #'dotcl:weak-pointer-value)))
  t)

(deftest gc-keyword-args.unknown-keyword
  (signals-error (dotcl:gc :bogus 1) error)
  t)

(deftest gc-keyword-args.odd-keywords
  (signals-error (dotcl:gc :full) error)
  t)
