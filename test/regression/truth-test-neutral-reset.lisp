;;; A test whose code only reads (an element of an array, a special variable, a local) cannot publish values to the
;;; multiple-values channel, so its truth test is the reference comparison and no reset follows it. These tests pin
;;; that nothing observable changed: the values of the branches, the channel after a test, and a test that does call.

(setf dotcl:*save-sil* t)

(defvar *tt-special* 5)
(defvar *tt-nil* nil)

(defun %tt-if-aref (v) (if (aref v 0) (values 1 2) (values 3 4 5)))
(defun %tt-if-special () (if *tt-special* (values 1 2) 3))
(defun %tt-when-nil () (when *tt-nil* 1))
(defun %tt-and (v) (and (aref v 0) (aref v 1) (values 7 8)))
(defun %tt-or (v) (or (aref v 0) (aref v 1) (values 9 10)))
(defun %tt-cond (v) (cond ((aref v 0) (values :a :b)) ((aref v 1) :c) (t (values))))
(defun %tt-after-call (v)
  ;; a call publishes values before the test; the test must not see or leave them
  (progn (floor 7 2) (if (aref v 0) :yes :no)))
(defun %tt-test-calls (v)
  ;; a test that calls: its extra values must not leak into the branch
  (if (floor (svref v 0) 2) (values :t1 :t2) :f))
(defun %tt-loop (v)
  (let ((c 0)) (dotimes (i (length v) c) (when (aref v i) (incf c)))))
(defun %tt-2d (m)
  (let ((c 0)) (dotimes (i 2 c) (dotimes (j 2) (when (aref m i j) (incf c))))))
(defun %tt-not (v) (if (not (aref v 0)) :was-nil :was-true))

(deftest truth-test-neutral-reset.branch-values
  (list (multiple-value-list (%tt-if-aref (vector t)))
        (multiple-value-list (%tt-if-aref (vector nil)))
        (multiple-value-list (%tt-if-special))
        (multiple-value-list (%tt-when-nil))
        (multiple-value-list (%tt-and (vector 1 2)))
        (multiple-value-list (%tt-and (vector 1 nil)))
        (multiple-value-list (%tt-or (vector nil nil)))
        (multiple-value-list (%tt-or (vector nil 4)))
        (multiple-value-list (%tt-cond (vector 1 nil)))
        (multiple-value-list (%tt-cond (vector nil 1)))
        (multiple-value-list (%tt-cond (vector nil nil))))
  ((1 2) (3 4 5) (1 2) (nil) (7 8) (nil) (9 10) (4) (:a :b) (:c) nil))

(deftest truth-test-neutral-reset.channel-clean
  (list (multiple-value-list (%tt-after-call (vector t)))
        (multiple-value-list (%tt-after-call (vector nil)))
        (multiple-value-list (%tt-test-calls (vector 9)))
        (multiple-value-list (%tt-not (vector nil)))
        (multiple-value-list (%tt-not (vector 1))))
  ((:yes) (:no) (:t1 :t2) (:was-nil) (:was-true)))

(deftest truth-test-neutral-reset.loops
  (list (%tt-loop (vector 1 nil 3 nil 5))
        (%tt-2d (make-array '(2 2) :initial-contents '((1 nil) (nil 2)))))
  (3 2))

;; Values published by a statement before the form are gone by the time a following multiple-value form reads.
(defun %tt-mv-bind (v)
  (multiple-value-bind (a b) (progn (values 10 20) (if (aref v 0) (values 1 2) (values 3 4))) (list a b)))
(deftest truth-test-neutral-reset.mv-bind
  (list (%tt-mv-bind (vector t)) (%tt-mv-bind (vector nil)))
  ((1 2) (3 4)))

(defun %tt-simple (v) (if (aref v 0) :a :b))
(defun %tt-simple-call (v) (if (floor (svref v 0) 2) :a :b))

(deftest-emitting-only truth-test-neutral-reset.sil
  (list (and (search "MultipleValues.Reset" (%flat-text (dotcl:function-sil #'%tt-simple))) t)
        (and (search "MultipleValues.Reset" (%flat-text (dotcl:function-sil #'%tt-simple-call))) t))
  (nil t))
