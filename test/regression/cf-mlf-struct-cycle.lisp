;;; Structures saved with MAKE-LOAD-FORM-SAVING-SLOTS that refer to each other (two, three, a ring
;;; mixed with shared conses, vectors and hash tables) come back from COMPILE-FILE and LOAD as the
;;; same cycle, not as copies.
(defstruct (cmsc-node (:constructor make-cmsc-node (name &optional next data)))
  name next data)
(defmethod make-load-form ((n cmsc-node) &optional env)
  (make-load-form-saving-slots n :environment env))
(defvar *cmsc-two* nil)
(defvar *cmsc-three* nil)
(defvar *cmsc-mixed* nil)
(defvar *cmsc-holder* nil)
(defvar *cmsc-plain* nil)
(defmacro cmsc-lit (name) `',(symbol-value name))
(defun %cmsc-fasl (name forms)
  (let* ((dir (regression-temp-dir))
         (src (merge-pathnames (format nil "~a.lisp" name) dir))
         (fasl (merge-pathnames (format nil "~a.fasl" name) dir)))
    (with-open-file (s src :direction :output :if-exists :supersede)
      (dolist (f forms) (prin1 f s) (terpri s)))
    (let ((*error-output* (make-broadcast-stream)))
      (compile-file src :output-file fasl))
    (load fasl) t))

(deftest-compiled-only cmsc.two-node-ring
  (let* ((a (make-cmsc-node :a)) (b (make-cmsc-node :b a)))
    (setf (cmsc-node-next a) b *cmsc-two* (list a b))
    (%cmsc-fasl "cmsc-two" '((defun cmsc-two () (cmsc-lit *cmsc-two*))))
    (let* ((l (cmsc-two)) (a2 (first l)) (b2 (second l)))
      (list (eq (cmsc-node-next a2) b2) (eq (cmsc-node-next b2) a2)
            (eq (cmsc-node-next (cmsc-node-next a2)) a2)
            (eq l (cmsc-two)))))
  (t t t t))

(deftest-compiled-only cmsc.three-node-ring
  (let* ((a (make-cmsc-node :a)) (b (make-cmsc-node :b)) (c (make-cmsc-node :c)))
    (setf (cmsc-node-next a) b (cmsc-node-next b) c (cmsc-node-next c) a
          *cmsc-three* (list a b c))
    (%cmsc-fasl "cmsc-three" '((defun cmsc-three () (cmsc-lit *cmsc-three*))))
    (destructuring-bind (a2 b2 c2) (cmsc-three)
      (list (eq (cmsc-node-next a2) b2) (eq (cmsc-node-next b2) c2) (eq (cmsc-node-next c2) a2)
            (mapcar #'cmsc-node-name (list a2 b2 c2)))))
  (t t t (:a :b :c)))

;;; The ring with shared conses, a vector, a hash table and a structure that is not on the ring but
;;; holds its members: every identity the source had is still there.
(deftest-compiled-only cmsc.ring-with-shared-parts
  (let* ((shared (list 1 2 3)) (h (make-hash-table))
         (a (make-cmsc-node :a nil shared))
         (b (make-cmsc-node :b a (vector shared a)))
         (c (make-cmsc-node :c nil (list a b))))
    (setf (cmsc-node-next a) b (gethash :k h) a (gethash :s h) shared
          *cmsc-mixed* (list a b h shared c))
    (%cmsc-fasl "cmsc-mixed" '((defun cmsc-mixed () (cmsc-lit *cmsc-mixed*))))
    (destructuring-bind (a2 b2 h2 shared2 c2) (cmsc-mixed)
      (list (eq (cmsc-node-next a2) b2) (eq (cmsc-node-next b2) a2)
            (eq (cmsc-node-data a2) shared2)
            (eq (aref (cmsc-node-data b2) 0) shared2) (eq (aref (cmsc-node-data b2) 1) a2)
            (eq (gethash :k h2) a2) (eq (gethash :s h2) shared2)
            (eq (first (cmsc-node-data c2)) a2) (eq (second (cmsc-node-data c2)) b2))))
  (t t t t t t t t t))

(deftest-compiled-only cmsc.holder-of-ring-members
  (let* ((a (make-cmsc-node :a)) (b (make-cmsc-node :b a)) (c (make-cmsc-node :c nil (list a))))
    (setf (cmsc-node-next a) b *cmsc-holder* (list a c))
    (%cmsc-fasl "cmsc-holder" '((defun cmsc-holder () (cmsc-lit *cmsc-holder*))))
    (let ((l (cmsc-holder)))
      (list (eq (first (cmsc-node-data (second l))) (first l))
            (eq (cmsc-node-next (cmsc-node-next (first l))) (first l)))))
  (t t))

;;; What already worked keeps working: a structure that refers to itself, one in a list twice, one
;;; sharing a cons with another, and structures that are not on a cycle (rebuilt from their slots).
(deftest-compiled-only cmsc.neighbours
  (let* ((self (make-cmsc-node :self)) (twice (make-cmsc-node :twice))
         (shared (list 1)) (p (make-cmsc-node :p nil shared)) (q (make-cmsc-node :q nil shared))
         (plain (make-cmsc-node :plain nil (list 1 2))))
    (setf (cmsc-node-next self) self
          *cmsc-plain* (list self (list twice twice) p q plain))
    (%cmsc-fasl "cmsc-plain" '((defun cmsc-plain () (cmsc-lit *cmsc-plain*))))
    (destructuring-bind (self2 pair p2 q2 plain2) (cmsc-plain)
      (list (eq (cmsc-node-next self2) self2) (eq (first pair) (second pair))
            (eq (cmsc-node-data p2) (cmsc-node-data q2))
            (cmsc-node-name plain2) (cmsc-node-data plain2))))
  (t t t :plain (1 2)))

;;; Size: structures in a chain (no cycle) and in one ring are saved and loaded with the work that
;;; decides how to save them growing with the number of structures, not with its square (counted,
;;; not timed: twice the structures must be less than three times the nodes visited), and a chain
;;; or ring of 8000 does not run out of stack.
(defvar *cmsc-big* nil)
(defun %cmsc-make-big (n ring)
  (let ((nodes (loop for i below n collect (make-cmsc-node i))))
    (loop for (a b) on nodes
          do (cond (b (setf (cmsc-node-next a) b))
                   (ring (setf (cmsc-node-next a) (first nodes)))))
    (first nodes)))
(defun %cmsc-save-big (n ring name)
  (setf *cmsc-big* (%cmsc-make-big n ring))
  (let ((before (dotcl::literal-walk-count)))
    (%cmsc-fasl name `((defun ,(intern (string-upcase name)) () (cmsc-lit *cmsc-big*))))
    (values (funcall (intern (string-upcase name))) (- (dotcl::literal-walk-count) before))))
(defun %cmsc-walk (head n)
  (let ((x head) (names nil))
    (dotimes (i n) (push (cmsc-node-name x) names) (setf x (cmsc-node-next x)))
    (values (nreverse names) x)))

(deftest-compiled-only cmsc.chain-and-ring-of-8000
  (let ((results nil))
    (dolist (ring '(nil t))
      (let ((head (%cmsc-save-big 8000 ring (if ring "cmsc-ring-8000" "cmsc-chain-8000"))))
        (multiple-value-bind (names end) (%cmsc-walk head 8000)
          (push (list (equal names (loop for i below 8000 collect i))
                      (if ring (eq end head) (null end)))
                results))))
    (nreverse results))
  ((t t) (t t)))

(deftest-compiled-only cmsc.save-work-is-linear
  (let (out)
    (dolist (ring '(nil t))
      (let ((v1 (nth-value 1 (%cmsc-save-big 2000 ring "cmsc-lin-a")))
            (v2 (nth-value 1 (%cmsc-save-big 4000 ring "cmsc-lin-b"))))
        (push (list (< v2 (* 3 v1)) (< v2 (* 200 4000))) out)))
    (nreverse out))
  ((t t) (t t)))

;;; What was found out about a structure is not kept from one COMPILE-FILE to the next: the same
;;; two structures first saved apart and then, after one slot is set, as a ring.
(defvar *cmsc-reuse* nil)
(deftest-compiled-only cmsc.closing-a-ring-between-files
  (let* ((a (make-cmsc-node :a)) (b (make-cmsc-node :b)) (first-ok nil))
    (setf *cmsc-reuse* (list a b))
    (%cmsc-fasl "cmsc-reuse-1" '((defun cmsc-reuse-1 () (cmsc-lit *cmsc-reuse*))))
    (let ((l (cmsc-reuse-1)))
      (setf first-ok (and (null (cmsc-node-next (first l))) (null (cmsc-node-next (second l))) t)))
    (setf (cmsc-node-next a) b (cmsc-node-next b) a)
    (%cmsc-fasl "cmsc-reuse-2" '((defun cmsc-reuse-2 () (cmsc-lit *cmsc-reuse*))))
    (let ((l (cmsc-reuse-2)))
      (list first-ok (eq (cmsc-node-next (first l)) (second l))
            (eq (cmsc-node-next (second l)) (first l)))))
  (t t t))
