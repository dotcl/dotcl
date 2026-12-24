;;; COPY-TREE and COPY-ALIST are native functions, and COPY-SEQ / COPY-TREE / COPY-ALIST are called directly
;;; (Runtime.CopySeq / CopyTree / CopyAlist), as COPY-LIST is, not through a global function lookup. The answers,
;;; the sharing of atoms, the dotted tails, the errors and a local function of the same name are as before.

(deftest copy-sequence-direct.copy-tree
  (let* ((leaf (list 9)) (tree (list 1 (list 2 3 leaf) (list (list 4)) 5 "s"))
         (c (copy-tree tree)))
    (list (equal c tree) (eq c tree) (eq (second c) (second tree)) (eq (third (second c)) leaf)
          (eq (first (second c)) (first (second tree)))
          (eq (fifth c) (fifth tree))
          (copy-tree nil) (copy-tree 5) (copy-tree "x") (copy-tree '(1 . 2)) (copy-tree '((1 . 2) . (3 . 4)))
          (copy-tree '(1 (2 . 3) . 4))))
  (t nil nil nil t t nil 5 "x" (1 . 2) ((1 . 2) 3 . 4) (1 (2 . 3) . 4)))

(deftest copy-sequence-direct.copy-tree-shapes
  (let ((deep (let ((x nil)) (dotimes (i 5000 x) (setq x (list x)))))
        (long (loop for i below 100000 collect i)))
    (list (equal (copy-tree deep) deep) (equal (copy-tree long) long) (length (copy-tree long))))
  (t t 100000))

(deftest copy-sequence-direct.copy-alist
  (let* ((a (cons 1 2)) (al (list a nil (cons :k (list 1 2)) 'sym))
         (c (copy-alist al)))
    (list (equal c al) (eq c al) (eq (first c) a) (equal (first c) a) (eq (second c) nil)
          (eq (cdr (third c)) (cdr (third al))) (eq (fourth c) 'sym)
          (copy-alist nil) (copy-alist '((1 . 2)))))
  (t nil nil t t t t nil ((1 . 2))))

(deftest copy-sequence-direct.errors
  (flet ((err (thunk) (handler-case (progn (funcall thunk) :no-error) (error () :error))))
    (list (err (lambda () (copy-alist 'a)))
          (err (lambda () (copy-alist '((1 . 2) . 3))))
          (err (lambda () (copy-seq 5)))
          (err (lambda () (copy-seq 'sym)))
          (err (lambda () (copy-tree)))))
  (:error :error :error :error :error))

(deftest copy-sequence-direct.copy-seq-values
  (let ((v (vector 1 2 3)) (s "abc") (l (list 1 2 3))
        (b (make-array 3 :element-type '(unsigned-byte 8) :initial-element 7))
        (adj (make-array 3 :adjustable t :fill-pointer 2 :initial-contents '(a b c))))
    (let ((cv (copy-seq v)) (cs (copy-seq s)) (cl (copy-seq l)) (cb (copy-seq b)) (cadj (copy-seq adj)))
      (equalp (list (equalp cv v) (eq cv v) (equal cs s) (eq cs s) (equal cl l) (eq cl l)
                    (equalp cb b) (array-element-type cb) (length cadj) (copy-seq nil) (copy-seq #()) (copy-seq ""))
              '(t nil t nil t nil t (unsigned-byte 8) 2 nil #() ""))))
  t)

(deftest copy-sequence-direct.local-functions-of-the-same-name-win
  (list (flet ((copy-seq (x) (list :mine x))) (copy-seq 1))
        (flet ((copy-tree (x) (list :mine x))) (copy-tree 1))
        (flet ((copy-alist (x) (list :mine x))) (copy-alist 1))
        (labels ((copy-seq (x) (if (consp x) (cons 1 (copy-seq (cdr x))) nil))) (copy-seq '(a b))))
  ((:mine 1) (:mine 1) (:mine 1) (1 1)))

(defun cpd-sil-of (name)
  (let ((dotcl:*save-sil* t))
    (eval `(defun ,name (x) (list (copy-seq x) (copy-tree x) (copy-alist x))))
    (with-output-to-string (*standard-output*) (disassemble name))))

(deftest copy-sequence-direct.sil-calls-the-runtime-directly
  (let ((s (cpd-sil-of 'cpd-sil-probe)))
    ;; An interpreting or emit-free run keeps no SIL to read: nothing to look at there.
    (if (null (search "; disassembly for" s))
        (list t t t t)
        (list (and (search "Runtime.CopySeq" s) t) (and (search "Runtime.CopyTree" s) t)
              (and (search "Runtime.CopyAlist" s) t) (null (search "GetFunctionBySymbol" s)))))
  (t t t t))

(deftest copy-sequence-direct.dotted-alist-error-names-the-tail
  ;; the datum of the TYPE-ERROR is the offending tail, which is no list; the whole alist is one
  (let ((c (handler-case (copy-alist '((a . b) . c)) (type-error (e) e))))
    (list (type-error-datum c) (type-error-expected-type c)))
  (c list))
