;;; EQ / EQL / EQUAL tables keyed by symbols hash them by a number kept in the symbol (made when the symbol is made), not by the
;;; runtime's identity hash read from the object header on every lookup. Same answers: identity of symbols (interned,
;;; uninterned, gensym, keyword, NIL and T), growth, removal, MAPHASH, REHASH, copies, weak tables.

(defun %sk-fill (test n)
  (let ((h (make-hash-table :test test)) (syms (loop for i below n collect (intern (format nil "SK~D" i) :cl-user))))
    (loop for s in syms for i from 0 do (setf (gethash s h) i))
    (values h syms)))

(deftest symbol-key-hash.eq-eql-equal
  (mapcar (lambda (test)
            (multiple-value-bind (h syms) (%sk-fill test 3000)
              (list (hash-table-count h)
                    (every (lambda (s) (= (gethash s h) (position s syms))) syms)
                    (gethash (make-symbol "SK1") h)
                    (gethash (intern "NOT-THERE" :cl-user) h)
                    (progn (dolist (s (subseq syms 0 1500)) (remhash s h)) (hash-table-count h))
                    (gethash (nth 1500 syms) h)
                    (let ((n 0)) (maphash (lambda (k v) (declare (ignore v)) (when (symbolp k) (incf n))) h) n))))
          '(eq eql equal equalp))
  ((3000 t nil nil 1500 1500 1500) (3000 t nil nil 1500 1500 1500) (3000 t nil nil 1500 1500 1500) (3000 t nil nil 1500 1500 1500)))

(deftest symbol-key-hash.special-symbols
  (let ((h (make-hash-table :test 'eq)) (g (gensym)) (u (make-symbol "U")))
    (setf (gethash nil h) 'nil-v (gethash t h) 't-v (gethash :kw h) 'kw-v (gethash g h) 'g-v (gethash u h) 'u-v)
    (list (gethash nil h) (gethash t h) (gethash :kw h) (gethash g h) (gethash u h) (gethash (make-symbol "U") h) (hash-table-count h)))
  (nil-v t-v kw-v g-v u-v nil 5))

(deftest symbol-key-hash.copy-and-rehash
  (let ((h (make-hash-table :test 'eq :size 4)))
    (dotimes (i 200) (setf (gethash (intern (format nil "CR~D" i) :cl-user) h) i))
    (let ((c (make-hash-table :test 'eq)))
      (maphash (lambda (k v) (setf (gethash k c) v)) h)
      (list (hash-table-count c) (gethash (intern "CR77" :cl-user) c) (gethash (intern "CR199" :cl-user) h))))
  (200 77 199))

(deftest symbol-key-hash.weak-and-synchronized
  (let ((w (make-hash-table :test 'eq :weakness :key)) (s (make-hash-table :test 'eq :synchronized t)))
    (setf (gethash 'a w) 1 (gethash 'a s) 2)
    (list (gethash 'a w) (gethash 'a s) (gethash 'b w)))
  (1 2 nil))
