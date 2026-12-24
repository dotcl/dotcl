;;; EQUAL hash tables keyed by lists: the fast paths for fixnums and conses in the key hash and in the
;;; key comparison must answer as the general ones do.

(deftest equal-hash-list-keys.fixnum-lists
  (let ((h (make-hash-table :test 'equal)))
    (dotimes (i 200) (setf (gethash (list i (mod i 7) 3) h) i))
    (list (hash-table-count h) (gethash (list 150 (mod 150 7) 3) h) (gethash (list 150 0 3) h :none)
          (gethash (list 150 3 4) h :none) (gethash '(1 2) h :none) (gethash '(1 2 3 4) h :none)))
  (200 150 :none :none :none :none))

(deftest equal-hash-list-keys.mixed-and-nested-elements
  (let ((h (make-hash-table :test 'equal)))
    (setf (gethash (list 1 "ab" #\c 2.5d0 (expt 10 30) '(x (y 2))) h) :a)
    (setf (gethash '(1 . 2) h) :dotted)
    (setf (gethash '((1 2) (3 4)) h) :nested)
    (list (gethash (list 1 (copy-seq "ab") #\c 2.5d0 (expt 10 30) (list 'x (list 'y 2))) h)
          (gethash (cons 1 2) h) (gethash '(1 2) h :none)
          (gethash (list (list 1 2) (list 3 4)) h) (gethash (list (list 1 2) (list 3 5)) h :none)
          (gethash (list 1 "ab" #\c 2.5d0 (expt 10 30) '(x (y 3))) h :none)
          (gethash (list 1 "ab" #\c 2.5f0 (expt 10 30) '(x (y 2))) h :none)))
  (:a :dotted :none :nested :none :none :none))

(deftest equal-hash-list-keys.fixnum-and-string-keys-and-equal-function
  (let ((h (make-hash-table :test 'equal)))
    (setf (gethash 5 h) :five (gethash "5" h) :string-five (gethash 5.0d0 h) :float)
    (list (gethash 5 h) (gethash (copy-seq "5") h) (gethash 5.0d0 h) (gethash 5.0f0 h :none)
          (equal '(1 2 3) (list 1 2 3)) (equal '(1 2 3) '(1 2 4)) (equal '(1 2 3) '(1 2))
          (equal '(1 2 . 3) '(1 2 . 3)) (equal '(1 2 . 3) '(1 2 . 4)) (equal 1 1) (equal 1 2)))
  (:five :string-five :float :none t nil nil t nil t nil))

(deftest equal-hash-list-keys.symbols-and-nil-tails
  (let ((h (make-hash-table :test 'equal)))
    (setf (gethash '(a b) h) 1 (gethash '(a b nil) h) 2 (gethash '(a) h) 3 (gethash nil h) 4)
    (list (gethash (list 'a 'b) h) (gethash (list 'a 'b nil) h) (gethash (list 'a) h) (gethash nil h)
          (gethash '(b a) h :none)))
  (1 2 3 4 :none))
