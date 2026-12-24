;;; UNION / INTERSECTION / SET-DIFFERENCE / SUBSETP over a long second list index it in a hash set sized once
;;; (no hash table, no fixnum side index, no growth). The allocation bounds are per element of a 1000-element
;;; pair of lists; the rest compare every operation with a plain MEMBER walk (same members, same order) over the
;;; sizes around the index threshold, the tests and the keys.

(defun soi-bytes () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(defun soi-per-element (fn n)
  (funcall fn)
  (let ((best nil))
    (dotimes (run 5)
      (let ((b0 (soi-bytes)))
        (dotimes (i 20) (funcall fn))
        (let ((d (- (soi-bytes) b0)))
          (when (or (null best) (< d best)) (setq best d)))))
    (/ best 20.0 n)))

(defvar *soi-a* (loop for i below 1000 collect i))
(defvar *soi-b* (loop for i from 500 below 1500 collect i))
(defvar *soi-sa* (loop for i below 1000 collect (format nil "s~D" i)))
(defvar *soi-sb* (loop for i from 500 below 1500 collect (format nil "s~D" i)))

(deftest-compiled-only set-operations-index.allocation-per-element
  ;; the result conses and the copy of the second list are most of it (about 64 B an element for UNION, 32 for
  ;; INTERSECTION); before, a hash table with its dictionary and entries added about 130 B
  (list (< (soi-per-element (lambda () (union *soi-a* *soi-b*)) 1000) 110)
        (< (soi-per-element (lambda () (intersection *soi-a* *soi-b*)) 1000) 70)
        (< (soi-per-element (lambda () (set-difference *soi-a* *soi-b*)) 1000) 70)
        (< (soi-per-element (lambda () (union *soi-sa* *soi-sb* :test #'equal)) 1000) 110)
        (< (soi-per-element (lambda () (intersection *soi-sa* *soi-sb* :test #'equal)) 1000) 70))
  (t t t t t))

(defun soi-ref-union (l1 l2 test key)
  (let ((result (copy-list l2)))
    (dolist (x l1 result)
      (unless (member (funcall key x) l2 :key key :test test) (push x result)))))

(defun soi-ref-intersection (l1 l2 test key)
  (let ((result nil))
    (dolist (x l1 (nreverse result))
      (when (member (funcall key x) l2 :key key :test test) (push x result)))))

(defun soi-ref-difference (l1 l2 test key)
  (let ((result nil))
    (dolist (x l1 (nreverse result))
      (unless (member (funcall key x) l2 :key key :test test) (push x result)))))

(defun soi-lists (n kind)
  "Two lists of N elements overlapping by half, with duplicates, of the given KIND."
  (flet ((mk (i)
           (ecase kind
             (:fixnum (mod i (max 1 (floor (* 3 n) 4))))
             (:string (format nil "s~D" (mod i (max 1 (floor (* 3 n) 4)))))
             (:mixed-case (if (evenp i) (format nil "S~D" (mod i 7)) (format nil "s~D" (mod i 7))))
             (:cons (cons (mod i (max 1 (floor (* 3 n) 4))) i))
             (:vector (vector (mod i 5) (mod i 3))))))
    (list (loop for i below n collect (mk i))
          (loop for i from (floor n 2) below (+ n (floor n 2)) collect (mk i)))))

(defun soi-case (n kind test key)
  (destructuring-bind (l1 l2) (soi-lists n kind)
    (let ((test-fn (if (symbolp test) (symbol-function test) test)))
      (list (equal (union l1 l2 :test test :key key) (soi-ref-union l1 l2 test-fn key))
            (equal (intersection l1 l2 :test test :key key) (soi-ref-intersection l1 l2 test-fn key))
            (equal (set-difference l1 l2 :test test :key key) (soi-ref-difference l1 l2 test-fn key))
            (eq (and (subsetp l1 l2 :test test :key key) t)
                (and (every (lambda (x) (member (funcall key x) l2 :key key :test test-fn)) l1) t))))))

(deftest set-operations-index.same-as-a-member-walk
  (let ((bad nil))
    (dolist (n '(0 1 10 16 17 18 40 300))
      (dolist (spec (list (list :fixnum 'eql #'identity) (list :fixnum 'eql #'1+)
                          (list :string 'equal #'identity) (list :string 'equalp #'identity)
                          (list :mixed-case 'equalp #'identity) (list :mixed-case 'equal #'identity)
                          (list :cons 'eql #'car) (list :cons 'equal #'car) (list :cons 'eql #'cdr)
                          (list :vector 'equalp #'identity)
                          (list :fixnum (lambda (a b) (eql a b)) #'identity)
                          (list :string (lambda (a b) (string= a b)) #'identity)))
        (let ((r (soi-case n (first spec) (second spec) (third spec))))
          (unless (equal r '(t t t t)) (push (list n (first spec) (second spec) r) bad)))))
    bad)
  nil)

(deftest set-operations-index.defaults-duplicates-and-edges
  (list (union '() '()) (union '(1 2) '()) (union '() '(1 2)) (intersection '() '(1)) (intersection '(1) '())
        (union '(1 1 2 2) '(2 3 3)) (intersection '(1 1 2 2 3) '(2 2 3 3))
        (let ((a (loop for i below 50 collect (mod i 10))) (b (loop for i from 5 below 60 collect (mod i 12))))
          (list (union a b) (intersection a b)))
        (union '(1.0d0 2) '(1 2.0d0)) (union '(1.0d0 2) '(1 2.0d0) :test #'=)
        (intersection (list "a" "b") (list "a" "b")) (intersection (list "a" "b") (list "a" "b") :test #'equal)
        (let ((big (loop for i below 100 collect i)))
          (list (intersection big big :test-not #'/=) (set-difference '(1 2 3) '(2) :test-not #'/=))))
  (nil (2 1) (1 2) nil nil
   (1 1 2 3 3) (2 2 3)
   ((5 6 7 8 9 10 11 0 1 2 3 4 5 6 7 8 9 10 11 0 1 2 3 4 5 6 7 8 9 10 11 0 1 2 3 4 5 6 7 8 9 10 11 0 1 2 3 4 5 6 7 8 9 10 11)
    (0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9))
   (2 1.0d0 1 2.0d0) (1 2.0d0) nil ("a" "b")
   ((0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50
     51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99)
    (1 3))))

(deftest set-operations-index.key-calls-and-errors
  (let ((calls nil))
    (flet ((k (x) (push x calls) x))
      (let ((l1 (loop for i below 40 collect i)) (l2 (loop for i from 20 below 60 collect i)))
        (union l1 l2 :key #'k)
        (list (length calls)
              (and (equal (sort (copy-list calls) #'<) (sort (append l2 l1) #'<)) t)
              (handler-case (union '(1 2) 5) (type-error () :type-error))
              (handler-case (intersection '(1 2) 5) (type-error () :type-error))
              (handler-case (union 5 '(1 2)) (type-error () :type-error))
              (handler-case (union '(1) '(2) :test #'eql :test-not #'eql) (error () :error))))))
  (80 t :type-error :type-error :type-error :error))
