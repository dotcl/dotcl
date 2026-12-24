;;; (AREF (THE SIMPLE-STRING X) I) and (SETF (AREF (THE SIMPLE-STRING X) I) C), and the same with
;;; (SIMPLE-ARRAY CHARACTER (*)) or SIMPLE-BASE-STRING, are compiled as SCHAR is: the string
;;; fast path, not the generic AREF. The results are those of the generic AREF, for every kind of
;;; string, subscript and wrong operand.

(setf dotcl:*save-sil* t)

(defun %ats-r-ss (s i) (aref (the simple-string s) i))
(defun %ats-r-sa (s i) (aref (the (simple-array character (*)) s) i))
(defun %ats-r-bs (s i) (aref (the simple-base-string s) i))
(defun %ats-w-ss (s i c) (setf (aref (the simple-string s) i) c))
(defun %ats-w-sa (s i c) (setf (aref (the (simple-array character (*)) s) i) c))
(defun %ats-code (s i) (char-code (aref (the simple-string s) i)))
(defun %ats-sum (s)
  (let ((n 0)) (declare (fixnum n))
    (dotimes (i (length s) n) (incf n (char-code (aref (the simple-string s) i))))))
(defun %ats-fill (s c) (dotimes (i (length s) s) (setf (aref (the simple-string s) i) c)))
(defun %ats-generic (s i) (aref s i))

(defmacro %ats-try (form)
  `(handler-case ,form (error () :error)))

(defun %ats-count (fn text)
  (let ((s (%flat-text (dotcl:function-sil fn))) (n 0) (p 0))
    (loop (let ((q (search text s :start2 p)))
            (unless q (return n))
            (incf n)
            (setf p (1+ q))))))

(deftest-compiled-only aref-the-simple-string.emitted
  (list (%ats-count #'%ats-r-ss "CharAtL") (%ats-count #'%ats-r-ss "ArefL")
        (%ats-count #'%ats-r-sa "CharAtL") (%ats-count #'%ats-r-bs "CharAtL")
        (%ats-count #'%ats-w-ss "ArefSetL") (%ats-count #'%ats-w-sa "ArefSetL")
        (%ats-count #'%ats-code "CharAtL") (%ats-count #'%ats-code "ArefL"))
  (1 0 1 1 0 0 1 0))

(deftest aref-the-simple-string.reads
  (list (%ats-r-ss "hello" 0) (%ats-r-ss "hello" 4) (%ats-r-sa "hello" 2) (%ats-r-bs (coerce "base" 'simple-base-string) 3)
        (%ats-r-ss (make-array 4 :element-type 'character :initial-contents "vect") 3)
        (%ats-r-sa (make-array 4 :element-type 'character :initial-contents "vect") 0)
        (%ats-r-ss (string (code-char 233)) 0) (%ats-r-ss (make-string 1 :initial-element (code-char 20320)) 0))
  (#\h #\o #\l #\e #\t #\v #.(code-char 233) #.(code-char 20320)))

(deftest aref-the-simple-string.boundary-subscripts
  (list (%ats-try (%ats-r-ss "hello" 5)) (%ats-try (%ats-r-ss "hello" -1)) (%ats-try (%ats-r-ss "" 0))
        (%ats-try (%ats-r-ss "hello" 1.5)) (%ats-try (%ats-r-ss "hello" nil)) (%ats-try (%ats-r-ss "hello" (expt 10 30)))
        (%ats-try (%ats-w-ss (copy-seq "hello") 5 #\x)) (%ats-try (%ats-w-ss (copy-seq "hello") -1 #\x))
        (%ats-try (%ats-w-ss (copy-seq "") 0 #\x)))
  (:error :error :error :error :error :error :error :error :error))

(deftest aref-the-simple-string.writes
  (let ((s (copy-seq "hello")) (v (make-array 4 :element-type 'character :initial-contents "vect")))
    (list (%ats-w-ss s 0 #\J) (copy-seq s) (%ats-w-sa s 4 #\y) (copy-seq s)
          (%ats-w-sa v 1 #\Z) (copy-seq v) (%ats-w-ss s 1 (code-char 233)) (char-code (char s 1))
          (%ats-w-ss s 2 (code-char 20320)) (char-code (char s 2))))
  (#\J "Jello" #\y "Jelly" #\Z "vZct" #.(code-char 233) 233 #.(code-char 20320) 20320))

(deftest aref-the-simple-string.write-not-a-character
  (let ((s (copy-seq "hello")))
    (list (%ats-try (%ats-w-ss s 0 1)) (%ats-try (%ats-w-ss s 0 nil)) (%ats-try (%ats-w-ss s 0 "a")) s))
  (:error :error :error "hello"))

(deftest aref-the-simple-string.fill-pointer-and-adjustable
  ;; Not simple strings: the same answers as the generic AREF gives (AREF ignores a fill pointer).
  (let ((fp (make-array 5 :element-type 'character :fill-pointer 3 :adjustable t :initial-contents "abcde"))
        (adj (make-array 4 :element-type 'character :adjustable t :initial-contents "wxyz")))
    (list (%ats-try (%ats-r-ss fp 1)) (%ats-try (%ats-generic fp 1))
          (%ats-try (%ats-r-ss fp 4)) (%ats-try (%ats-generic fp 4))
          (%ats-try (%ats-r-ss adj 2)) (%ats-try (%ats-generic adj 2))
          (%ats-try (%ats-code fp 1)) (%ats-try (%ats-w-ss fp 1 #\Q)) fp))
  (#\b #\b #\e #\e #\y #\y 98 #\Q "aQc"))

(deftest aref-the-simple-string.wrong-operand
  (list (%ats-try (%ats-r-ss 'sym 0)) (%ats-try (%ats-r-ss nil 0)) (%ats-try (%ats-r-ss 42 0))
        (%ats-try (%ats-code 42 0)) (%ats-try (%ats-w-ss 'sym 0 #\a)) (%ats-try (%ats-w-ss nil 0 #\a)))
  (:error :error :error :error :error :error))

(deftest-compiled-only aref-the-simple-string.false-the-on-a-vector
  ;; THE says simple-string; a general vector is not one.
  (list (%ats-try (%ats-r-ss (vector 1 2) 0)) (%ats-try (%ats-w-ss (vector 1 2) 0 #\a)))
  (:error :error))

(deftest aref-the-simple-string.loops
  (let ((s (copy-seq "abcdef")))
    (list (%ats-sum s) (%ats-fill s #\z) (%ats-sum s)))
  (597 "zzzzzz" 732))

(deftest aref-the-simple-string.same-as-generic
  (loop for s in (list "" "a" "hello" (make-string 40 :initial-element #\k)
                       (make-array 3 :element-type 'character :initial-contents "xyz"))
        always (loop for i from 0 below (length s)
                     always (eql (%ats-r-ss s i) (%ats-generic s i))))
  t)
