;;; REPLACE with only :START1 / :START2 (their values raw int64) copies strings and character /
;;; numeric vectors in one block; every other case, and every bad start, takes the general path.
;;; (SETF (AREF ..))-style meaning is unchanged: overlap, :START, fill-pointer, non-simple.

(defun %rsk (target source &rest keys) (apply #'replace target source keys) target)

(defun %rsk-s1 (target source n) (declare (fixnum n)) (replace target source :start1 n))
(defun %rsk-s2 (target source n) (declare (fixnum n)) (replace target source :start2 n))
(defun %rsk-s12 (target source a b) (declare (fixnum a b)) (replace target source :start2 b :start1 a))

(defun %rsk-chars (n) (make-array n :element-type 'character :initial-element #\-))

(deftest replace-start-keys.string-to-character-vector
  (let ((v (%rsk-chars 6)))
    (%rsk-s1 v "ab" 2)
    (coerce v 'string))
  "--ab--")

(deftest replace-start-keys.string-to-string
  (let ((s (make-string 6 :initial-element #\-)))
    (%rsk-s12 s "abcdef" 1 3)
    s)
  "-def--")

(deftest replace-start-keys.character-vector-to-string
  (let ((s (make-string 4 :initial-element #\-)) (v (%rsk-chars 3)))
    (setf (aref v 1) #\q)
    (%rsk-s1 s v 1)
    s)
  "--q-")

(deftest replace-start-keys.numeric-vectors
  (let ((a (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0))
        (b (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(7 8 9))))
    (%rsk-s1 a b 3)
    (coerce a 'list))
  (0 0 0 7 8))

(deftest replace-start-keys.same-string-overlap
  (list (let ((s (copy-seq "abcde"))) (%rsk-s12 s s 1 0) s)
        (let ((s (copy-seq "abcde"))) (%rsk-s12 s s 0 1) s)
        (let ((v (%rsk-chars 5))) (replace v "abcde") (%rsk-s12 v v 1 0) (coerce v 'string)))
  ("aabcd" "bcdee" "aabcd"))

(deftest replace-start-keys.start-at-the-end-copies-nothing
  (list (let ((s (copy-seq "abc"))) (%rsk-s1 s "xyz" 3) s)
        (let ((s (copy-seq "abc"))) (%rsk-s2 s "xyz" 3) s))
  ("abc" "abc"))

(deftest replace-start-keys.bad-start-is-an-error
  (flet ((try (thunk) (handler-case (progn (funcall thunk) :no-error) (error () :error))))
    (list (try (lambda () (%rsk-s1 (copy-seq "abc") "xyz" 4)))
          (try (lambda () (%rsk-s2 (copy-seq "abc") "xyz" 4)))
          (try (lambda () (%rsk-s1 (copy-seq "abc") "xyz" -1)))
          (try (lambda () (%rsk-s1 (%rsk-chars 3) "xyz" 4)))))
  (:error :error :error :error))

(deftest replace-start-keys.fill-pointer-limits-the-copy
  (let ((v (make-array 6 :element-type 'character :initial-element #\- :fill-pointer 3)))
    (%rsk-s1 v "wxyz" 1)
    (list (coerce v 'string) (aref (make-array 3 :displaced-to v :element-type 'character) 0)))
  ("-wx" #\-))

(deftest replace-start-keys.non-simple-and-lists
  (list (let ((v (make-array 5 :element-type 'character :initial-element #\- :adjustable t)))
          (%rsk-s1 v "ab" 1) (coerce v 'string))
        (let ((l (list 1 2 3 4))) (%rsk-s1 l '(8 9) 2) l)
        (let ((v (vector 1 2 3 4))) (%rsk-s1 v (list 8 9) 1) (coerce v 'list)))
  ("-ab--" (1 2 8 9) (1 8 9 4)))

(deftest replace-start-keys.base-char-target-refuses-wide-characters
  (let ((v (make-array 3 :element-type 'base-char :initial-element #\a)))
    (list (handler-case (progn (%rsk-s1 v (string (code-char 12354)) 0) :stored) (error () :error))
          (progn (%rsk-s1 v "xy" 1) (coerce v 'string))))
  (:error "axy"))

(deftest replace-start-keys.order-of-evaluation
  (let ((log nil))
    (flet ((note (x) (push x log) x))
      (replace (copy-seq "abc") (note "x") :start2 (note 0) :start1 (note 1)))
    (reverse log))
  ("x" 0 1))

;;; The compiled call passes the bounds raw (ReplaceBoundsL; with no :END it hands over to ReplaceStartsL).
(deftest-compiled-only replace-start-keys.compiled-call-takes-raw-starts
  (let* ((ct (find-symbol "COMPILE-TOPLEVEL" "DOTCL.CIL-COMPILER"))
         (s (let ((*print-pretty* nil) (*print-length* nil) (*print-level* nil))
              (prin1-to-string
               (funcall ct '(defun %rsk-probe (a b n) (declare (fixnum n)) (replace a b :start1 n)))))))
    (and (search "ReplaceBoundsL" s) t))
  t)
