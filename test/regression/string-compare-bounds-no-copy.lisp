;;; STRING= / STRING-EQUAL / STRING< ... with all four bounds (:start1 :end1 :start2 :end2) compare the two strings
;;; where they are. They went through the shared keyword parser, which turned each string into a fresh .NET string
;;; first (a copy of the whole string, however short the compared range), so a prefix test of a long string cost
;;; the length of the string in bytes and time. The allocation bound is on 1000-character strings; the rest compare
;;; every bound combination of small strings with a plain loop.

(defun scb-bytes () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(defun scb-per-call (fn)
  (funcall fn)
  (let ((best nil))
    (dotimes (run 5)
      (let ((b0 (scb-bytes)))
        (dotimes (i 200) (funcall fn))
        (let ((d (- (scb-bytes) b0)))
          (when (or (null best) (< d best)) (setq best d)))))
    (/ best 200.0)))

(defun scb-make (n)
  ;; written element by element, so the string is character-array backed
  (let ((s (make-string n)))
    (dotimes (i n s) (setf (char s i) (code-char (+ 97 (mod i 26)))))))

(defvar *scb-a* (scb-make 1000))
(defvar *scb-b* (scb-make 1000))

(deftest-compiled-only string-compare-bounds-no-copy.allocation
  (list (< (scb-per-call (lambda () (string= *scb-a* *scb-b* :start1 1 :end1 999 :start2 1 :end2 999))) 400)
        (< (scb-per-call (lambda () (string-equal *scb-a* *scb-b* :start1 1 :end1 999 :start2 1 :end2 999))) 400)
        (< (scb-per-call (lambda () (string< *scb-a* *scb-b* :start1 1 :end1 999 :start2 1 :end2 999))) 400)
        (< (scb-per-call (lambda () (string-lessp *scb-a* *scb-b* :start1 1 :end1 999 :start2 1 :end2 999))) 400)
        (< (scb-per-call (lambda () (string/= *scb-a* *scb-b* :start2 0 :end2 5 :start1 0 :end1 5))) 400))
  (t t t t t))

(defun scb-ref (a s1 e1 b s2 e2)
  "Index in A of the first difference and the sign, from a plain loop."
  (let ((n (min (- e1 s1) (- e2 s2))))
    (dotimes (i n (values (+ s1 n) (signum (- (- e1 s1) (- e2 s2)))))
      (let ((x (char a (+ s1 i))) (y (char b (+ s2 i))))
        (unless (char= x y)
          (return (values (+ s1 i) (if (char< x y) -1 1))))))))

(defun scb-check (a b s1 e1 s2 e2)
  (multiple-value-bind (pos sign) (scb-ref a s1 e1 b s2 e2)
    (list (eq (and (string= a b :start1 s1 :end1 e1 :start2 s2 :end2 e2) t) (zerop sign))
          (eql (string/= a b :start1 s1 :end1 e1 :start2 s2 :end2 e2) (if (zerop sign) nil pos))
          (eql (string< a b :start1 s1 :end1 e1 :start2 s2 :end2 e2) (if (minusp sign) pos nil))
          (eql (string> a b :start1 s1 :end1 e1 :start2 s2 :end2 e2) (if (plusp sign) pos nil))
          (eql (string<= a b :start1 s1 :end1 e1 :start2 s2 :end2 e2) (if (plusp sign) nil pos))
          (eql (string>= a b :start1 s1 :end1 e1 :start2 s2 :end2 e2) (if (minusp sign) nil pos)))))

(defun scb-all-bounds (a b)
  (let ((bad nil) (la (length a)) (lb (length b)))
    (loop for s1 from 0 to la do
      (loop for e1 from s1 to la do
        (loop for s2 from 0 to lb do
          (loop for e2 from s2 to lb do
            (let ((r (scb-check a b s1 e1 s2 e2)))
              (unless (every #'identity r) (push (list s1 e1 s2 e2 r) bad)))))))
    bad))

(deftest string-compare-bounds-no-copy.every-bound-combination
  (list (scb-all-bounds "" "")
        (scb-all-bounds "abc" "abd")
        (scb-all-bounds "abcd" "bc")
        (scb-all-bounds (scb-make 5) (let ((s (scb-make 6))) (setf (char s 3) #\Z) s))
        (let ((fp (make-array 8 :element-type 'character :adjustable t :fill-pointer 0)))
          (loop for c across "abcxyz" do (vector-push-extend c fp))
          (scb-all-bounds fp "abcxyq"))
        (scb-all-bounds (coerce "abcxyz" 'simple-base-string) (coerce "abcxyq" 'simple-string)))
  (nil nil nil nil nil nil))

(defun scb-wide (&rest codes) (coerce (mapcar #'code-char codes) 'string))

(deftest string-compare-bounds-no-copy.case-and-unicode
  (let ((lower (scb-wide #xE9 #x3C3 97 98 #xD83D #xDE00))      ; e-acute, small sigma, a, b, a surrogate pair
        (upper (scb-wide #xC9 #x3A3 65 66 #xD83D #xDE00)))
    (list (string-equal lower upper :start1 0 :end1 6 :start2 0 :end2 6)
          (string-equal lower upper :start1 2 :end1 4 :start2 2 :end2 4)
          (string= lower upper :start1 0 :end1 6 :start2 0 :end2 6)
          (string= lower upper :start1 4 :end1 6 :start2 4 :end2 6)
          (string-equal lower upper :start1 3 :end1 6 :start2 3 :end2 6)
          (string-not-equal lower upper :start1 0 :end1 6 :start2 0 :end2 6)
          (string-lessp (scb-wide 97 #x3C3) (scb-wide 97 #x3A4) :start1 0 :end1 2 :start2 0 :end2 2)))
  (t t nil t t nil 1))

(deftest string-compare-bounds-no-copy.designators-and-keywords
  (list (string-equal 'abc "xabcx" :start1 0 :end1 3 :start2 1 :end2 4)
        (string= #\a "xax" :start1 0 :end1 1 :start2 1 :end2 2)
        (string-equal :foo "FOO!" :start1 0 :end1 3 :start2 0 :end2 3)
        (string= "abcdef" "abcxyz" :end1 3 :end2 nil :start2 0 :start1 0)
        (string= "abcdef" "abcxyz" :start1 0 :end1 3 :start2 0 :end2 3 :start1 3 :end1 6)
        (string= "abcdef" "abc" :start1 0 :end1 3 :start2 0 :end2 3 :allow-other-keys t :zork 1)
        (handler-case (string= "abc" "abc" :start1 0 :end1 4 :start2 0 :end2 3) (error () :error))
        (handler-case (string= "abc" "abc" :start1 2 :end1 1 :start2 0 :end2 3) (error () :error))
        (handler-case (string= "abc" "abc" :start1 0 :end1 3 :start2 0 :end2 3 :zork 1) (error () :error))
        (handler-case (string= 5 "abc" :start1 0 :end1 3 :start2 0 :end2 3) (error () :error)))
  (t t t nil t t :error :error :error :error))
