;;; The string comparison functions (STRING< ... STRING-NOT-LESSP, with and without case folding) answer position and
;;; ordering as SBCL does for equal prefixes of every length around the vector width, for strings that differ at
;;; the first, last and middle character, for unequal lengths, for :START / :END, for symbols and characters, and
;;; for non-ASCII characters. The expected text is the answer SBCL gives.

(defun sce-mk (n &optional (c #\a)) (make-string n :initial-element c))
(defun sce-with-diff (n pos ch) (let ((s (sce-mk n))) (setf (char s pos) ch) s))
(defun sce-probe (f a b &rest keys) (multiple-value-list (apply f a b keys)))
(defun sce-suite ()
  (let ((r '()))
    (flet ((add (x) (push x r)))
      (dolist (n '(0 1 15 16 17 31 32 33 64 1000))
        (dolist (pos '(0 1 15 16 31 32 33 999))
          (when (< pos n)
            (let ((a (sce-mk n)) (b (sce-with-diff n pos #\b)) (c (sce-with-diff n pos #\A)))
              (add (list n pos (sce-probe #'string< a b) (sce-probe #'string> a b) (sce-probe #'string<= b a) (sce-probe #'string/= a b)
                         (sce-probe #'string-lessp a b) (sce-probe #'string-greaterp a b) (sce-probe #'string-equal a c)
                         (sce-probe #'string-not-equal a b) (sce-probe #'string-not-equal a c) (sce-probe #'string-not-lessp a b)
                         (sce-probe #'string= a b) (sce-probe #'string-equal a b)))))))
      (dolist (n '(0 5 33 100))
        (add (list :len n (sce-probe #'string< (sce-mk n) (sce-mk (+ n 7))) (sce-probe #'string< (sce-mk (+ n 7)) (sce-mk n)) (sce-probe #'string-equal (sce-mk n) (sce-mk (+ n 7)))
                   (sce-probe #'string-lessp (sce-mk n) (sce-mk (+ n 7))) (sce-probe #'string= (sce-mk n) (sce-mk n)) (sce-probe #'string-equal (sce-mk n) (sce-mk n #\A)))))
      (add (list :bounds (sce-probe #'string< "abcdefghij" "xxcdefghyy" :start1 2 :end1 8 :start2 2 :end2 8)
                 (sce-probe #'string-equal "abcdefghijklmnopqrstuvwxyz0123456789" "XXCDEFGHIJKLMNOPQRSTUVWXYZ0123456789" :start1 2 :start2 2)
                 (sce-probe #'string-lessp "abcdefghij" "ABCDEFGHIK" :end1 9 :end2 9)
                 (sce-probe #'string/= "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaab" :start1 3 :start2 3)))
      (add (list :symbols-chars (sce-probe #'string< 'abc 'abd) (sce-probe #'string-equal #\a "A") (sce-probe #'string= "abc" 'abc)))
      (add (list :unicode (sce-probe #'string-equal (coerce (list (code-char 233) #\a) 'string) (coerce (list (code-char 201) #\A) 'string))
                 (sce-probe #'string< (coerce (list (code-char 955) #\a) 'string) (coerce (list (code-char 955) #\b) 'string))
                 (sce-probe #'string-lessp (coerce (list (code-char 233) #\a) 'string) (coerce (list (code-char 233) #\B) 'string)))))
    (nreverse r)))


(deftest string-compare-equal-prefix.same-answers-as-sbcl
  (let ((*print-pretty* nil)) (prin1-to-string (sce-suite)))
  "((1 0 (0) (NIL) (NIL) (0) (0) (NIL) (T) (0) (NIL) (NIL) (NIL) (NIL)) (15 0 (0) (NIL) (NIL) (0) (0) (NIL) (T) (0) (NIL) (NIL) (NIL) (NIL)) (15 1 (1) (NIL) (NIL) (1) (1) (NIL) (T) (1) (NIL) (NIL) (NIL) (NIL)) (16 0 (0) (NIL) (NIL) (0) (0) (NIL) (T) (0) (NIL) (NIL) (NIL) (NIL)) (16 1 (1) (NIL) (NIL) (1) (1) (NIL) (T) (1) (NIL) (NIL) (NIL) (NIL)) (16 15 (15) (NIL) (NIL) (15) (15) (NIL) (T) (15) (NIL) (NIL) (NIL) (NIL)) (17 0 (0) (NIL) (NIL) (0) (0) (NIL) (T) (0) (NIL) (NIL) (NIL) (NIL)) (17 1 (1) (NIL) (NIL) (1) (1) (NIL) (T) (1) (NIL) (NIL) (NIL) (NIL)) (17 15 (15) (NIL) (NIL) (15) (15) (NIL) (T) (15) (NIL) (NIL) (NIL) (NIL)) (17 16 (16) (NIL) (NIL) (16) (16) (NIL) (T) (16) (NIL) (NIL) (NIL) (NIL)) (31 0 (0) (NIL) (NIL) (0) (0) (NIL) (T) (0) (NIL) (NIL) (NIL) (NIL)) (31 1 (1) (NIL) (NIL) (1) (1) (NIL) (T) (1) (NIL) (NIL) (NIL) (NIL)) (31 15 (15) (NIL) (NIL) (15) (15) (NIL) (T) (15) (NIL) (NIL) (NIL) (NIL)) (31 16 (16) (NIL) (NIL) (16) (16) (NIL) (T) (16) (NIL) (NIL) (NIL) (NIL)) (32 0 (0) (NIL) (NIL) (0) (0) (NIL) (T) (0) (NIL) (NIL) (NIL) (NIL)) (32 1 (1) (NIL) (NIL) (1) (1) (NIL) (T) (1) (NIL) (NIL) (NIL) (NIL)) (32 15 (15) (NIL) (NIL) (15) (15) (NIL) (T) (15) (NIL) (NIL) (NIL) (NIL)) (32 16 (16) (NIL) (NIL) (16) (16) (NIL) (T) (16) (NIL) (NIL) (NIL) (NIL)) (32 31 (31) (NIL) (NIL) (31) (31) (NIL) (T) (31) (NIL) (NIL) (NIL) (NIL)) (33 0 (0) (NIL) (NIL) (0) (0) (NIL) (T) (0) (NIL) (NIL) (NIL) (NIL)) (33 1 (1) (NIL) (NIL) (1) (1) (NIL) (T) (1) (NIL) (NIL) (NIL) (NIL)) (33 15 (15) (NIL) (NIL) (15) (15) (NIL) (T) (15) (NIL) (NIL) (NIL) (NIL)) (33 16 (16) (NIL) (NIL) (16) (16) (NIL) (T) (16) (NIL) (NIL) (NIL) (NIL)) (33 31 (31) (NIL) (NIL) (31) (31) (NIL) (T) (31) (NIL) (NIL) (NIL) (NIL)) (33 32 (32) (NIL) (NIL) (32) (32) (NIL) (T) (32) (NIL) (NIL) (NIL) (NIL)) (64 0 (0) (NIL) (NIL) (0) (0) (NIL) (T) (0) (NIL) (NIL) (NIL) (NIL)) (64 1 (1) (NIL) (NIL) (1) (1) (NIL) (T) (1) (NIL) (NIL) (NIL) (NIL)) (64 15 (15) (NIL) (NIL) (15) (15) (NIL) (T) (15) (NIL) (NIL) (NIL) (NIL)) (64 16 (16) (NIL) (NIL) (16) (16) (NIL) (T) (16) (NIL) (NIL) (NIL) (NIL)) (64 31 (31) (NIL) (NIL) (31) (31) (NIL) (T) (31) (NIL) (NIL) (NIL) (NIL)) (64 32 (32) (NIL) (NIL) (32) (32) (NIL) (T) (32) (NIL) (NIL) (NIL) (NIL)) (64 33 (33) (NIL) (NIL) (33) (33) (NIL) (T) (33) (NIL) (NIL) (NIL) (NIL)) (1000 0 (0) (NIL) (NIL) (0) (0) (NIL) (T) (0) (NIL) (NIL) (NIL) (NIL)) (1000 1 (1) (NIL) (NIL) (1) (1) (NIL) (T) (1) (NIL) (NIL) (NIL) (NIL)) (1000 15 (15) (NIL) (NIL) (15) (15) (NIL) (T) (15) (NIL) (NIL) (NIL) (NIL)) (1000 16 (16) (NIL) (NIL) (16) (16) (NIL) (T) (16) (NIL) (NIL) (NIL) (NIL)) (1000 31 (31) (NIL) (NIL) (31) (31) (NIL) (T) (31) (NIL) (NIL) (NIL) (NIL)) (1000 32 (32) (NIL) (NIL) (32) (32) (NIL) (T) (32) (NIL) (NIL) (NIL) (NIL)) (1000 33 (33) (NIL) (NIL) (33) (33) (NIL) (T) (33) (NIL) (NIL) (NIL) (NIL)) (1000 999 (999) (NIL) (NIL) (999) (999) (NIL) (T) (999) (NIL) (NIL) (NIL) (NIL)) (:LEN 0 (0) (NIL) (NIL) (0) (T) (T)) (:LEN 5 (5) (NIL) (NIL) (5) (T) (T)) (:LEN 33 (33) (NIL) (NIL) (33) (T) (T)) (:LEN 100 (100) (NIL) (NIL) (100) (T) (T)) (:BOUNDS (NIL) (T) (NIL) (36)) (:SYMBOLS-CHARS (2) (T) (NIL)) (:UNICODE (T) (1) (1)))")
