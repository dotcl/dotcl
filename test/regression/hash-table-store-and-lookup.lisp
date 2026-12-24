;;; A hash table with every test (EQ, EQL, EQUAL, EQUALP), plain, synchronized and with a weak key or value: keys of every kind
;;; (fixnum, bignum, ratio, double, single, character, string, symbol, keyword, list, vector), the count after each store, GETHASH
;;; with its second value, INCF / DECF of a place, REMHASH, the order MAPHASH visits the entries in (insertion order), CLRHASH,
;;; growth past a few thousand entries and removal of half of them. The answers are those of SBCL.

(defvar *hts-list* (list 1 2))
(defvar *hts-str* (copy-seq "shared"))
(defun %hts-keys (test)
  (if (eq test (quote eq))
      (list 1 -7 #\a (quote sym) :kw 0 *hts-list* *hts-str* *hts-list* *hts-str*)
  (list 1 -7 (expt 2 70) 1/3 2.5d0 2.5f0 #\a "str" "STR" 'sym :kw (list 1 2) (list 1 2) (vector 1 2) 0 (expt 2 70))))
(defvar *hts-keep* (list nil))
(defun %hts-run (test weakness sync)
  (let* ((keys (%hts-keys test))
         (h (apply #'make-hash-table :test test
                  (append (when weakness (list :weakness weakness)) (when sync (list :synchronized t)))))
        (out nil))
    ;; the keys stay reachable for the whole run: a weak table may drop an entry whose key nothing else holds
    (setf (car *hts-keep*) keys)
    (dolist (k keys) (setf (gethash k h) (length out)) (push (list (hash-table-count h)) out))
    (dolist (k keys) (push (multiple-value-list (gethash k h)) out))
    (incf (gethash 1 h 0) 5) (decf (gethash 'sym h 0) 2) (push (list (gethash 1 h) (gethash 'sym h)) out)
    (remhash "str" h) (remhash 99 h) (push (list (hash-table-count h) (gethash "str" h) (gethash "STR" h)) out)
    (let ((ks nil)) (maphash (lambda (k v) (declare (ignore v)) (when (or (integerp k) (symbolp k)) (push k ks))) h) (push (nreverse ks) out))
    (clrhash h) (push (list (hash-table-count h) (gethash 1 h)) out)
    (dotimes (i 3000) (setf (gethash i h) (* i i)))
    (push (list (hash-table-count h) (gethash 2999 h) (gethash 3000 h) (gethash 1500 h)) out)
    (dotimes (i 3000) (when (evenp i) (remhash i h)))
    (push (list (hash-table-count h) (gethash 2 h) (gethash 3 h)) out)
    (setf (gethash 3 h) :new) (push (gethash 3 h) out)
    (nreverse out)))
(defun %hts-all ()
  (loop for test in '(eq eql equal equalp)
        append (loop for (w s) in '((nil nil) (nil t) (:key nil) (:value nil))
                     collect (%hts-run test w s))))

(deftest hash-table-store-and-lookup (%hts-all)
  (((1) (2) (3) (4) (5) (6) (7) (8) (8) (8) (0 T) (1 T) (2 T) (3 T) (4 T) (5 T) (8 T) (9 T) (8 T) (9 T) (5 1) (8 NIL NIL) (1 -7 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW) ((1) (2) (3) (4) (5) (6) (7) (8) (8) (8) (0 T) (1 T) (2 T) (3 T) (4 T) (5 T) (8 T) (9 T) (8 T) (9 T) (5 1) (8 NIL NIL) (1 -7 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW) ((1) (2) (3) (4) (5) (6) (7) (8) (8) (8) (0 T) (1 T) (2 T) (3 T) (4 T) (5 T) (8 T) (9 T) (8 T) (9 T) (5 1) (8 NIL NIL) (1 -7 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW) ((1) (2) (3) (4) (5) (6) (7) (8) (8) (8) (0 T) (1 T) (2 T) (3 T) (4 T) (5 T) (8 T) (9 T) (8 T) (9 T) (5 1) (8 NIL NIL) (1 -7 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW) ((1) (2) (3) (4) (5) (6) (7) (8) (9) (10) (11) (12) (13) (14) (15) (15) (0 T) (1 T) (15 T) (3 T) (4 T) (5 T) (6 T) (7 T) (8 T) (9 T) (10 T) (11 T) (12 T) (13 T) (14 T) (15 T) (5 7) (15 NIL NIL) (1 -7 1180591620717411303424 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW) ((1) (2) (3) (4) (5) (6) (7) (8) (9) (10) (11) (12) (13) (14) (15) (15) (0 T) (1 T) (15 T) (3 T) (4 T) (5 T) (6 T) (7 T) (8 T) (9 T) (10 T) (11 T) (12 T) (13 T) (14 T) (15 T) (5 7) (15 NIL NIL) (1 -7 1180591620717411303424 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW) ((1) (2) (3) (4) (5) (6) (7) (8) (9) (10) (11) (12) (13) (14) (15) (15) (0 T) (1 T) (15 T) (3 T) (4 T) (5 T) (6 T) (7 T) (8 T) (9 T) (10 T) (11 T) (12 T) (13 T) (14 T) (15 T) (5 7) (15 NIL NIL) (1 -7 1180591620717411303424 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW) ((1) (2) (3) (4) (5) (6) (7) (8) (9) (10) (11) (12) (13) (14) (15) (15) (0 T) (1 T) (15 T) (3 T) (4 T) (5 T) (6 T) (7 T) (8 T) (9 T) (10 T) (11 T) (12 T) (13 T) (14 T) (15 T) (5 7) (15 NIL NIL) (1 -7 1180591620717411303424 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW) ((1) (2) (3) (4) (5) (6) (7) (8) (9) (10) (11) (12) (12) (13) (14) (14) (0 T) (1 T) (15 T) (3 T) (4 T) (5 T) (6 T) (7 T) (8 T) (9 T) (10 T) (12 T) (12 T) (13 T) (14 T) (15 T) (5 7) (13 NIL 8) (1 -7 1180591620717411303424 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW) ((1) (2) (3) (4) (5) (6) (7) (8) (9) (10) (11) (12) (12) (13) (14) (14) (0 T) (1 T) (15 T) (3 T) (4 T) (5 T) (6 T) (7 T) (8 T) (9 T) (10 T) (12 T) (12 T) (13 T) (14 T) (15 T) (5 7) (13 NIL 8) (1 -7 1180591620717411303424 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW) ((1) (2) (3) (4) (5) (6) (7) (8) (9) (10) (11) (12) (12) (13) (14) (14) (0 T) (1 T) (15 T) (3 T) (4 T) (5 T) (6 T) (7 T) (8 T) (9 T) (10 T) (12 T) (12 T) (13 T) (14 T) (15 T) (5 7) (13 NIL 8) (1 -7 1180591620717411303424 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW) ((1) (2) (3) (4) (5) (6) (7) (8) (9) (10) (11) (12) (12) (13) (14) (14) (0 T) (1 T) (15 T) (3 T) (4 T) (5 T) (6 T) (7 T) (8 T) (9 T) (10 T) (12 T) (12 T) (13 T) (14 T) (15 T) (5 7) (13 NIL 8) (1 -7 1180591620717411303424 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW) ((1) (2) (3) (4) (5) (5) (6) (7) (7) (8) (9) (10) (10) (11) (12) (12) (0 T) (1 T) (15 T) (3 T) (5 T) (5 T) (6 T) (8 T) (8 T) (9 T) (10 T) (12 T) (12 T) (13 T) (14 T) (15 T) (5 7) (11 NIL NIL) (1 -7 1180591620717411303424 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW) ((1) (2) (3) (4) (5) (5) (6) (7) (7) (8) (9) (10) (10) (11) (12) (12) (0 T) (1 T) (15 T) (3 T) (5 T) (5 T) (6 T) (8 T) (8 T) (9 T) (10 T) (12 T) (12 T) (13 T) (14 T) (15 T) (5 7) (11 NIL NIL) (1 -7 1180591620717411303424 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW) ((1) (2) (3) (4) (5) (5) (6) (7) (7) (8) (9) (10) (10) (11) (12) (12) (0 T) (1 T) (15 T) (3 T) (5 T) (5 T) (6 T) (8 T) (8 T) (9 T) (10 T) (12 T) (12 T) (13 T) (14 T) (15 T) (5 7) (11 NIL NIL) (1 -7 1180591620717411303424 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW) ((1) (2) (3) (4) (5) (5) (6) (7) (7) (8) (9) (10) (10) (11) (12) (12) (0 T) (1 T) (15 T) (3 T) (5 T) (5 T) (6 T) (8 T) (8 T) (9 T) (10 T) (12 T) (12 T) (13 T) (14 T) (15 T) (5 7) (11 NIL NIL) (1 -7 1180591620717411303424 SYM :KW 0) (0 NIL) (3000 8994001 NIL 2250000) (1500 NIL 9) :NEW))
)

(deftest hash-table-equal-keys-hash-alike
  (list (= (sxhash (list 1 "a" #\b)) (sxhash (list 1 "a" #\b))) (= (sxhash "str") (sxhash (copy-seq "str"))) (= (sxhash (expt 2 70)) (sxhash (expt 2 70))))
  (t t t))
