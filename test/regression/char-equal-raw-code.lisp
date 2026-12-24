;;; CHAR-EQUAL / CHAR-NOT-EQUAL, and CHAR-UPCASE / CHAR-DOWNCASE inside a character comparison, of operands
;;; whose codes are reachable (a literal, a CHARACTER local, a string reference) compare raw case-folded codes:
;;; no character object is built for either side. The answers must be those of the generic functions for every
;;; code, and the SIL must show the raw form.

(defun cer-eq-fused (a b) (declare (character a b)) (if (char-equal a b) t nil))
(defun cer-ne-fused (a b) (declare (character a b)) (if (char-not-equal a b) t nil))
(defun cer-up-fused (a b) (declare (character a b)) (if (char= (char-upcase a) b) t nil))
(defun cer-down-fused (a b) (declare (character a b)) (if (char= (char-downcase a) b) t nil))
(defun cer-eq-lit (a) (declare (character a)) (if (char-equal a #\k) t nil))
(defun cer-str (s i) (declare (simple-string s) (fixnum i)) (if (char-equal (schar s i) #\X) t nil))
(defun cer-cond (c) (declare (character c))
  (cond ((char-equal c #\a) :a) ((char-not-equal c #\b) :not-b) (t :b)))
(defun cer-and (a b c) (declare (character a b c)) (and (char-equal a b) (char-equal b c) :all))

(defun cer-generic-eq (a b) (if (funcall (symbol-function 'char-equal) a b) t nil))
(defun cer-generic-ne (a b) (if (funcall (symbol-function 'char-not-equal) a b) t nil))


(deftest char-equal-raw-code.every-code-against-the-generic-answer
  (let ((bad '()) (probes (list (code-char 97) (code-char 65) (code-char 107) (code-char 233) (code-char 201)
                                (code-char 223) (code-char 960) (code-char 928) (code-char 0) (code-char 65535))))
    (dotimes (code 65536)
      (let ((c (code-char code)))
        (dolist (p probes)
          (unless (and (eq (cer-eq-fused c p) (cer-generic-eq c p))
                       (eq (cer-ne-fused c p) (cer-generic-ne c p))
                       (eq (cer-up-fused c p) (and (char= (funcall (symbol-function 'char-upcase) c) p) t))
                       (eq (cer-down-fused c p) (and (char= (funcall (symbol-function 'char-downcase) c) p) t)))
            (push (list code (char-code p)) bad)))))
    (list (length bad) (subseq bad 0 (min 3 (length bad)))))
  (0 nil))

(deftest char-equal-raw-code.literal-and-string-operands
  (list (cer-eq-lit #\K) (cer-eq-lit #\k) (cer-eq-lit #\j)
        (cer-str "abXdef" 2) (cer-str "abxdef" 2) (cer-str "abxdef" 3))
  (t t nil t t nil))

(deftest char-equal-raw-code.in-control-forms
  (list (cer-cond #\A) (cer-cond #\a) (cer-cond #\x) (cer-cond #\B) (cer-cond #\b)
        (cer-and #\a #\A #\a) (cer-and #\a #\A #\b))
  (:a :a :not-b :b :b :all nil))

(deftest char-equal-raw-code.generic-calls-are-unchanged
  (list (char-equal #\a #\A) (char-equal #\a #\b) (char-equal #\a #\A #\a)
        (handler-case (char-equal #\a 1) (type-error () :type-error))
        (funcall 'char-equal #\q #\Q))
  (t nil t :type-error t))

(defun cer-sil-of (name)
  (let ((dotcl:*save-sil* t))
    (eval `(defun ,name (s i) (declare (simple-string s) (fixnum i))
             (if (char-equal (schar s i) #\X) 1 0)))
    (with-output-to-string (*standard-output*) (disassemble name))))

(deftest char-equal-raw-code.sil-compares-folded-codes
  (let ((s (cer-sil-of 'cer-sil-probe)))
    ;; An interpreting or emit-free run keeps no SIL to read: nothing to look at there.
    (if (null (search "; disassembly for" s))
        (list t t t)
        (list (and (search "Runtime.FoldCodeL" s) t)
              (null (search "IsTrueCharEqualCI" s))
              (null (search "LispChar.Make" s)))))
  (t t t))
