;;; (CHAR<= #\0 x #\9) and the other ordering comparisons of an operand and character literals test the
;;; character's code against the literal codes directly: the answers must be those of the variadic
;;; functions for every character, a non-character must still signal a type error, and the SIL must
;;; show the direct form.

(defun clr-digit-value (c) (char<= #\0 c #\9))
(defun clr-digit-test (c) (if (char<= #\0 c #\9) t nil))
(defun clr-digit-excl (c) (if (char< #\/ c #\:) t nil))
(defun clr-digit-str (s i) (declare (simple-string s) (fixnum i)) (if (char<= #\0 (schar s i) #\9) t nil))
(defun clr-digit-typed (c) (declare (character c)) (if (char<= #\0 c #\9) t nil))
(defun clr-upper-two (c) (and (char>= c #\A) (char<= c #\Z)))
(defun clr-lt (c) (if (char< c #\m) t nil))
(defun clr-gt (c) (if (char> c #\m) t nil))
(defun clr-le (c) (if (char<= c #\m) t nil))
(defun clr-ge (c) (if (char>= c #\m) t nil))
(defun clr-lit-first-lt (c) (if (char< #\m c) t nil))
(defun clr-lit-first-ge (c) (if (char>= #\m c) t nil))
(defun clr-value-lt (c) (char< c #\m))

(defun clr-ref (name &rest args) (if (apply (symbol-function name) args) t nil))

(deftest char-range-literal-ends.every-code-against-the-generic-answer
  (let ((bad '()))
    (dotimes (code 65536)
      (let ((c (code-char code)))
        (unless (and (eq (clr-digit-value c) (clr-ref 'char<= #\0 c #\9) )
                     (eq (and (clr-digit-value c) t) (clr-digit-test c))
                     (eq (clr-digit-excl c) (clr-ref 'char< #\/ c #\:))
                     (eq (clr-digit-typed c) (clr-ref 'char<= #\0 c #\9))
                     (eq (and (clr-upper-two c) t) (clr-ref 'char<= #\A c #\Z))
                     (eq (clr-lt c) (clr-ref 'char< c #\m))
                     (eq (clr-gt c) (clr-ref 'char> c #\m))
                     (eq (clr-le c) (clr-ref 'char<= c #\m))
                     (eq (clr-ge c) (clr-ref 'char>= c #\m))
                     (eq (clr-lit-first-lt c) (clr-ref 'char< #\m c))
                     (eq (clr-lit-first-ge c) (clr-ref 'char>= #\m c))
                     (eq (and (clr-value-lt c) t) (clr-ref 'char< c #\m)))
          (push code bad))))
    (list (length bad) (subseq bad 0 (min 3 (length bad)))))
  (0 nil))

(deftest char-range-literal-ends.boundary-and-non-ascii-digits
  (list (mapcar #'clr-digit-test (list #\/ #\0 #\5 #\9 #\:))
        (mapcar #'clr-digit-excl (list #\/ #\0 #\9 #\:))
        ;; ARABIC-INDIC DIGIT ONE, FULLWIDTH DIGIT ONE, SUPERSCRIPT TWO: not in 0..9 by code
        (mapcar #'clr-digit-test (list (code-char #x661) (code-char #xFF11) (code-char #xB2)))
        (clr-digit-value #\7) (clr-digit-value #\a))
  ((nil t t t nil) (nil t t nil) (nil nil nil) t nil))

(deftest char-range-literal-ends.string-reference
  (list (clr-digit-str "ab7d" 2) (clr-digit-str "ab7d" 1) (clr-digit-str "0" 0) (clr-digit-str "9x" 0)
        (clr-digit-str ":" 0))
  (t nil t t nil))

(deftest char-range-literal-ends.non-character-still-an-error
  (list (handler-case (clr-digit-test 5) (type-error () :type-error))
        (handler-case (clr-digit-value "5") (type-error () :type-error))
        (handler-case (clr-lt 7) (type-error () :type-error))
        (handler-case (clr-lit-first-lt nil) (type-error () :type-error)))
  (:type-error :type-error :type-error :type-error))

(deftest char-range-literal-ends.multiple-values-operand
  (list (if (char<= #\0 (values #\5 1) #\9) t nil)
        (if (char< (values #\z 2) #\m) t nil))
  (t nil))

(deftest char-range-literal-ends.operand-evaluated-once
  (let ((n 0))
    (flet ((next () (incf n) #\5))
      (list (if (char<= #\0 (next) #\9) t nil) n)))
  (t 1))

(deftest char-range-literal-ends.generic-calls-are-unchanged
  (list (char<= #\0 #\5 #\9) (char<= #\0 #\a #\9) (char< #\a #\b #\c) (char< #\a #\a #\c)
        (funcall 'char<= #\0 #\5 #\9) (funcall 'char< #\a #\b)
        (handler-case (char<= #\0 5 #\9) (type-error () :type-error)))
  (t nil t nil t t :type-error))

(defun clr-sil-of (name)
  (let ((dotcl:*save-sil* t))
    (eval `(defun ,name (c) (if (char<= #\0 c #\9) 1 0)))
    (with-output-to-string (*standard-output*) (disassemble name))))

(deftest char-range-literal-ends.sil-uses-the-range-test
  (let ((s (clr-sil-of 'clr-sil-probe)))
    ;; An interpreting or emit-free run keeps no SIL to read: nothing to look at there.
    (if (null (search "; disassembly for" s))
        (list t t)
        (list (and (search "IsTrueCharBetweenCode" s) t)
              (null (search "IsTrueCharLe3" s)))))
  (t t))

(deftest char-range-literal-ends.error-names-the-operator-as-written
  (flet ((msg (thunk) (handler-case (progn (funcall thunk) "") (type-error (e) (princ-to-string e)))))
    (list (and (search "CHAR<" (msg (lambda () (char< #\a (identity 1))))) t)
          (and (search "CHAR<" (msg (lambda () (char< (identity 1) #\a)))) t)
          (and (search "CHAR>=" (msg (lambda () (char>= #\a (identity 1))))) t)
          (and (search "CHAR<=" (msg (lambda () (char<= #\0 (identity 1) #\9)))) t)))
  (t t t t))
