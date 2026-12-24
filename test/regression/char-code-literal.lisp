;;; (char-code <character literal>) is an immediate, also when the literal reaches CHAR-CODE through the
;;; variable of an inlined function ((definline rune-code (x) (char-code x)) in closure-common): no character
;;; object is built and no CharCodeOfL call is made for it.

(setf dotcl:*save-sil* t)

(declaim (inline %ccl-code))
(defun %ccl-code (x) (char-code x))
(defun %ccl-lt (c) (declare (type character c)) (< (%ccl-code c) (%ccl-code #\Space)))
(defun %ccl-eq (c) (declare (type character c)) (= (%ccl-code c) (%ccl-code #\<)))
(defun %ccl-the (c) (declare (type character c)) (= (char-code c) (char-code (the character #\<))))
(defun %ccl-quote (c) (declare (type character c)) (= (char-code c) (char-code '#\<)))
(defun %ccl-let (c) (declare (type character c)) (= (char-code c) (let ((x #\&)) (char-code x))))
;; Close-by shapes that must keep their meaning: the variable is read twice, is declared, or is no literal.
(defun %ccl-twice (c) (declare (type character c))
  (let ((x #\<)) (list (= (char-code c) (char-code x)) (eq x x) (char= c x))))
(defun %ccl-declared (c) (declare (type character c))
  (let ((x #\<)) (declare (type character x)) (= (char-code c) (char-code x))))
(defun %ccl-runtime (c d) (declare (type character c)) (= (%ccl-code c) (%ccl-code d)))
(defun %ccl-sil (fn) (%flat-text (dotcl:function-sil fn)))

(deftest %ccl-values
  (let ((chars (list #\< #\& #\Space #\Tab #\a (code-char 255) (code-char 65535))))
    (list (mapcar #'%ccl-lt chars) (mapcar #'%ccl-eq chars) (mapcar #'%ccl-the chars)
          (mapcar #'%ccl-quote chars) (mapcar #'%ccl-let chars)
          (mapcar #'%ccl-twice (list #\< #\a)) (mapcar #'%ccl-declared chars)
          (list (%ccl-runtime #\a #\a) (%ccl-runtime #\a #\b))
          (handler-case (%ccl-runtime #\a 5) (type-error () :type-error))))
  ((nil nil nil t nil nil nil) (t nil nil nil nil nil nil) (t nil nil nil nil nil nil)
    (t nil nil nil nil nil nil) (nil t nil nil nil nil nil)
    ((t t t) (nil t nil)) (t nil nil nil nil nil nil)
    (t nil) :type-error))

(deftest-emitting-only %ccl-sil-no-character-built
  (flet ((made (fn) (and (search "LispChar.Make" (%ccl-sil fn)) t)))
    (list (made #'%ccl-lt) (made #'%ccl-eq) (made #'%ccl-the) (made #'%ccl-quote) (made #'%ccl-let)))
  (nil nil nil nil nil))
(setf dotcl:*save-sil* nil)
