;;; BASE-CHAR, STANDARD-CHAR and EXTENDED-CHAR have built TYPEP tests, like CHARACTER: a character is
;;; answered by one comparison, not by the general TYPEP (jzon's parser asks (typep c 'base-char) for every
;;; input character: 60000 general TYPEPs for 3000 objects).

(deftest typep-base-char-built-test.answers
  (list (typep #\a 'base-char) (typep (code-char 127) 'base-char) (typep (code-char 128) 'base-char)
        (typep (code-char 955) 'base-char) (typep #\a 'standard-char) (typep #\Newline 'standard-char)
        (typep (code-char 1) 'standard-char) (typep (code-char 955) 'extended-char) (typep #\a 'extended-char)
        (typep 5 'base-char) (typep nil 'base-char) (typep "a" 'standard-char) (typep 'a 'extended-char))
  (t t nil nil t t nil t nil nil nil nil nil))

(defun tbcb-check-base (x) (declare (type base-char x)) x)
(defun tbcb-check-char (x) (declare (type package x)) x)
(declaim (notinline tbcb-check-base tbcb-check-char))

;;; A declared BASE-CHAR argument is checked without a general TYPEP: the count of general
;;; interpretations does not move over a thousand checks (before: one each).
(defun tbcb-general () (dotnet:static "DotCL.Runtime" "TypepGeneralCallCount"))

(deftest typep-base-char-built-test.declared-argument-is-not-slow
  (progn
    (dotimes (i 10) (tbcb-check-base #\a))
    (let ((g0 (tbcb-general)))
      (dotimes (i 1000) (tbcb-check-base #\a))
      (- (tbcb-general) g0)))
  0)
