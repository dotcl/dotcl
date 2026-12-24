;;; A variable declared with a DEFTYPE that expands to CHARACTER ((deftype rune () 'character), as closure-common and
;;; cxml have it) is a character local as much as one declared CHARACTER: CHAR= and the other comparisons read its code
;;; as a raw integer (Runtime.CharCodeOfL) instead of calling the generic Runtime.IsTrueCharEqCode on the object.

(setf dotcl:*save-sil* t)

(deftype %cal-rune () 'character)
(deftype %cal-rune2 () '%cal-rune)

(defun %cal-type (c) (declare (type %cal-rune c)) (or (char= c #\<) (char= c #\&)))
(defun %cal-type2 (c) (declare (type %cal-rune2 c)) (or (char= c #\<) (char= c #\&)))
(defun %cal-short (c) (declare (%cal-rune c)) (or (char= c #\<) (char= c #\&)))
(defun %cal-plain (c) (declare (type character c)) (or (char= c #\<) (char= c #\&)))
(defun %cal-let (s) (declare (type simple-string s))
  (let ((c (schar s 0))) (declare (type %cal-rune c)) (or (char= c #\<) (char= c #\&))))
(defun %cal-sil (fn) (%flat-text (dotcl:function-sil fn)))

(deftest %cal-values
  (flet ((row (f) (mapcar f (list #\< #\& #\a #\Nul (code-char 255) (code-char 65535)))))
    (list (row #'%cal-type) (row #'%cal-type2) (row #'%cal-short) (row #'%cal-plain)
          (mapcar #'%cal-let (list "<" "&" "a"))
          (handler-case (%cal-type 5) (type-error () :type-error))
          (handler-case (%cal-short :eof) (type-error () :type-error))))
  ((t t nil nil nil nil) (t t nil nil nil nil) (t t nil nil nil nil) (t t nil nil nil nil)
   (t t nil) :type-error :type-error))

(deftest-emitting-only %cal-sil-reads-the-code
  (flet ((raw (fn) (and (search "Runtime.CharCodeOfL" (%cal-sil fn)) t))
         (generic (fn) (and (search "Runtime.IsTrueCharEqCode" (%cal-sil fn)) t)))
    (list (raw #'%cal-type) (generic #'%cal-type)
          (raw #'%cal-type2) (generic #'%cal-type2)
          (raw #'%cal-short) (generic #'%cal-short)
          (generic #'%cal-let)))
  (t nil t nil t nil nil))
(setf dotcl:*save-sil* nil)
