;;; A string parameter declared through a DEFTYPE name (babel's SIMPLE-UNICODE-STRING, an alias of
;;; (SIMPLE-ARRAY UNICODE-CHAR (*)) with UNICODE-CHAR itself an alias of CHARACTER) takes the same hoisted
;;; element buffer as the spelled-out declaration: the SIL fetches the buffer once, and the stores go to it.

(setf dotcl:*save-sil* t)

(deftype %dtb-char () 'character)
(deftype %dtb-string () '(simple-array %dtb-char (*)))
(deftype %dtb-string-1 () '(simple-array character (*)))

(defun %dtb-fill (dest n)
  (declare (type %dtb-string dest) (fixnum n))
  (dotimes (i n) (setf (schar dest i) (code-char (+ 65 (mod i 26)))))
  dest)

(defun %dtb-fill-1 (dest n)
  (declare (type %dtb-string-1 dest) (fixnum n))
  (dotimes (i n) (setf (schar dest i) (code-char (+ 65 (mod i 26)))))
  dest)

(defun %dtb-fill-plain (dest n)
  (declare (type (simple-array character (*)) dest) (fixnum n))
  (dotimes (i n) (setf (schar dest i) (code-char (+ 65 (mod i 26)))))
  dest)

(deftest deftype-string-backing.values
  (list (%dtb-fill (make-string 5) 5) (%dtb-fill-1 (make-string 3) 3) (%dtb-fill-plain (make-string 30) 30))
  ("ABCDE" "ABC" "ABCDEFGHIJKLMNOPQRSTUVWXYZABCD"))

(deftest-compiled-only deftype-string-backing.buffer-is-hoisted
  (flet ((hoisted (f) (not (null (search "Runtime.BackingCharsChecked" (%flat-text (dotcl:function-sil f)))))))
    (list (hoisted #'%dtb-fill) (hoisted #'%dtb-fill-1) (hoisted #'%dtb-fill-plain)))
  (t t t))
