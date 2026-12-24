;;; A string-typed variable whose element type is a DEFTYPE alias of CHARACTER ((simple-array rune (*)) with
;;; (deftype rune () 'character), as closure-common and cxml have it) reads its characters as a string does:
;;; (+ 1 (char-code (aref s i))) takes the typed CHAR-CODE entry (Runtime.CharCodeAtL), no character is built.

(setf dotcl:*save-sil* t)

(deftype %sae-rune () 'character)
(deftype %sae-rune2 () '%sae-rune)
(deftype %sae-small () 'fixnum)

(defun %sae-sa (s i) (declare (type (simple-array %sae-rune (*)) s) (type fixnum i)) (+ 1 (char-code (aref s i))))
(defun %sae-sa2 (s i) (declare (type (simple-array %sae-rune2 (*)) s) (type fixnum i)) (+ 1 (char-code (aref s i))))
(defun %sae-vec (s i) (declare (type (vector %sae-rune) s) (type fixnum i)) (+ 1 (char-code (aref s i))))
(defun %sae-arr (s i) (declare (type (array %sae-rune (*)) s) (type fixnum i)) (+ 1 (char-code (aref s i))))
(defun %sae-plain (s i) (declare (type (simple-array character (*)) s) (type fixnum i)) (+ 1 (char-code (aref s i))))
(defun %sae-fix (s i) (declare (type (simple-array %sae-small (*)) s) (type fixnum i)) (+ 1 (aref s i)))
(defun %sae-sil (fn) (%flat-text (dotcl:function-sil fn)))

(deftest %sae-values
  (let ((s (make-array 3 :element-type 'character :initial-contents "a<é"))
        (v (make-array 3 :element-type 'fixnum :initial-contents '(5 6 7))))
    (list (list (%sae-sa s 0) (%sae-sa s 1) (%sae-sa s 2))
          (list (%sae-sa2 s 1) (%sae-vec s 1) (%sae-arr s 1) (%sae-plain s 1))
          (%sae-fix v 2)
          (handler-case (%sae-sa v 0) (type-error () :type-error) (error () :error))))
  ((98 61 234) (61 61 61 61) 8 :type-error))

(deftest-emitting-only %sae-sil-typed-entry
  (flet ((typed (fn) (and (search "Runtime.CharCodeAtL" (%sae-sil fn)) t)))
    (list (typed #'%sae-sa) (typed #'%sae-sa2) (typed #'%sae-vec) (typed #'%sae-arr) (typed #'%sae-plain)
          (typed #'%sae-fix)))
  (t t t t t nil))

;; The alias is read when the function is compiled: redefined to another type, a later function sees that type.
(deftype %sae-moving () 'character)
(defun %sae-before (s i) (declare (type (simple-array %sae-moving (*)) s) (type fixnum i)) (+ 1 (char-code (aref s i))))
(deftype %sae-moving () 'fixnum)
(defun %sae-after (s i) (declare (type (simple-array %sae-moving (*)) s) (type fixnum i)) (+ 1 (aref s i)))

(deftest-emitting-only %sae-redefined-alias
  (list (%sae-before (make-array 1 :element-type 'character :initial-element #\b) 0)
        (%sae-after (make-array 1 :element-type 'fixnum :initial-element 41) 0)
        (and (search "Runtime.CharCodeAtL" (%sae-sil #'%sae-before)) t)
        (and (search "Runtime.CharCodeAtL" (%sae-sil #'%sae-after)) t))
  (99 42 t nil))
(setf dotcl:*save-sil* nil)
