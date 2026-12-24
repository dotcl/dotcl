;;; (SETF (SCHAR D I) (SCHAR S J)) and the same with CHAR: the character is copied as the code it is, with no
;;; character object made on the way. The result, the errors and the strings that are not plain simple
;;; strings are as they were.

(defun %ccf-copy-fused (d s n)
  (declare (type (simple-array character (*)) d) (type (simple-array character (*)) s) (fixnum n))
  (dotimes (i n) (setf (schar d i) (schar s i)))
  d)

(defun %ccf-copy-via-temp (d s n)
  (declare (type (simple-array character (*)) d) (type (simple-array character (*)) s) (fixnum n))
  (dotimes (i n) (let ((c (schar s i))) (setf (schar d i) c)))
  d)

(defun %ccf-copy-char (d s n)
  (dotimes (i n) (setf (char d i) (char s i)))
  d)

(defun %ccf-reverse-copy (d s n)
  (declare (type simple-string d s) (fixnum n))
  (dotimes (i n) (setf (schar d i) (schar s (- n 1 i))))
  d)

(defun %ccf-source (kind)
  (let ((codes '(97 233 #x3042 #xd800 #xdc00 65535 0 127 128 255 256 #xfffd)))
    (ecase kind
      (:simple (map 'string #'code-char codes))
      (:adjustable (make-array (length codes) :element-type 'character :adjustable t
                                              :initial-contents (map 'list #'code-char codes)))
      (:fill-pointer (make-array 20 :element-type 'character :fill-pointer (length codes)
                                    :initial-contents (append (map 'list #'code-char codes) (make-list 8 :initial-element #\z))))
      (:displaced (make-array (length codes) :element-type 'character
                                             :displaced-to (concatenate 'string "!!" (map 'string #'code-char codes))
                                             :displaced-index-offset 2)))))

(defun %ccf-codes (s) (map 'list #'char-code s))

(deftest char-copy-fusion.simple-strings
  (let* ((s (%ccf-source :simple)) (n (length s)))
    (list (equal (%ccf-codes (%ccf-copy-fused (make-string n) s n)) (%ccf-codes s))
          (equal (%ccf-codes (%ccf-copy-via-temp (make-string n) s n)) (%ccf-codes s))
          (equal (%ccf-codes (%ccf-copy-char (make-string n) s n)) (%ccf-codes s))
          (equal (%ccf-codes (%ccf-reverse-copy (make-string n) s n)) (reverse (%ccf-codes s)))))
  (t t t t))

(deftest char-copy-fusion.undeclared-and-other-string-kinds
  (let ((expected (%ccf-codes (%ccf-source :simple))))
    (list (equal (%ccf-codes (%ccf-copy-char (make-string 12) (%ccf-source :adjustable) 12)) expected)
          (equal (%ccf-codes (%ccf-copy-char (make-string 12) (%ccf-source :fill-pointer) 12)) expected)
          (equal (%ccf-codes (%ccf-copy-char (make-string 12) (%ccf-source :displaced) 12)) expected)
          (equal (%ccf-codes (%ccf-copy-char (make-string 12) (coerce (subseq "abcdefghijkl" 0 12) 'base-string) 12))
                 (%ccf-codes "abcdefghijkl"))))
  (t t t t))

(deftest char-copy-fusion.errors
  (let ((s (make-string 4 :initial-element #\a)) (d (make-string 4 :initial-element #\b)))
    (list (handler-case (progn (%ccf-copy-char d s 5) :no-error) (error () :error))
          (handler-case (progn (%ccf-copy-char (make-string 3) s 4) :no-error) (error () :error))
          (handler-case (progn (%ccf-copy-char d (make-string 2) 4) :no-error) (error () :error))
          (handler-case (%ccf-copy-char d 5 1) (error () :error))
          (handler-case (%ccf-copy-char 5 s 1) (error () :error))
          (%ccf-codes (%ccf-copy-char (make-string 0) (make-string 0) 0))))
  (:error :error :error :error :error nil))

(deftest char-copy-fusion.value-of-the-setf
  (let ((s (make-string 3 :initial-element #\x)) (d (make-string 3)))
    (list (char-code (setf (schar d 1) (schar s 2)))
          (char-code (let ((s2 (make-string 2 :initial-element (code-char 1000)))) (setf (char d 0) (char s2 1))))
          (%ccf-codes d)))
  (120 1000 (1000 120 0)))

(defun %ccf-sil-of (name)
  (let ((dotcl:*save-sil* t))
    (eval `(defun ,name (d s n)
             (declare (type (simple-array character (*)) d s) (fixnum n) (optimize speed (safety 0)))
             (dotimes (i n) (setf (schar d i) (schar s i)))
             d))
    (with-output-to-string (*standard-output*) (disassemble name))))

(deftest char-copy-fusion.no-character-object-on-the-way
  (let ((s (%ccf-sil-of '%ccf-sil-probe)))
    ;; An interpreting or emit-free run keeps no SIL to read: nothing to look at there.
    (if (null (search "; disassembly for" s))
        t
        (null (search "Runtime.CharCodeOrMinus1" s))))
  t)
