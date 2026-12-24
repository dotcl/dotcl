;;; A string made by (MAKE-STRING n) in a LET whose variable the body declares a simple string of CHARACTER is
;;; filled through the hoisted char[] buffer like an undeclared one (it used to take the generic store, four
;;; times slower): the strings come out right, and a variable that is assigned or closed over still works.

(defun %msd-fill-declared (n)
  (let ((s (make-string n)))
    (declare (type (simple-array character (*)) s))
    (dotimes (i n) (setf (schar s i) (code-char (+ 32 (mod (* i 7) 200)))))
    s))

(defun %msd-fill-undeclared (n)
  (let ((s (make-string n)))
    (dotimes (i n) (setf (schar s i) (code-char (+ 32 (mod (* i 7) 200)))))
    s))

(defun %msd-simple-string (n)
  (let ((s (make-string n)))
    (declare (type simple-string s))
    (dotimes (i n) (setf (schar s i) (if (evenp i) #\a #\b)))
    s))

(defun %msd-assigned (n)
  (let ((s (make-string n)))
    (declare (type (simple-array character (*)) s))
    (dotimes (i n) (setf (schar s i) #\x))
    (setq s (concatenate 'simple-string s "!"))
    s))

(defun %msd-closure (n)
  (let ((s (make-string n)))
    (declare (type (simple-array character (*)) s))
    (let ((f (lambda (i c) (setf (schar s i) c))))
      (dotimes (i n) (funcall f i (code-char (+ 65 (mod i 26))))))
    s))

(defun %msd-initial-element (n)
  (let ((s (make-string n :initial-element #\z)))
    (declare (type (simple-array character (*)) s))
    (setf (schar s 0) #\A)
    s))

(deftest make-string-declared.values
  (list (equal (%msd-fill-declared 300) (%msd-fill-undeclared 300))
        (%msd-fill-declared 0)
        (%msd-simple-string 5)
        (%msd-assigned 3)
        (%msd-closure 30)
        (%msd-initial-element 4)
        (length (%msd-fill-declared 100000)))
  (t "" "ababa" "xxx!" "ABCDEFGHIJKLMNOPQRSTUVWXYZABCD" "Azzz" 100000))

(defun %msd-sil-of (name)
  (let ((dotcl:*save-sil* t))
    (eval `(defun ,name (n)
             (declare (fixnum n) (optimize speed (safety 0)))
             (let ((s (make-string n)))
               (declare (type (simple-array character (*)) s))
               (dotimes (i n) (setf (schar s i) (code-char (+ 32 (logand i 63)))))
               s)))
    (with-output-to-string (*standard-output*) (disassemble name))))

(deftest make-string-declared.string-is-made-char-backed
  (let ((s (%msd-sil-of '%msd-sil-probe)))
    ;; An interpreting or emit-free run keeps no SIL to read: nothing to look at there.
    (if (null (search "; disassembly for" s))
        (list t t)
        (list (and (search "Runtime.BackingChars" s) t)
              (and (search "Runtime.MakeStringChars" s) t))))
  (t t))

;;; A string that is only read, declared a simple string, is made char[]-backed too: the loop that reads it has
;;; its buffer, instead of the whole function taking the arm for a string with none.
(defun %msd-read-only (n)
  (let ((s (make-string n :initial-element #\k)) (acc 0))
    (declare (type (simple-array character (*)) s) (fixnum acc))
    (dotimes (i n) (incf acc (char-code (schar s i))))
    acc))

(deftest make-string-declared.read-only-values
  (list (%msd-read-only 0) (%msd-read-only 10) (%msd-read-only 1000))
  (0 1070 107000))

(defun %msd-sil-of-read-only (name)
  (let ((dotcl:*save-sil* t))
    (eval `(defun ,name (n)
             (declare (fixnum n) (optimize speed (safety 0)))
             (let ((s (make-string n :initial-element #\k)) (acc 0))
               (declare (type (simple-array character (*)) s) (fixnum acc))
               (dotimes (i n) (incf acc (char-code (schar s i))))
               acc)))
    (with-output-to-string (*standard-output*) (disassemble name))))

(deftest make-string-declared.read-only-string-is-made-char-backed
  (let ((s (%msd-sil-of-read-only '%msd-sil-probe-2)))
    (if (null (search "; disassembly for" s))
        t
        (and (search "Runtime.MakeStringChars" s) t)))
  t)
