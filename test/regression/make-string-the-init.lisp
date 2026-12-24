;;; A string made by (THE (SIMPLE-ARRAY CHARACTER (*)) (MAKE-STRING n)) is filled through the hoisted char[]
;;; buffer like one made by (MAKE-STRING n) with the type declared: the THE costs nothing.

(defun %mst-fill-the (n)
  (let ((s (the (simple-array character (*)) (make-string n))))
    (dotimes (i n) (setf (schar s i) (code-char (+ 32 (mod (* i 7) 200)))))
    s))

(defun %mst-fill-plain (n)
  (let ((s (make-string n)))
    (dotimes (i n) (setf (schar s i) (code-char (+ 32 (mod (* i 7) 200)))))
    s))

(defun %mst-the-simple-string (n)
  (let ((s (the simple-string (make-string n :initial-element #\q))))
    (setf (schar s 0) #\A)
    s))

(defun %mst-the-not-stored (n)
  (let ((s (the (simple-array character (*)) (make-string n :initial-element #\z))))
    (length s)))

(defun %mst-assigned (n)
  (let ((s (the (simple-array character (*)) (make-string n :initial-element #\a))))
    (setf (schar s 0) #\b)
    (setq s (concatenate 'simple-string s "!"))
    s))

(deftest make-string-the-init.values
  (list (equal (%mst-fill-the 300) (%mst-fill-plain 300))
        (%mst-fill-the 0)
        (%mst-the-simple-string 3)
        (%mst-the-not-stored 7)
        (%mst-assigned 2))
  (t "" "Aqq" 7 "ba!"))

(defun %mst-sil-of (name)
  (let ((dotcl:*save-sil* t))
    (eval `(defun ,name (n)
             (declare (fixnum n) (optimize speed (safety 0)))
             (let ((s (the (simple-array character (*)) (make-string n))))
               (dotimes (i n) (setf (schar s i) (code-char (+ 32 (logand i 63)))))
               s)))
    (with-output-to-string (*standard-output*) (disassemble name))))

(deftest make-string-the-init.string-is-made-char-backed
  (let ((s (%mst-sil-of '%mst-sil-probe)))
    ;; An interpreting or emit-free run keeps no SIL to read: nothing to look at there.
    (if (null (search "; disassembly for" s))
        t
        (and (search "Runtime.MakeStringChars" s) t)))
  t)
