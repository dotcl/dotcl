;;; A store into a string whose char[] buffer the compiled code holds, MAKE-STRING's char[]-backed
;;; result, and a LET-bound MAKE-STRING taking the declaration it would be given by hand. Values,
;;; the errors a bad store signals, and the shapes that keep the per-element call.

(setf dotcl:*save-sil* t)

(defun %sbs-fill-code (cps n)
  (declare (type (simple-array (unsigned-byte 32) (*)) cps) (fixnum n))
  (let ((s (make-string n)) (j 0))
    (declare (fixnum j))
    (dotimes (k n)
      (let ((cp (aref cps k)))
        (declare (type (unsigned-byte 32) cp))
        (setf (schar s j) (code-char cp))
        (incf j)))
    s))

(defun %sbs-fill-char (s n c)
  (declare (type (simple-array character (*)) s) (fixnum n) (character c))
  (dotimes (k n) (setf (schar s k) c))
  s)

(defun %sbs-fill-literal (s n)
  (declare (type (simple-array character (*)) s) (fixnum n))
  (dotimes (k n) (setf (schar s k) #\z))
  s)

(defun %sbs-store-value (s)
  (declare (type (simple-array character (*)) s))
  (let ((v nil))
    (dotimes (k 2) (setq v (setf (schar s k) (code-char (+ 65 k)))))
    (list v (char s 0) (char s 1))))

(defun %sbs-reassigned (n)
  (let ((s (make-string n)))
    (setq s (make-array n :element-type 'character :adjustable t :fill-pointer n))
    (dotimes (k n) (setf (char s k) #\q))
    (list (length s) (char s 0))))

(defun %sbs-closure-assigned (n)
  (let ((s (make-string n)))
    (let ((f (lambda (x) (setq s x))))
      (funcall f (make-array n :element-type 'character :adjustable t :fill-pointer n)))
    (dotimes (k n) (setf (char s k) #\w))
    (list (length s) (char s 0))))

(defun %sbs-let-made (n)
  (let ((s (make-string n :initial-element #\-)))
    (dotimes (k n) (when (evenp k) (setf (schar s k) #\+)))
    s))

(deftest-compiled-only string-backing-store.typed-store
  (flet ((has (fn) (search "STELEM-U2" (%flat-text (dotcl:function-sil fn)))))
    (list (not (null (has #'%sbs-fill-code)))
          (not (null (has #'%sbs-fill-char)))
          (not (null (has #'%sbs-fill-literal)))
          (not (null (has #'%sbs-let-made)))))
  (t t t t))

(deftest-compiled-only string-backing-store.make-string-does-not-copy-itself
  (progn (%sbs-let-made 100000)
         (< (min-allocated-bytes (lambda () (%sbs-let-made 100000))) 300000))
  t)

(deftest string-backing-store.values
  (let ((cps (make-array 5 :element-type '(unsigned-byte 32) :initial-contents '(104 105 233 12354 65535))))
    (list (map 'list #'char-code (%sbs-fill-code cps 5))
          (%sbs-fill-char (make-string 4) 4 #\x)
          (%sbs-fill-literal (copy-seq "abcd") 4)
          (%sbs-store-value (make-string 2))
          (%sbs-let-made 5)
          (%sbs-reassigned 3)
          (%sbs-closure-assigned 3)
          (map 'list #'char-code (make-string 3))
          (make-string 3 :initial-element #\a)))
  ((104 105 233 12354 65535) "xxxx" "zzzz" (#\B #\A #\B) "+-+-+" (3 #\q) (3 #\w)
   (0 0 0) "aaa"))

(deftest string-backing-store.errors
  (let ((big (make-array 1 :element-type '(unsigned-byte 32) :initial-contents '(70000))))
    (list (handler-case (progn (%sbs-fill-code big 1) :stored) (type-error () :type-error))
          (handler-case (%sbs-fill-char (make-string 2) 3 #\a) (error () :error))
          (handler-case (%sbs-fill-literal (make-string 2) 3) (error () :error))
          (handler-case (%sbs-fill-literal (make-array 2 :element-type 'character :adjustable t) 2)
            (type-error () :type-error))))
  (:type-error :error :error :type-error))

;; A LET whose other bindings are bare symbols or have no init is left alone by the rewrite.
(defun %sbs-bare-bindings (n)
  (let ((s (make-string n)) bare (also nil))
    (dotimes (k n) (setf (schar s k) #\m))
    (list s bare also)))

(deftest string-backing-store.bare-and-uninitialised-bindings
  (%sbs-bare-bindings 3)
  ("mmm" nil nil))
