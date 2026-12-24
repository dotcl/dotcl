;;; SLOT-VALUE, (SETF SLOT-VALUE), SLOT-BOUNDP and SLOT-EXISTS-P with a slot name that is not a literal keep their
;;; cache with the slot-name symbol.

(defclass scn-p () ((scn-a :initarg :a :initform 1) (scn-b :initarg :b :initform 2) (scn-c)))
(defclass scn-q () ((scn-c :initform 30) (scn-b :initform 20) (scn-a :initform 10) (scn-d :initform 40)))
(defclass scn-s () ((scn-s1 :allocation :class :initform 7) (scn-a :initform 5)))

(defvar *scn-names* '(scn-a scn-b scn-c))
(defun scn-read (o) (mapcar (lambda (n) (if (slot-boundp o n) (slot-value o n) :unbound)) *scn-names*))
(defun scn-write (o v) (dolist (n *scn-names*) (setf (slot-value o n) v)))
(defun scn-pushes () (dotcl::%slot-cache-pushes nil))

(deftest clos-slot-name-cell.values
  (let ((p (make-instance 'scn-p)) (q (make-instance 'scn-q)))
    (list (scn-read p) (scn-read q)
          (progn (scn-write p 9) (scn-read p))
          (mapcar (lambda (n) (slot-exists-p p n)) '(scn-a scn-d scn-s1))
          (mapcar (lambda (n) (slot-exists-p q n)) '(scn-a scn-d scn-s1))
          (let ((s (make-instance 'scn-s))) (list (slot-value s 'scn-s1) (slot-boundp s 'scn-s1) (slot-exists-p s 'scn-s1)))
          (let ((n 'scn-a)) (slot-makunbound p n) (list (slot-boundp p n) (slot-exists-p p n)))))
  ((1 2 :unbound) (10 20 30) (9 9 9) (t nil nil) (t t nil) (7 t t) (nil t)))

(deftest clos-slot-name-cell.missing-slot-goes-to-slot-missing
  (let ((p (make-instance 'scn-p)) (n 'scn-nothing))
    (list (handler-case (slot-value p n) (error () :error))
          (handler-case (slot-boundp p n) (error () :error))
          (slot-exists-p p n)
          (handler-case (setf (slot-value p n) 1) (error () :error))
          (handler-case (slot-value 3 'scn-a) (error () :error))))
  (:error :error nil :error :error))

(defclass scn-pp () ((scn-pa :initform 1) (scn-pb :initform 2)))
(defclass scn-qq () ((scn-pb :initform 20) (scn-pa :initform 10)))
(defvar *scn-pnames* (quote (scn-pa scn-pb)))
(defun scn-pread (o) (mapcar (lambda (n) (slot-value o n)) *scn-pnames*))
(defun scn-pwrite (o v) (dolist (n *scn-pnames*) (setf (slot-value o n) v)))

(deftest-emitting-only clos-slot-name-cell.one-push-per-symbol-and-class
  (let ((objs (list (make-instance (quote scn-pp)) (make-instance (quote scn-qq)))) before)
    (setq before (scn-pushes))
    (dotimes (i 500)
      (dolist (o objs) (scn-pread o) (scn-pwrite o 3) (dolist (n *scn-pnames*) (slot-exists-p o n) (slot-boundp o n))))
    (- (scn-pushes) before))
  4)

(deftest clos-slot-name-cell.class-redefined-after-warmup
  (let ((p (make-instance 'scn-p)))
    (dotimes (i 10) (scn-read p))
    (defclass scn-p () ((pad) (scn-c :initform 3) (scn-b :initarg :b :initform 2) (scn-a :initarg :a :initform 1)))
    (list (scn-read p) (scn-read (make-instance 'scn-p))))
  ((1 2 :unbound) (1 2 3)))

(defclass scn-meta (standard-class) ())
(defclass scn-m () ((scn-x :initarg :x :initform 1)) (:metaclass scn-meta))

(deftest clos-slot-name-cell.slot-value-using-class-is-consulted
  (let ((m (make-instance 'scn-m)) (n 'scn-x))
    (dotimes (i 10) (slot-value m n))
    (let ((before (slot-value m n)))
      (defmethod slot-value-using-class ((c scn-meta) o slot) (declare (ignore o slot)) :custom)
      (prog1 (list before (slot-value m n))
        (remove-method #'slot-value-using-class
                       (find-method #'slot-value-using-class nil (list (find-class 'scn-meta) t t))))))
  (1 :custom))

(define-condition scn-cond (error) ((scn-detail :initarg :detail :initform 1)))

(defun scn-exists (o n) (slot-exists-p o n))

(deftest clos-slot-name-cell.slot-exists-p-compiled-call-matches-the-function
  (let ((objs (list (make-instance 'scn-p) (make-condition 'scn-cond) (make-condition 'simple-error)
                    3 "s" nil))
        (names '(scn-a scn-detail format-control scn-nothing)))
    (let ((direct (mapcar (lambda (o) (mapcar (lambda (n) (scn-exists o n)) names)) objs))
          (via-function (mapcar (lambda (o) (mapcar (lambda (n) (funcall 'slot-exists-p o n)) names)) objs)))
      (list (equal direct via-function) (first direct) (second direct))))
  (t (t nil nil nil) (nil t nil nil)))

(defun scn-sil-of (form)
  (let ((dotcl:*save-sil* t))
    (eval `(defun scn-sil-probe (o n) (declare (ignorable o n)) ,form))
    (with-output-to-string (*standard-output*) (disassemble 'scn-sil-probe))))

(deftest clos-slot-name-cell.slot-exists-p-is-a-direct-runtime-call
  (let ((s (scn-sil-of '(slot-exists-p o n))))
    (if (null (search "; disassembly for" s))
        t
        (and (search "Runtime.SlotExistsForm" s) t)))
  t)
