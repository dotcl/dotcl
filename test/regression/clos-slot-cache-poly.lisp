;;; Accessor, SLOT-VALUE and (SETF SLOT-VALUE) call sites that see instances of several classes.

(defclass scp-a () ((name :initarg :name :accessor scp-name) (a-only :initarg :a-only :initform 0)))
(defclass scp-b (scp-a) ((b1 :initform 1) (b2 :initform 2)))
(defclass scp-c () ((c1 :initform 1) (name :initarg :name :accessor scp-c-name)))
(defclass scp-d (scp-b scp-c) ((d1 :initform 4)))
(defclass scp-e () ((name :initarg :name :reader scp-e-name)))
(defgeneric scp-name2 (o))
(defmethod scp-name2 ((o scp-a)) (slot-value o 'name))

(defvar *scp-objs*
  (list (make-instance 'scp-a :name 1) (make-instance 'scp-b :name 2)
        (make-instance 'scp-c :name 3) (make-instance 'scp-d :name 4)))

(defun scp-read-sum (objs)
  (let ((s 0)) (dolist (o objs s) (incf s (slot-value o 'name)))))

(defun scp-write-all (objs v)
  (dolist (o objs) (setf (slot-value o 'name) v)))

(defun scp-acc-sum (objs)
  (let ((s 0)) (dolist (o objs s) (incf s (scp-name o)))))

(defun scp-setf-acc (objs v)
  (dolist (o objs) (setf (scp-name o) v)))

(defun scp-pushes () (dotcl::%slot-cache-pushes nil))

(deftest-emitting-only clos-slot-cache-poly.slot-value-site-pushes-once-per-class
  (let ((before (scp-pushes)))
    (dotimes (i 200) (scp-read-sum *scp-objs*))
    (list (scp-read-sum *scp-objs*) (- (scp-pushes) before)))
  (10 4))

(deftest-emitting-only clos-slot-cache-poly.setf-slot-value-site-pushes-once-per-class
  (let ((before (scp-pushes)))
    (dotimes (i 200) (scp-write-all *scp-objs* 7))
    (let ((r (list (scp-read-sum *scp-objs*) (- (scp-pushes) before))))
      (scp-write-all *scp-objs* 0)
      (setf (slot-value (first *scp-objs*) 'name) 1
            (slot-value (second *scp-objs*) 'name) 2
            (slot-value (third *scp-objs*) 'name) 3
            (slot-value (fourth *scp-objs*) 'name) 4)
      r))
  (28 4))

(deftest-emitting-only clos-slot-cache-poly.reader-site-pushes-once-per-class
  (let ((objs (list (first *scp-objs*) (second *scp-objs*) (fourth *scp-objs*))) before)
    (setq before (scp-pushes))
    (dotimes (i 200) (scp-acc-sum objs))
    (list (scp-acc-sum objs) (- (scp-pushes) before)))
  (7 3))

(deftest-emitting-only clos-slot-cache-poly.writer-site-pushes-once-per-class
  (let ((objs (list (first *scp-objs*) (second *scp-objs*))) before)
    (setq before (scp-pushes))
    (dotimes (i 200) (scp-setf-acc objs 9))
    (let ((r (list (scp-acc-sum objs) (- (scp-pushes) before))))
      (setf (scp-name (first objs)) 1 (scp-name (second objs)) 2)
      r))
  (18 2))

(deftest clos-slot-cache-poly.five-classes-in-one-site
  (let ((objs (append *scp-objs* (list (make-instance 'scp-e :name 5)))))
    (dotimes (i 50) (scp-read-sum objs))
    (list (scp-read-sum objs)
          (progn (scp-write-all objs 3) (scp-read-sum objs))
          (progn (setf (slot-value (first objs) 'name) 1
                       (slot-value (second objs) 'name) 2
                       (slot-value (third objs) 'name) 3
                       (slot-value (fourth objs) 'name) 4)
                 (scp-read-sum (subseq objs 0 4)))))
  (15 15 10))

(deftest clos-slot-cache-poly.method-added-after-warmup
  (let ((objs (list (first *scp-objs*) (second *scp-objs*))))
    (dotimes (i 20) (scp-acc-sum objs))
    (defmethod scp-name :around ((o scp-b)) (* 10 (call-next-method)))
    (prog1 (list (scp-acc-sum objs) (scp-acc-sum objs))
      (remove-method #'scp-name (find-method #'scp-name '(:around) (list (find-class 'scp-b))))))
  (21 21))

(deftest clos-slot-cache-poly.method-removed-restores-values
  (list (scp-acc-sum (list (first *scp-objs*) (second *scp-objs*)))) 
  (3))

(defclass scp-r () ((x :initarg :x :accessor scp-rx)))
(defclass scp-r2 (scp-r) ((y :initform 5)))

(deftest clos-slot-cache-poly.class-redefined-after-warmup
  (let ((objs (list (make-instance 'scp-r :x 1) (make-instance 'scp-r2 :x 2))))
    (dotimes (i 20) (dolist (o objs) (scp-rx o) (slot-value o 'x)))
    (defclass scp-r () ((pad :initform 100) (x :initarg :x :accessor scp-rx)))
    (list (mapcar #'scp-rx objs)
          (let ((s 0)) (dolist (o objs s) (incf s (slot-value o 'x))))
          (progn (dolist (o objs) (setf (scp-rx o) 8) (setf (slot-value o 'x) (1+ (slot-value o 'x))))
                 (mapcar #'scp-rx objs))))
  ((1 2) 3 (9 9)))

(defclass scp-u () ((v :accessor scp-uv :initarg :v)))
(defclass scp-u2 (scp-u) ())

(deftest clos-slot-cache-poly.unbound-slot-in-an-older-entry
  (let ((objs (list (make-instance 'scp-u :v 1) (make-instance 'scp-u2 :v 2)))
        (bad (make-instance 'scp-u2)))
    (dotimes (i 20) (dolist (o objs) (scp-uv o) (slot-value o 'v)))
    (list (mapcar #'scp-uv objs)
          (handler-case (scp-uv bad) (unbound-slot () :unbound))
          (handler-case (slot-value bad 'v) (unbound-slot () :unbound))
          (mapcar #'scp-uv objs)))
  ((1 2) :unbound :unbound (1 2)))

(deftest clos-slot-cache-poly.slot-in-different-positions-and-a-generic-function-site
  (let ((objs *scp-objs*))
    (dotimes (i 20) (dolist (o (list (first objs) (second objs) (fourth objs))) (scp-name2 o)))
    (list (mapcar #'scp-name2 (list (first objs) (second objs) (fourth objs)))
          (mapcar (lambda (o) (slot-value o 'name)) objs)
          (scp-c-name (fourth objs))))
  ((1 2 4) (1 2 3 4) 4))
