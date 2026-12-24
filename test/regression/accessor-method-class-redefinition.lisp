;;; Redefining a class whose metaclass names its own accessor method class
;;; removes the readers and writers the new definition leaves out, and leaves
;;; exactly one method for those it keeps.

(defclass %amcr-reader (dotcl-mop:standard-reader-method) ())
(defclass %amcr-writer (dotcl-mop:standard-writer-method) ())
(defclass %amcr-meta (standard-class) ())
(defmethod dotcl-mop:validate-superclass ((a %amcr-meta) (b standard-class)) t)
(defmethod dotcl-mop:reader-method-class ((c %amcr-meta) slotd &rest initargs)
  (declare (ignore slotd initargs))
  (find-class '%amcr-reader))
(defmethod dotcl-mop:writer-method-class ((c %amcr-meta) slotd &rest initargs)
  (declare (ignore slotd initargs))
  (find-class '%amcr-writer))

(defun %amcr-count (name)
  (length (dotcl-mop:generic-function-methods (fdefinition name))))

(defun %amcr-kinds (name)
  (mapcar (lambda (m) (symbol-name (type-of m)))
          (dotcl-mop:generic-function-methods (fdefinition name))))

(defun %amcr-define (name slots)
  (eval `(defclass ,name () ,slots (:metaclass %amcr-meta))))

(deftest accessor-method-class-redefinition.reader-dropped
  (progn
    (%amcr-define '%amcr-a '((v :initform 1 :reader %amcr-a-v)))
    (list (%amcr-kinds '%amcr-a-v)
          (progn (%amcr-define '%amcr-a '((v :initform 1)))
                 (%amcr-count '%amcr-a-v))
          (handler-case (funcall '%amcr-a-v (make-instance '%amcr-a))
            (error () :no-method))))
  (("%AMCR-READER") 0 :no-method))

(deftest accessor-method-class-redefinition.slot-dropped
  (progn
    (%amcr-define '%amcr-b '((v :initform 1 :reader %amcr-b-v)))
    (%amcr-define '%amcr-b '())
    (%amcr-count '%amcr-b-v))
  0)

(deftest accessor-method-class-redefinition.writer-and-accessor-dropped
  (progn
    (%amcr-define '%amcr-c '((v :writer %amcr-c-set) (w :accessor %amcr-c-w)))
    (list (list (%amcr-kinds '%amcr-c-set)
                (%amcr-kinds '%amcr-c-w)
                (%amcr-kinds '(setf %amcr-c-w)))
          (progn (%amcr-define '%amcr-c '((v) (w)))
                 (list (%amcr-count '%amcr-c-set)
                       (%amcr-count '%amcr-c-w)
                       (%amcr-count '(setf %amcr-c-w))))))
  ((("%AMCR-WRITER") ("%AMCR-READER") ("%AMCR-WRITER")) (0 0 0)))

(deftest accessor-method-class-redefinition.kept-then-dropped
  (flet ((counts () (list (%amcr-count '%amcr-d-v) (%amcr-count '(setf %amcr-d-v)))))
    (%amcr-define '%amcr-d '((v :accessor %amcr-d-v)))
    (list (counts)
          (progn (%amcr-define '%amcr-d '((v :accessor %amcr-d-v))) (counts))
          (progn (%amcr-define '%amcr-d '((v :accessor %amcr-d-v))) (counts))
          (let ((object (make-instance '%amcr-d)))
            (setf (%amcr-d-v object) 5)
            (%amcr-d-v object))
          (progn (%amcr-define '%amcr-d '((v))) (counts))))
  ((1 1) (1 1) (1 1) 5 (0 0)))

;; A reader that stays is the method the new definition made, not the old one put back.
(deftest accessor-method-class-redefinition.kept-reader-is-new
  (flet ((the-method () (first (dotcl-mop:generic-function-methods (fdefinition '%amcr-g-v)))))
    (%amcr-define '%amcr-g '((v :initform 1 :reader %amcr-g-v)))
    (let ((first-method (the-method)))
      (%amcr-define '%amcr-g '((v :initform 1 :reader %amcr-g-v)))
      (list (eq first-method (the-method))
            (%amcr-kinds '%amcr-g-v)
            (funcall '%amcr-g-v (make-instance '%amcr-g)))))
  (nil ("%AMCR-READER") 1))

(deftest accessor-method-class-redefinition.other-class-keeps-its-reader
  (progn
    (%amcr-define '%amcr-e '((v :initform :e :reader %amcr-shared)))
    (%amcr-define '%amcr-f '((v :initform :f :reader %amcr-shared)))
    (%amcr-define '%amcr-e '((v :initform :e)))
    (list (%amcr-count '%amcr-shared)
          (funcall '%amcr-shared (make-instance '%amcr-f))
          (handler-case (funcall '%amcr-shared (make-instance '%amcr-e))
            (error () :no-method))))
  (1 :f :no-method))
