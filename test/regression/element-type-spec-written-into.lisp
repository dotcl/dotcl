;;; The element type of a list specifier is remembered per cons.  A specifier
;;; built with LIST can be written into afterwards, and the answer must follow.

(defun etsw-answers (s)
  (list (typep (make-array 1 :element-type '(unsigned-byte 8)) s)
        (typep (make-array 1 :element-type '(unsigned-byte 16)) s)))

(defun etsw-before-after (make wrap mutate fn)
  (let* ((e (funcall make))
         (s (funcall wrap e)))
    (funcall fn e s)
    (let ((before (funcall fn e s)))
      (funcall mutate e)
      (list before (funcall fn e s)))))

(defun etsw-byte8 () (list 'unsigned-byte 8))
(defun etsw-widen (e) (setf (second e) 16))
(defun etsw-vector (e) (list 'vector e))

(deftest element-type-spec-written-into.typep-vector
    (etsw-before-after #'etsw-byte8 #'etsw-vector #'etsw-widen
                       (lambda (e s) (declare (ignore e)) (etsw-answers s)))
  ((t nil) (nil t)))
(deftest element-type-spec-written-into.typep-array
    (etsw-before-after #'etsw-byte8 (lambda (e) (list 'array e)) #'etsw-widen
                       (lambda (e s) (declare (ignore e)) (etsw-answers s)))
  ((t nil) (nil t)))
(deftest element-type-spec-written-into.nconc
    (etsw-before-after (lambda () (list 'integer 0)) #'etsw-vector
                       (lambda (e) (nconc e (list 255)))
                       (lambda (e s) (declare (ignore e)) (etsw-answers s)))
  ((nil nil) (t nil)))
(deftest element-type-spec-written-into.nested-bound
    (etsw-before-after (lambda () (list 'integer 0 (list 256))) #'etsw-vector
                       (lambda (e) (setf (car (third e)) 65536))
                       (lambda (e s) (declare (ignore e)) (etsw-answers s)))
  ((t nil) (nil t)))
(deftest element-type-spec-written-into.upgraded
    (etsw-before-after #'etsw-byte8 #'identity #'etsw-widen
                       (lambda (e s)
                         (declare (ignore s))
                         (upgraded-array-element-type e)))
  ((unsigned-byte 8) (unsigned-byte 16)))
(deftest element-type-spec-written-into.coerce
    (etsw-before-after #'etsw-byte8 #'etsw-vector #'etsw-widen
                       (lambda (e s)
                         (declare (ignore e))
                         (array-element-type (coerce (list 1) s))))
  ((unsigned-byte 8) (unsigned-byte 16)))
(deftest element-type-spec-written-into.sequence-results
    (etsw-before-after #'etsw-byte8 #'etsw-vector #'etsw-widen
                       (lambda (e s)
                         (declare (ignore e))
                         (mapcar #'array-element-type
                                 (list (make-sequence s 1 :initial-element 1)
                                       (concatenate s (list 1))
                                       (map s #'identity (list 1))
                                       (merge s (list 1) (list 2) #'<)))))
  (((unsigned-byte 8) (unsigned-byte 8) (unsigned-byte 8) (unsigned-byte 8))
   ((unsigned-byte 16) (unsigned-byte 16) (unsigned-byte 16) (unsigned-byte 16))))
(deftest element-type-spec-written-into.adjust-array
    (etsw-before-after #'etsw-byte8 #'identity #'etsw-widen
                       (lambda (e s)
                         (declare (ignore s))
                         (handler-case
                             (array-element-type
                              (adjust-array (make-array 1 :element-type e
                                                          :adjustable t)
                                            2 :element-type e))
                           (error () :error))))
  ((unsigned-byte 8) (unsigned-byte 16)))
