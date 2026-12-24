;;; ENSURE-GENERIC-FUNCTION :DECLARATIONS reaches the generic function (GENERIC-FUNCTION-DECLARATIONS),
;;; for a new one and for an existing one; no :declarations leaves what was there.

(deftest ensure-generic-function-declarations.new
  (dotcl-mop:generic-function-declarations
   (ensure-generic-function '%egd-new :lambda-list '(a) :declarations '((optimize speed))))
  ((optimize speed)))

(deftest ensure-generic-function-declarations.existing
  (progn
    (ensure-generic-function '%egd-old :lambda-list '(a))
    (list (dotcl-mop:generic-function-declarations (fdefinition '%egd-old))
          (dotcl-mop:generic-function-declarations
           (ensure-generic-function '%egd-old :lambda-list '(a) :declarations '((optimize (safety 3)))))
          (dotcl-mop:generic-function-declarations
           (ensure-generic-function '%egd-old :lambda-list '(a)))))
  (nil ((optimize (safety 3))) ((optimize (safety 3)))))

(deftest ensure-generic-function-declarations.defgeneric-agrees
  (progn
    (eval '(defgeneric %egd-dg (a) (declare (optimize speed))))
    (dotcl-mop:generic-function-declarations (fdefinition '%egd-dg)))
  ((optimize speed)))
