;;; Method combination objects: one object per combination name and EQUAL options, shared between generic functions
;;; and with FIND-METHOD-COMBINATION, and instances of METAOBJECT (the expected values are SBCL's).

(defgeneric mco-ga (x)) (defgeneric mco-gb (x))
(defmethod mco-ga ((x t)) 1) (defmethod mco-gb ((x t)) 3)
(defgeneric mco-plus (x) (:method-combination +))
(defmethod mco-plus + ((x integer)) 10) (defmethod mco-plus + ((x number)) 1)
(defgeneric mco-plus2 (x) (:method-combination +))
(defmethod mco-plus2 + ((x t)) 5)
(defgeneric mco-app (x) (:method-combination append))
(defmethod mco-app append ((x t)) (list 1)) (defmethod mco-app append ((x integer)) (list 2))
(define-method-combination mco-short :operator list :identity-with-one-argument nil)
(defgeneric mco-gshort (x) (:method-combination mco-short))
(defmethod mco-gshort mco-short ((x t)) 1) (defmethod mco-gshort mco-short ((x integer)) 2)
(define-method-combination mco-long (&optional (order :most-specific-first))
  ((methods *)) `(list ,@(mapcar (lambda (m) `(call-method ,m)) methods)))
(defgeneric mco-glong (x) (:method-combination mco-long))
(defmethod mco-glong ((x t)) 1)

(defun mco-of (g) (dotcl-mop:generic-function-method-combination g))
(defun mco-find (g name options) (dotcl-mop:find-method-combination g name options))

(deftest method-combination-objects.shared-standard
  (list (eq (mco-of #'mco-ga) (mco-of #'mco-gb))
        (eq (mco-find #'mco-ga 'standard nil) (mco-find #'mco-gb 'standard nil))
        (eq (mco-find #'mco-ga 'standard nil) (mco-of #'mco-ga)))
  (t t t))

(deftest method-combination-objects.shared-named
  (list (eq (mco-of #'mco-plus) (mco-of #'mco-plus2))
        (eq (mco-find #'mco-ga '+ nil) (mco-of #'mco-plus))
        (eq (mco-of #'mco-gshort) (mco-find #'mco-ga 'mco-short nil)))
  (t t t))

(deftest method-combination-objects.not-shared-when-different
  (list (eq (mco-of #'mco-plus) (mco-of #'mco-app))
        (eq (mco-of #'mco-ga) (mco-of #'mco-plus))
        (eq (mco-of #'mco-gshort) (mco-of #'mco-glong))
        (eq (mco-find #'mco-ga '+ '(:most-specific-first)) (mco-find #'mco-ga '+ '(:most-specific-last))))
  (nil nil nil nil))

(deftest method-combination-objects.options-compared-with-equal
  (list (eq (mco-find #'mco-ga '+ (list :most-specific-first)) (mco-find #'mco-gb '+ (list :most-specific-first)))
        (dotcl-mop:method-combination-options (mco-find #'mco-ga '+ '(:most-specific-last)))
        (eq (mco-find #'mco-ga '+ '((a b))) (mco-find #'mco-ga '+ (list (list 'a 'b)))))
  (t (:most-specific-last) t))

(deftest method-combination-objects.metaobject
  (list (typep (mco-of #'mco-ga) 'dotcl-mop:metaobject)
        (typep (mco-find #'mco-ga 'standard nil) 'dotcl-mop:metaobject)
        (typep (mco-of #'mco-glong) 'dotcl-mop:metaobject)
        (typep (mco-of #'mco-ga) 'method-combination)
        (typep (mco-of #'mco-ga) 'standard-object)
        (and (member (find-class 'dotcl-mop:metaobject)
                     (dotcl-mop:class-precedence-list (class-of (mco-of #'mco-ga)))) t))
  (t t t t t t))

(deftest method-combination-objects.names-and-dispatch
  (list (dotcl-mop:method-combination-name (mco-of #'mco-plus))
        (dotcl-mop:method-combination-name (mco-of #'mco-app))
        (dotcl-mop:method-combination-name (mco-of #'mco-gshort))
        (list (mco-ga 1) (mco-gb 2) (mco-plus 3) (mco-plus 3.5) (mco-plus2 1) (mco-app 5) (mco-gshort 4) (mco-glong 4)))
  (+ append mco-short (1 3 11 1 5 (2 1) (2 1) (1))))

(deftest method-combination-objects.unknown-name
  (mco-find #'mco-ga 'mco-no-such-combination nil)
  nil)

(deftest method-combination-objects.other-classes-unchanged
  (list (and (member (find-class 'dotcl-mop:metaobject) (dotcl-mop:class-precedence-list (find-class 'standard-class))) t)
        (and (member (find-class 'dotcl-mop:metaobject) (dotcl-mop:class-precedence-list (find-class 'integer))) t))
  (t nil))
