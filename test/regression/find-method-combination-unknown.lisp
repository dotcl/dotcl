;;; FIND-METHOD-COMBINATION answers NIL for a name that is no method combination (as SBCL does),
;;; and a method combination object for the standard, short-form and defined ones.

(defgeneric %fmc-gf (a))
(define-method-combination %fmc-mine () ((primary ())) `(call-method ,(first primary)))

(deftest find-method-combination-unknown.names
  (list (dotcl-mop:find-method-combination #'%fmc-gf '%fmc-no-such-combination nil)
        (not (null (dotcl-mop:find-method-combination #'%fmc-gf 'standard nil)))
        (not (null (dotcl-mop:find-method-combination #'%fmc-gf '+ nil)))
        (not (null (dotcl-mop:find-method-combination #'%fmc-gf 'progn '(:most-specific-last))))
        (not (null (dotcl-mop:find-method-combination #'%fmc-gf '%fmc-mine nil))))
  (nil t t t t))
