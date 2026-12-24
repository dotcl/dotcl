;;; An :AROUND method that hands the next method an unwrapped argument (the shape of Lem's
;;; MAP-COLUMNS on a wrapped list item) at the default safety: the next methods get the new
;;; argument, as in SBCL. CLHS 7.6.6.2 makes the change an error; code compiled with (safety 3)
;;; is made to signal it (see the ANSI CALL-NEXT-METHOD.ERROR tests). The tree-walk interpreter does not
;;; know the safety of what it runs and always checks, so the two compiled-code tests skip it.

(defclass cnmu-wrapper () ((inner :initarg :inner :reader cnmu-unwrap)))
(defgeneric cnmu-columns (component item))
(defmethod cnmu-columns :around (component (item cnmu-wrapper))
  (call-next-method component (cnmu-unwrap item)))
(defmethod cnmu-columns :around ((component string) item)
  (mapcar #'princ-to-string (call-next-method)))
(defmethod cnmu-columns (component item)
  (list component item))

(deftest-compiled-only call-next-method-unwrapped-item.around-chain
  (handler-case (cnmu-columns "c" (make-instance 'cnmu-wrapper :inner 42))
    (error () :error))
  ("c" "42"))

(deftest call-next-method-unwrapped-item.plain-item
  (cnmu-columns "c" 7)
  ("c" "7"))

;;; The same through a closure over CALL-NEXT-METHOD.
(defgeneric cnmu-closure (x))
(defmethod cnmu-closure ((x (eql :k)))
  (funcall (lambda () (call-next-method :replaced))))
(defmethod cnmu-closure (x) (list :default x))

(deftest-compiled-only call-next-method-unwrapped-item.closure
  (handler-case (cnmu-closure :k) (error () :error))
  (:default :replaced))

;;; Safe code signals.
(defgeneric cnmu-safe (x))
(defmethod cnmu-safe ((x (eql :k)))
  (declare (optimize (safety 3)))
  (call-next-method :replaced))
(defmethod cnmu-safe (x) (list :default x))

(deftest call-next-method-unwrapped-item.safety-3-signals
  (handler-case (cnmu-safe :k) (error () :error))
  :error)
