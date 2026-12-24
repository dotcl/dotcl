;;; Calls of a generic function whose methods are specialized on EQL values, made from 8 threads at
;;; once, always run the methods that apply to the arguments (the cache of such calls is reordered
;;; by hits, and that must not show one thread the entry of another).

(require "dotcl-thread")

(defgeneric %cesct-set (name value)
  (:method ((name symbol) value) value)
  (:method :after ((name (eql :content-length)) value) (check-type value integer))
  (:method :after ((name (eql :content-type)) value) (check-type value (or null string))))

(defgeneric %cesct-set1 (value name &optional extra)
  (:method (value (name symbol) &optional extra) (declare (ignore extra)) value)
  (:method :after (value (name (eql :content-length)) &optional extra) (declare (ignore extra)) (check-type value integer))
  (:method :after (value (name (eql :content-type)) &optional extra) (declare (ignore extra)) (check-type value (or null string))))

(defun %cesct-run (fn)
  (let ((ths (loop repeat 8
                   collect (dotcl-thread:make-thread
                            (lambda ()
                              (let ((errs 0))
                                (dotimes (i 30000)
                                  (handler-case (funcall fn)
                                    (error () (incf errs))))
                                errs))))))
    (reduce #'+ (mapcar #'dotcl-thread:thread-join ths))))

(deftest clos-eql-sig-cache-threads.two-required
  (%cesct-run (lambda ()
                (%cesct-set :content-type "text")
                (%cesct-set :content-length 11)
                (%cesct-set :server "x")))
  0)

(deftest clos-eql-sig-cache-threads.optional
  (%cesct-run (lambda ()
                (%cesct-set1 "text" :content-type)
                (%cesct-set1 11 :content-length)
                (%cesct-set1 "x" :server)))
  0)
