;;; A DEFVAR compiled on several threads at once: every variable ends up known
;;; to the compiler as special. COMPILE-DEFVAR pushed onto the compiler's lists
;;; of special variables without a lock, so a push could overwrite another
;;; thread's, and a later LET of the lost variable was compiled as a lexical
;;; binding.

(require "dotcl-thread")

;;; The compiler's two tables are replaced by private copies for the length of the test (the new
;;; threads do not inherit a dynamic binding, so the global values are swapped and put back), so a
;;; failing run, or one that dies half way, cannot leave the compiler's own tables torn for the tests
;;; that follow in the same process. (A run on 11-29 lost every variable and then the next files hit
;;; "Operations that change non-concurrent collections must have exclusive access".)
(defun %gst-private-tables ()
  "The compiler's tables as they are now, and private copies to install in their place."
  (let ((table (make-hash-table :test 'eq :synchronized t)))
    (maphash (lambda (k v) (setf (gethash k table) v)) dotcl-internal::*global-specials*)
    (values dotcl-internal::*specials* dotcl-internal::*global-specials*
            (copy-list dotcl-internal::*specials*) table)))

(deftest global-specials-threads.none-lost
  (multiple-value-bind (saved-specials saved-global private-specials private-global) (%gst-private-tables)
   (setf dotcl-internal::*specials* private-specials
         dotcl-internal::*global-specials* private-global)
   (unwind-protect
  (let* ((nthreads 4) (per 3000) (go nil)
         (syms (loop repeat nthreads
                     collect (loop repeat per collect (make-symbol "GST-VAR"))))
         (threads (loop for mine in syms
                        collect (let ((mine mine))
                                  (dotcl-thread:make-thread
                                   (lambda ()
                                     (loop until go do (dotcl-thread:thread-yield))
                                     (dolist (s mine)
                                       (dotcl.cil-compiler::compile-defvar s 0 t))))))))
    (setf go t)
    (mapc #'dotcl-thread:thread-join threads)
    (loop for mine in syms
          sum (count-if-not #'dotcl.cil-compiler::global-special-p mine) into global
          sum (count-if-not #'dotcl.cil-compiler::special-var-p mine) into any
          finally (return (list global any))))
     ;; The compiler's own tables come back as they were; the 12000 entries went with the copies.
     (setf dotcl-internal::*specials* saved-specials
           dotcl-internal::*global-specials* saved-global)))
  (0 0))

(deftest global-specials-threads.cleaned-up
  (list (count "GST-VAR" dotcl-internal::*specials* :key #'symbol-name :test #'string=)
        (loop for s being the hash-keys of dotcl-internal::*global-specials*
              count (and (symbolp s) (string= (symbol-name s) "GST-VAR"))))
  (0 0))
