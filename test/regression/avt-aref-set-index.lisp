;;; A loop variable that is assigned in the loop, stored into an array, and also used as the index of a store
;;; into another array (the shape of the hash-chain update of a deflate compressor) is held as a raw 64-bit
;;; slot like one that is only read: the loop computes the same answer.

(defun %asi-chains (input hashes chains start count)
  (declare (type (simple-array (unsigned-byte 8) (65536)) input)
           (type (simple-array (unsigned-byte 16) (8191)) hashes)
           (type (simple-array (unsigned-byte 16) (65536)) chains)
           (type (unsigned-byte 16) start) (type (integer 0 32768) count))
  (let* ((hash (+ (* 11881 (aref input start)) (* 109 (aref input (logand 65535 (+ start 1)))) (aref input (logand 65535 (+ start 2)))))
         (p0 start)
         (p1 (logand (+ start 2) #xFFFF)))
    (declare (type (integer 0 3057705) hash))
    (loop
      (let ((hash-index (mod hash 8191)))
        (setf (aref chains p0) (aref hashes hash-index))
        (setf (aref hashes hash-index) p0)
        (setf p1 (logand (1+ p1) #xFFFF))
        (decf count)
        (when (= count 2) (return))
        (setf hash (- hash (* (aref input p0) 11881)))
        (setf hash (* hash 109))
        (setf p0 (logand (1+ p0) #xFFFF))
        (setf hash (+ hash (aref input p1)))))))

(defun %asi-reference (input hashes chains start count)
  (let* ((hash (+ (* 11881 (aref input start)) (* 109 (aref input (mod (+ start 1) 65536))) (aref input (mod (+ start 2) 65536))))
         (p0 start)
         (p1 (mod (+ start 2) 65536)))
    (loop
      (let ((hash-index (mod hash 8191)))
        (setf (aref chains p0) (aref hashes hash-index))
        (setf (aref hashes hash-index) p0)
        (setf p1 (mod (1+ p1) 65536))
        (decf count)
        (when (= count 2) (return))
        (setf hash (- hash (* (aref input p0) 11881)))
        (setf hash (* hash 109))
        (setf p0 (mod (1+ p0) 65536))
        (setf hash (+ hash (aref input p1)))))))
(defun %asi-input ()
  (let ((v (make-array 65536 :element-type '(unsigned-byte 8))))
    (dotimes (i 65536 v) (setf (aref v i) (mod (* i i 7) 251)))))

(defun %asi-run (fn start count)
  (let ((hashes (make-array 8191 :element-type '(unsigned-byte 16) :initial-element 0))
        (chains (make-array 65536 :element-type '(unsigned-byte 16) :initial-element 0)))
    (funcall fn (%asi-input) hashes chains start count)
    (list (reduce #'+ hashes) (reduce #'+ chains) (aref chains start) (aref hashes 5))))

(deftest avt-aref-set-index.same-as-generic-code
  (list (equal (%asi-run #'%asi-chains 0 1000) (%asi-run #'%asi-reference 0 1000))
        (equal (%asi-run #'%asi-chains 65000 2000) (%asi-run #'%asi-reference 65000 2000))
        (equal (%asi-run #'%asi-chains 7 3) (%asi-run #'%asi-reference 7 3)))
  (t t t))


(defun %asi-sil-of (name)
  (let ((dotcl:*save-sil* t))
    (eval `(defun ,name (hashes chains start count)
             (declare (type (simple-array (unsigned-byte 16) (8191)) hashes)
                      (type (simple-array (unsigned-byte 16) (65536)) chains)
                      (type (unsigned-byte 16) start) (type (integer 0 32768) count))
             (let ((p0 start))
               (loop
                 (setf (aref chains p0) count)
                 (setf (aref hashes (mod count 8191)) p0)
                 (decf count)
                 (when (= count 2) (return))
                 (setf p0 (logand (1+ p0) #xFFFF))))))
    (with-output-to-string (*standard-output*) (disassemble name))))

(deftest avt-aref-set-index.the-variable-is-a-raw-slot
  (let ((s (%asi-sil-of '%asi-sil-probe)))
    ;; An interpreting or emit-free run keeps no SIL to read: nothing to look at there.
    (if (null (search "; disassembly for" s))
        (list t t)
        (list (null (search "Runtime.ArefSet\"" s))
              (null (search "Runtime.BoxU64" s)))))
  (t t))
