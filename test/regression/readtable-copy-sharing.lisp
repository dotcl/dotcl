;;; COPY-READTABLE shares the tables of the readtable it copies until one of the two is written to
;;; (copy-readtable of the standard readtable is what WITH-STANDARD-IO-SYNTAX does at every entry).
;;; A write to either readtable is never seen by the other, whichever of the two is written.

(defun %rcs-fn (name) (lambda (stream char) (declare (ignore stream char)) name))
(defun %rcs-sub (name) (lambda (stream char arg) (declare (ignore stream char arg)) name))

(deftest readtable-copy-sharing.macro-character
  (let* ((a (copy-readtable nil)) (b (copy-readtable a)))
    (set-macro-character #\! (%rcs-fn :bang) nil b)
    (list (multiple-value-list (get-macro-character #\! a))
          (funcall (get-macro-character #\! b) nil #\!)
          (progn (set-macro-character #\! (%rcs-fn :bang-a) nil a)
                 (funcall (get-macro-character #\! a) nil #\!))
          (funcall (get-macro-character #\! b) nil #\!)))
  ((nil nil) :bang :bang-a :bang))

(deftest readtable-copy-sharing.original-written-first
  (let* ((a (copy-readtable nil)) (b (copy-readtable a)))
    (set-macro-character #\! (%rcs-fn :bang-a) nil a)
    (list (funcall (get-macro-character #\! a) nil #\!)
          (multiple-value-list (get-macro-character #\! b))
          (let ((c (copy-readtable a)))
            (set-macro-character #\! (%rcs-fn :c) nil c)
            (list (funcall (get-macro-character #\! a) nil #\!)
                  (funcall (get-macro-character #\! c) nil #\!)))))
  (:bang-a (nil nil) (:bang-a :c)))

(deftest readtable-copy-sharing.syntax-and-case
  (let* ((a (copy-readtable nil)) (b (copy-readtable a)))
    (set-syntax-from-char #\; #\a b)
    (setf (readtable-case b) :invert)
    (list (readtable-case a) (readtable-case b)
          (let ((*readtable* a)) (read-from-string "x ; comment
 y"))
          (let ((*readtable* b)) (read-from-string "x;y"))))
  (:upcase :invert x |X;Y|))

(deftest readtable-copy-sharing.dispatch-macro-character
  (let* ((a (copy-readtable nil)) (b (copy-readtable a)))
    (set-dispatch-macro-character #\# #\Z (%rcs-sub :zed) b)
    (let ((on-b (funcall (get-dispatch-macro-character #\# #\Z b) nil #\Z nil))
          (on-a (get-dispatch-macro-character #\# #\Z a)))
      (set-dispatch-macro-character #\# #\Y (%rcs-sub :why) a)
      (list on-b on-a
            (funcall (get-dispatch-macro-character #\# #\Y a) nil #\Y nil)
            (get-dispatch-macro-character #\# #\Y b)
            (let ((*readtable* b)) (read-from-string "#Z"))
            (let ((*readtable* a)) (read-from-string "#Y"))
            (coerce (let ((*readtable* a)) (read-from-string "#(1 2)")) (quote list))
            (coerce (let ((*readtable* b)) (read-from-string "#(1 2)")) (quote list)))))
  (:zed nil :why nil :zed :why (1 2) (1 2)))

(deftest readtable-copy-sharing.copy-into-and-chain
  (let* ((a (copy-readtable nil)) (b (copy-readtable a)) (c (copy-readtable b)) (d (copy-readtable nil)))
    (set-dispatch-macro-character #\# #\Z (%rcs-sub :zed) c)
    (copy-readtable c d)
    (set-dispatch-macro-character #\# #\Z (%rcs-sub :other) d)
    (list (get-dispatch-macro-character #\# #\Z a) (get-dispatch-macro-character #\# #\Z b)
          (funcall (get-dispatch-macro-character #\# #\Z c) nil #\Z nil)
          (funcall (get-dispatch-macro-character #\# #\Z d) nil #\Z nil)))
  (nil nil :zed :other))

(deftest readtable-copy-sharing.with-standard-io-syntax
  (let ((before (multiple-value-list (get-macro-character #\! *readtable*))))
    (list (with-standard-io-syntax
            (set-macro-character #\! (%rcs-fn :inside))
            (setf (readtable-case *readtable*) :preserve)
            (list (read-from-string "abc") (funcall (get-macro-character #\!) nil #\!)))
          (with-standard-io-syntax (list (read-from-string "abc") (multiple-value-list (get-macro-character #\!))))
          (equal before (multiple-value-list (get-macro-character #\! *readtable*)))
          (readtable-case *readtable*)))
  ((|abc| :inside) (ABC (nil nil)) t :upcase))

(deftest readtable-copy-sharing.set-syntax-from-char-dispatch
  (let* ((a (copy-readtable nil)) (b (copy-readtable a)))
    (set-syntax-from-char #\@ #\# b a)
    (set-dispatch-macro-character #\@ #\Q (%rcs-sub :q) b)
    (list (handler-case (get-dispatch-macro-character #\@ #\Q a) (error () :error))
          (funcall (get-dispatch-macro-character #\@ #\Q b) nil #\Q nil)))
  (:error :q))

(defun %rcs-bytes () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(deftest-compiled-only readtable-copy-sharing.copy-allocates-little
  ;; Not the 2-KB tables of each of the six maps (7.4 KB per copy before they were shared).
  (progn (dotimes (i 50) (copy-readtable nil))
         (< (/ (min-allocated-bytes-logged (lambda () (dotimes (i 200) (copy-readtable nil)))) 200) 1000))
  t)
