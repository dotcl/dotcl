;;; (CLOSE stream) with no keyword is a direct call: no argument array, no keyword scan. WITH-OUTPUT-TO-STRING,
;;; WITH-OPEN-FILE and the other forms that close a stream on exit expand into it, so every pass through one paid
;;; for the array and the scan. The allocation bound is on closing a stream that is already closed (the work
;;; left is the call itself); the rest are the behaviors around closing and the string stream forms.

(defun cde-bytes () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(defun cde-per-call (fn)
  (funcall fn)
  (let ((best nil))
    (dotimes (run 5)
      (let ((b0 (cde-bytes)))
        (dotimes (i 1000) (funcall fn))
        (let ((d (- (cde-bytes) b0)))
          (when (or (null best) (< d best)) (setq best d)))))
    (/ best 1000.0)))

(defvar *cde-closed* (let ((s (make-string-output-stream))) (close s) s))

;; Once a program has defined a method on CLOSE (a Gray stream does) it is a generic function and the call goes
;; through it, as it must; the bound is for the plain function, so a process where an earlier file did that
;; answers T without measuring.
(deftest-compiled-only close-direct-entry.allocation
  (if (typep (fdefinition 'close) 'generic-function)
      (list t t)
      (list (< (cde-per-call (lambda () (close *cde-closed*))) 8)
            (< (cde-per-call (lambda () (let ((s (make-string-output-stream))) (close s)))) 300)))
  (t t))

(deftest close-direct-entry.close-semantics
  (let* ((s (make-string-output-stream))
         (r1 (progn (write-string "ab" s) (close s)))
         (r2 (close s))
         (open-p (open-stream-p s)))
    (list r1 r2 open-p
          (handler-case (progn (write-string "c" s) :no-error) (error () :error))
          (handler-case (close 5) (type-error () :type-error))
          (let ((s2 (make-string-output-stream))) (close s2 :abort t))
          (let ((s3 (make-string-output-stream))) (close s3 :abort nil))
          (get-output-stream-string s)))
  (t t nil :error :type-error t t "ab"))

(deftest close-direct-entry.with-output-to-string
  (list (with-output-to-string (s))
        (with-output-to-string (s) (write-string "ab" s) (write-char #\c s) (terpri s))
        (with-output-to-string (s) (write-string "x" s) (write-string (get-output-stream-string s) s))
        (let ((s (make-string-output-stream)))
          (write-string "one" s)
          (let ((a (get-output-stream-string s)))
            (write-string "two" s)
            (list a (get-output-stream-string s) (get-output-stream-string s))))
        (let (escaped)
          (with-output-to-string (s) (setq escaped s) (write-string "in" s))
          (list (open-stream-p escaped)
                (handler-case (progn (write-string "after" escaped) :no-error) (error () :error))
                (handler-case (progn (write-char #\a escaped) :no-error) (error () :error))))
        (let ((str (make-array 5 :element-type 'character :adjustable t :fill-pointer 0)))
          (with-output-to-string (s str) (write-string "abc" s) (write-string "de" s))
          (list (copy-seq str) (fill-pointer str)))
        (let ((str (make-array 2 :element-type 'character :adjustable t :fill-pointer 0)))
          (list (with-output-to-string (s str) (write-string "xyz" s) :body-value) (copy-seq str)))
        (array-element-type (with-output-to-string (s :element-type 'base-char) (write-string "abc" s)))
        (array-element-type (with-output-to-string (s :element-type 'character) (write-string "abc" s)))
        (length (with-output-to-string (s :element-type 'character) nil))
        (catch 'tag (with-output-to-string (s) (write-string "lost" s) (throw 'tag :thrown)))
        (block blk (with-output-to-string (s) (return-from blk :returned))))
  ("" "abc
" "x" ("one" "two" "") (nil :error :error) ("abcde" 5) (:body-value "xyz") base-char character 0 :thrown :returned))

(deftest close-direct-entry.file-streams-are-closed
  (let* ((p (format nil "~A/cde-~D.txt"
                    (string-right-trim "/\\" (dotnet:static "System.IO.Path" "GetTempPath"))
                    (random 1000000)))
         (saved nil))
    (unwind-protect
         (progn
           (with-open-file (s p :direction :output :if-exists :supersede)
             (setq saved s)
             (write-string "hello" s))
           (list (open-stream-p saved)
                 (with-open-file (in p) (read-line in))
                 (let ((s (open p))) (list (close s) (open-stream-p s)))))
      (when (probe-file p) (delete-file p))))
  (nil "hello" (t nil)))
