;;; regression: skip-under-interp
;;; GETENV reads both the managed copy of the environment and the C library's. A change made from
;;; .NET (SetEnvironmentVariable changes the managed copy only on Unix) is seen, a removal too, and
;;; so is a later change made by foreign code; the side that changed last wins.

(require "dotcl-thread")

(defun %gm-dotnet-set (name value)
  (dotnet:static "System.Environment" "SetEnvironmentVariable" name value))

(defmacro %gm-keeping ((name) &body body)
  `(let ((saved (dotcl:getenv ,name)))
     (unwind-protect (progn ,@body)
       (dotcl:setenv ,name saved))))

(deftest getenv-managed-changes.inherited-variable-set-from-dotnet
  (%gm-keeping ("PATH")
    (%gm-dotnet-set "PATH" "/gm-dotnet")
    (dotcl:getenv "PATH"))
  "/gm-dotnet")

(deftest getenv-managed-changes.inherited-variable-removed-from-dotnet
  (%gm-keeping ("PATH")
    (%gm-dotnet-set "PATH" nil)
    (dotcl:getenv "PATH"))
  nil)

(deftest getenv-managed-changes.setenv-then-dotnet
  (list (progn (dotcl:setenv "DOTCL_GM_A" "lisp") (%gm-dotnet-set "DOTCL_GM_A" "dotnet")
               (dotcl:getenv "DOTCL_GM_A"))
        (progn (%gm-dotnet-set "DOTCL_GM_A" nil) (dotcl:getenv "DOTCL_GM_A"))
        (progn (dotcl:setenv "DOTCL_GM_A" "again") (dotcl:getenv "DOTCL_GM_A")))
  ("dotnet" nil "again"))

;;; Foreign code, through setenv(3) itself.
#-windows
(defun %gm-c-setenv (name value)
  (let ((n (dotnet:alloc-mem (1+ (length name)))) (v (dotnet:alloc-mem (1+ (length value)))))
    (unwind-protect
         (progn (loop for ch across name for i from 0 do (dotnet:mem-write (char-code ch) :uint8 n i))
                (dotnet:mem-write 0 :uint8 n (length name))
                (loop for ch across value for i from 0 do (dotnet:mem-write (char-code ch) :uint8 v i))
                (dotnet:mem-write 0 :uint8 v (length value))
                (dotnet:%ffi-call-ptr (dotnet:find-symbol-any "setenv") '(:pointer :pointer :int) :int n v 1))
      (dotnet:free-mem n) (dotnet:free-mem v))))

#-windows
(deftest-emitting-only getenv-managed-changes.last-writer-of-both
  (%gm-keeping ("PATH")
    (list (progn (%gm-dotnet-set "PATH" "/gm-1") (dotcl:getenv "PATH"))
          (progn (%gm-c-setenv "PATH" "/gm-2") (dotcl:getenv "PATH"))
          (dotcl:getenv "PATH")
          (progn (%gm-dotnet-set "PATH" "/gm-3") (dotcl:getenv "PATH"))
          (progn (%gm-c-setenv "PATH" "/gm-4") (%gm-dotnet-set "PATH" "/gm-5") (dotcl:getenv "PATH"))
          (progn (dotcl:setenv "PATH" "/gm-6") (%gm-c-setenv "PATH" "/gm-7") (dotcl:getenv "PATH"))))
  ("/gm-1" "/gm-2" "/gm-2" "/gm-3" "/gm-5" "/gm-7"))

(deftest getenv-managed-changes.threads
  (let ((bad (list nil)))
    (flet ((work (k)
             (let ((name (format nil "DOTCL_GM_T~d" k)))
               (dotimes (i 300)
                 (let ((v (princ-to-string i)))
                   (if (evenp i) (dotcl:setenv name v) (%gm-dotnet-set name v))
                   (unless (equal (dotcl:getenv name) v) (setf (car bad) (list name v))))))))
      (let ((threads (loop for k below 4
                           collect (let ((k k)) (dotcl-thread:make-thread (lambda () (work k)))))))
        (mapc #'dotcl-thread:thread-join threads)))
    (car bad))
  nil)
