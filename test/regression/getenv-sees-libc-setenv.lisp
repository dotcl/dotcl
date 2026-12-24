;;; regression: skip-under-interp
;;; GETENV sees a variable that foreign code (osicat, CFFI) set with setenv(3), and a variable
;;; SETENV sets is visible to foreign code through getenv(3). .NET keeps its own copy of the
;;; environment on Unix, so the two were separate worlds (envy's tests set a variable with osicat
;;; and read it back with uiop:getenv).

#-windows
(defun %gl-c-setenv (name value)
  (let ((n (dotnet:alloc-mem (1+ (length name)))) (v (dotnet:alloc-mem (1+ (length value)))))
    (unwind-protect
         (progn (loop for ch across name for i from 0 do (dotnet:mem-write (char-code ch) :uint8 n i))
                (dotnet:mem-write 0 :uint8 n (length name))
                (loop for ch across value for i from 0 do (dotnet:mem-write (char-code ch) :uint8 v i))
                (dotnet:mem-write 0 :uint8 v (length value))
                (dotnet:%ffi-call-ptr (dotnet:find-symbol-any "setenv") '(:pointer :pointer :int) :int n v 1))
      (dotnet:free-mem n) (dotnet:free-mem v))))

#-windows
(defun %gl-c-getenv (name)
  (let ((n (dotnet:alloc-mem (1+ (length name)))))
    (unwind-protect
         (progn (loop for ch across name for i from 0 do (dotnet:mem-write (char-code ch) :uint8 n i))
                (dotnet:mem-write 0 :uint8 n (length name))
                (let ((p (dotnet:%ffi-call-ptr (dotnet:find-symbol-any "getenv") '(:pointer) :pointer n)))
                  (if (eql p 0) nil
                      (with-output-to-string (s)
                        (loop for i from 0 for b = (dotnet:mem-read :uint8 p i) until (zerop b)
                              do (write-char (code-char b) s))))))
      (dotnet:free-mem n))))

#-windows
(deftest-emitting-only getenv-sees-libc-setenv.foreign-set-is-seen
  (progn (%gl-c-setenv "DOTCL_GL_TEST_A" "from-c")
         (dotcl:getenv "DOTCL_GL_TEST_A"))
  "from-c")

#-windows
(deftest-emitting-only getenv-sees-libc-setenv.foreign-change-replaces-managed
  (progn (dotcl:setenv "DOTCL_GL_TEST_B" "first")
         (%gl-c-setenv "DOTCL_GL_TEST_B" "second")
         (dotcl:getenv "DOTCL_GL_TEST_B"))
  "second")

#-windows
(deftest-emitting-only getenv-sees-libc-setenv.setenv-is-seen-by-c
  (progn (dotcl:setenv "DOTCL_GL_TEST_C" "from-lisp")
         (%gl-c-getenv "DOTCL_GL_TEST_C"))
  "from-lisp")

#-windows
(deftest-emitting-only getenv-sees-libc-setenv.unsetenv-is-seen-by-both
  (progn (dotcl:setenv "DOTCL_GL_TEST_D" "x")
         (dotcl:unsetenv "DOTCL_GL_TEST_D")
         (list (dotcl:getenv "DOTCL_GL_TEST_D") (%gl-c-getenv "DOTCL_GL_TEST_D")))
  (nil nil))

(deftest getenv-sees-libc-setenv.plain-getenv-unchanged
  (progn (dotcl:setenv "DOTCL_GL_TEST_E" "plain")
         (list (dotcl:getenv "DOTCL_GL_TEST_E") (dotcl:getenv "DOTCL_GL_TEST_NOT_SET")))
  ("plain" nil))
