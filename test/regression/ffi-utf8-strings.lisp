;;; DOTNET:MEM-READ-UTF8 and DOTNET:ALLOC-UTF8 do the foreign string conversions of cffi's UTF-8 case in
;;; one step instead of one memory access per byte. NIL for what the portable code has to decide (invalid
;;; UTF-8, a character that is not one UTF-16 unit).

(defun %u8-round (s)
  (let ((p (dotnet:alloc-utf8 s)))
    (unwind-protect
         (multiple-value-bind (back n) (dotnet:mem-read-utf8 p)
           (list (string= s back) n (dotnet:mem-read :uint8 p n)))
      (dotnet:free-mem p))))

(deftest ffi-utf8.round-trip
  (list (%u8-round "")
        (%u8-round "a")
        (%u8-round "hello world")
        (%u8-round (coerce (list (code-char 26085) (code-char 26412) (code-char 232) #\z) 'string)))
  ((t 0 0) (t 1 0) (t 11 0) (t 9 0)))

(deftest ffi-utf8.count-argument
  (let ((p (dotnet:alloc-utf8 "hello world")))
    (unwind-protect
         (multiple-value-list (dotnet:mem-read-utf8 p 5))
      (dotnet:free-mem p)))
  ("hello" 5))

(deftest ffi-utf8.not-plain-is-nil
  (let ((p (dotnet:alloc-mem 4)))
    (unwind-protect
         (progn (dotnet:mem-write #xC3 :uint8 p 0)
                (dotnet:mem-write #x28 :uint8 p 1)
                (dotnet:mem-write 0 :uint8 p 2)
                (list (dotnet:mem-read-utf8 p)
                      (dotnet:alloc-utf8 (string (code-char #xD800)))
                      (dotnet:alloc-utf8 42)))
      (dotnet:free-mem p)))
  (nil nil nil))

(deftest ffi-utf8.alloc-size-counts-the-zero-byte
  (let ((sizes nil))
    (dolist (s (list "" "abc" (coerce (list (code-char 26085) #\a) 'string)))
      (multiple-value-bind (p size) (dotnet:alloc-utf8 s)
        (push size sizes)
        (dotnet:free-mem p)))
    (nreverse sizes))
  (1 4 5))
