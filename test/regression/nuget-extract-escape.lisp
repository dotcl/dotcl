;;; DOTNET:REQUIRE's nupkg extraction (no network): an entry that would be written
;;; outside the package folder is an error and nothing is left behind; a normal
;;; package extracts; an id or version that is a path is rejected.

(defun %nx-nupkg (names)
  (let* ((ms (dotnet:new "System.IO.MemoryStream"))
         (zip (dotnet:new "System.IO.Compression.ZipArchive" ms
                          (dotnet:static "System.IO.Compression.ZipArchiveMode" "Create") t)))
    (dolist (n names)
      (let* ((e (dotnet:invoke zip "CreateEntry" n)) (s (dotnet:invoke e "Open")))
        (dotnet:invoke s "WriteByte" 65) (dotnet:invoke s "Dispose")))
    (dotnet:invoke zip "Dispose")
    (dotnet:invoke ms "ToArray")))

(defun %nx-extract (names)
  "Extract into <scratch>/nx-N/pkg. Two values: :OK or :ERROR, and the list of files
   found anywhere under the scratch dir N (relative names)."
  (let* ((base (regression-temp-file (format nil "nx-~a" (random 1000000))))
         (target (concatenate 'string base "/a/b/pkg"))
         (result (handler-case
                     (progn (dotnet:static "DotCL.DotNetNuGet" "ExtractNupkg" (%nx-nupkg names) target)
                            :ok)
                   (error () :error)))
         (files (sort (mapcar (lambda (f) (substitute #\/ #\\ (subseq f (1+ (length base)))))
                              (coerce (dotnet:static "System.IO.Directory" "GetFiles" base "*"
                                                     (dotnet:static "System.IO.SearchOption" "AllDirectories"))
                                      'list))
                      #'string<)))
    (list result files)))

(defun %nx-parts-error-p (what value)
  (handler-case (progn (dotnet:static "DotCL.DotNetNuGet" "CheckPackagePart" what value) nil)
    (error () t)))

(deftest nuget-extract-escape.normal
  (%nx-extract '("lib/net10.0/a.dll" "runtimes/linux-x64/native/b.so" "readme.txt" "/etc/abs.txt"))
  (:ok ("a/b/pkg/lib/net10.0/a.dll" "a/b/pkg/runtimes/linux-x64/native/b.so")))

(deftest nuget-extract-escape.dotdot
  (%nx-extract '("lib/net10.0/a.dll" "lib/../../../zipslip.txt"))
  (:error ()))

(deftest nuget-extract-escape.deep-dotdot
  (%nx-extract '("lib/x/../../../../../zipslip.txt"))
  (:error ()))

(deftest nuget-extract-escape.backslash
  (%nx-extract '("lib/a\\..\\..\\zipslip.txt"))
  (:error ()))

(deftest nuget-extract-escape.parts
  (list (%nx-parts-error-p "id" "System.Management")
        (%nx-parts-error-p "version" "8.0.0-beta.1+meta")
        (%nx-parts-error-p "id" "../x")
        (%nx-parts-error-p "id" "a/b")
        (%nx-parts-error-p "id" "a\\b")
        (%nx-parts-error-p "version" "1.0..2")
        (%nx-parts-error-p "version" "")
        (%nx-parts-error-p "id" "C:x"))
  (nil nil t t t t t t))
