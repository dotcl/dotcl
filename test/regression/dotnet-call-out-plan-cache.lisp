;;; dotnet:call-out finds the methods of a name and arity once per type and keeps their parameter lists: the
;;; later calls take them from the cache instead of searching the type's methods and copying each method's
;;; parameter array (TryGetValue 977 -> 317 ns). The counter says how many calls did; the values (the result
;;; first, then each out parameter) are those of the search.

(defun %dcp-hits () (dotcl::%dotnet-call-out-plan-hits))

(defun %dcp-try-get (d n)
  (let ((last nil))
    (dotimes (i n) (setq last (multiple-value-list (dotnet:call-out d "TryGetValue" "key"))))
    last))

(defun %dcp-parse (n)
  (let ((last nil))
    (dotimes (i n) (setq last (multiple-value-list (dotnet:call-out "System.Int32" "TryParse" "42"))))
    last))

(deftest-compiled-only dotnet-call-out-plan-cache.instance-hits
  (let ((d (dotnet:new (dotnet:make-generic-type "System.Collections.Generic.Dictionary"
                                                 (list "System.String" "System.Int32")))))
    (dotnet:invoke d "Add" "key" 7)
    (%dcp-try-get d 5)
    (let* ((before (%dcp-hits))
           (r (%dcp-try-get d 1000))
           (hits (- (%dcp-hits) before)))
      (list r (<= 995 hits 1000))))
  ((t 7) t))

(deftest-compiled-only dotnet-call-out-plan-cache.static-hits
  (progn
    (%dcp-parse 5)
    (let* ((before (%dcp-hits))
           (r (%dcp-parse 1000))
           (hits (- (%dcp-hits) before)))
      (list r (<= 995 hits 1000))))
  ((t 42) t))

(deftest-compiled-only dotnet-call-out-plan-cache.miss-and-failure-values
  (let ((d (dotnet:new (dotnet:make-generic-type "System.Collections.Generic.Dictionary"
                                                 (list "System.String" "System.Int32")))))
    (list (multiple-value-list (dotnet:call-out d "TryGetValue" "nope"))
          (multiple-value-list (dotnet:call-out "System.Int32" "TryParse" "zz"))
          (handler-case (dotnet:call-out d "NoSuchMethod" 1) (error () :error))))
  ((nil 0) (nil 0) :error))
