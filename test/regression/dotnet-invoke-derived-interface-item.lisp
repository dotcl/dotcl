;;; An interface that re-declares a member of an interface it inherits hides it,
;;; as C# resolves a call made through the derived interface.
;;;
;;; Kestrel's request headers object implements Item for IHeaderDictionary and
;;; again for IDictionary<string, StringValues>, which IHeaderDictionary
;;; inherits. A by-name (dotnet:invoke headers "Item" "X-T") used to stop with
;;; "implements Item separately ... name the one you mean with dotnet:cast",
;;; although Request.Headers["X-T"] is the most ordinary line of a handler.
;;; Interfaces that are not related by inheritance (List<T>.IsReadOnly through
;;; ICollection<T> and IList) are still reported as ambiguous.
;;;
;;; The test serves one request from an in-process Kestrel on a free loopback
;;; port.

(deftest dotnet-invoke-derived-interface-item.kestrel-request-header
  (progn
    (dotnet:load-assembly "Microsoft.AspNetCore")
    (dotnet:load-assembly "Microsoft.AspNetCore.Http.Extensions")
    (let* ((server (dotnet:invoke (dotnet:static "Microsoft.AspNetCore.Builder.WebApplication"
                                                 "CreateBuilder")
                                  "Build"))
           (ct (dotnet:static "System.Threading.CancellationToken" "None")))
      (dotnet:invoke (dotnet:invoke server "Urls") "Add" "http://127.0.0.1:0")
      (dotnet:static "Microsoft.AspNetCore.Builder.RunExtensions" "Run" server
                     (dotnet:make-delegate
                      "Microsoft.AspNetCore.Http.RequestDelegate"
                      (lambda (context)
                        (let ((headers (dotnet:invoke (dotnet:invoke context "Request") "Headers")))
                          (dotnet:static "Microsoft.AspNetCore.Http.HttpResponseWritingExtensions"
                                         "WriteAsync" (dotnet:invoke context "Response")
                                         (concatenate 'string
                                                      (dotnet:invoke (dotnet:invoke headers "Item" "X-T")
                                                                     "ToString")
                                                      "|"
                                                      (dotnet:invoke (dotnet:invoke headers "Item" "X-Absent")
                                                                     "ToString"))
                                         ct)))))
      (dotnet:await (dotnet:invoke server "StartAsync"))
      (unwind-protect
           (let ((client (dotnet:new "System.Net.Http.HttpClient")))
             (dotnet:invoke (dotnet:invoke client "DefaultRequestHeaders") "Add" "X-T" "v1")
             (dotnet:await (dotnet:invoke client "GetStringAsync"
                                          (dotnet:static "System.Linq.Enumerable" "First"
                                                          (dotnet:invoke server "Urls")))))
        (dotnet:await (dotnet:invoke server "StopAsync")))))
  "v1|")

(deftest dotnet-invoke-derived-interface-item.unrelated-interfaces-still-ambiguous
  (handler-case
      (progn (dotnet:invoke (dotnet:new "System.Collections.Generic.List`1[[System.Int32]]")
                            "IsReadOnly")
             :no-error)
    (error () :ambiguous))
  :ambiguous)
