;;; A parameter is optional where the method is DECLARED: ChannelReader<T>.ReadAsync(CancellationToken
;;; cancellationToken = default) is, and the internal reader class that overrides it repeats no
;;; default. C# takes the defaults from the declaration the call is written against, so
;;; reader.ReadAsync() compiles; (dotnet:invoke reader "ReadAsync") used to fail with
;;; "No overload ... takes ()" because only the override's own parameters were looked at.

(dotnet:load-assembly "System.Threading.Channels")

(defun %od-channel ()
  (dotnet:static-generic "System.Threading.Channels.Channel" "CreateUnbounded" '("System.Int32")))

(deftest dotnet-optional-default-from-base-declaration.override-without-defaults
  (let* ((ch (%od-channel))
         (w (dotnet:invoke ch "Writer"))
         (r (dotnet:invoke ch "Reader")))
    (dotnet:invoke w "TryWrite" 5)
    (dotnet:invoke w "TryWrite" 6)
    (list (dotnet:await (dotnet:invoke r "ReadAsync"))
          (dotnet:await (dotnet:invoke r "WaitToReadAsync"))
          (dotnet:await (dotnet:invoke r "ReadAsync"))))
  (5 t 6))

(deftest dotnet-optional-default-from-base-declaration.required-argument-still-required
  (list (handler-case (dotnet:invoke (dotnet:new "System.Text.StringBuilder") "Append") (error () :error))
        (handler-case (dotnet:invoke (dotnet:new "System.Text.StringBuilder") "Insert" 0) (error () :error)))
  (:error :error))

;;; The overload chosen for an omitted-argument call is reused on the next call with the same
;;; argument types: same answers, errors included.

(defun %od-split-count (s) (dotnet:invoke (dotnet:invoke s "Split" ",") "Length"))
(defun %od-read (r) (dotnet:await (dotnet:invoke r "ReadAsync")))

(deftest dotnet-optional-default-from-base-declaration.repeated-calls
  (let* ((ch (%od-channel)) (w (dotnet:invoke ch "Writer")) (r (dotnet:invoke ch "Reader")))
    (dotimes (i 3) (dotnet:invoke w "TryWrite" (* i 10)))
    (list (%od-read r) (%od-read r) (%od-read r)
          (%od-split-count "a,b,c") (%od-split-count "a,b,c") (%od-split-count "x")
          (progn (dotnet:invoke w "Complete")
                 (handler-case (%od-read r) (error () :closed)))
          (handler-case (%od-read r) (error () :closed))))
  (0 10 20 3 3 1 :closed :closed))
