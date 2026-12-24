# Extensions

Everything dotcl offers beyond ANSI Common Lisp, in one list: the packages that
are there from the start, the modules `require` loads, and the one piece of
reader syntax. Each line names a thing and says what it is for; the linked page
has the details. Check here before building something new: the part you need
may already exist.

Several of these are what portable libraries call underneath. When a portable
interface exists, code that should also run elsewhere is better off with it:
UIOP for the environment, files and processes, bordeaux-threads for threads,
trivial-garbage for weak pointers and finalizers, closer-mop for the
metaobject protocol, static-vectors for pinned vectors.

## Packages

| Package | How you get it | What it is |
| --- | --- | --- |
| `dotnet` | built in | Calling .NET: objects, types, delegates, tasks, assemblies, native libraries. [Calling .NET from Lisp](dotnet-package.md) |
| `dotcl` | built in | The rest of the runtime's extensions: the process, threads, memory, packages, introspection, delivery |
| `dotcl-mop` | built in | The metaobject protocol (AMOP): class, slot, generic function and method metaobjects |
| `dotcl-cltl2` | built in | The CLtL2 environment functions: `variable-information`, `function-information` and `declaration-information` report the proclamations and, given the `&environment` of a macro expanded by the compiler, the lexical bindings and declarations around the call; `augment-environment`, `parse-macro`, `enclose`, `macroexpand-all`; `map-environment-variables` and `map-environment-functions` call a function on each variable (symbol macros included) or local function (macros included) an `&environment` binds, innermost first, with its kind and declarations. An environment without lexical state binds nothing. The interpreter's environments carry no declarations or frames. `map-environment-blocks` and `map-environment-tags` do the same for the `block` names and `tagbody` tags around the call (each called with the name, `:block` or `:tag`, and NIL), which a code walker needs to follow `return-from` and `go` out of a macro call; SBCL's own `sb-cltl2` has no such function. |

## Modules

`require` loads a module that ships with dotcl; nothing is downloaded. Each
module dotcl itself provides has a directory under `contrib/` with a README.
The first four groups below are libraries for your programs. The last one,
development tools, is for looking inside a running process from the REPL
rather than for code you ship.

### Systems and libraries

- `asdf`: ASDF, for loading systems defined in `.asd` files.
  `(require "asdf")`. [Using libraries](libraries.md#common-lisp-libraries)
- `quicklisp`: the Quicklisp client. `(require "quicklisp")` loads it without
  touching the network; the first `ql:quickload` installs a dist.
  [Using libraries](libraries.md#common-lisp-libraries)
- `dotcl-lock` (experimental, the lock format may change): loads two versions
  of one system in the same image. A lock file names the `.asd`
  of each system and puts the conflicting version in a package unit:
  `(dotcl-lock:use-lock "dotcl-systems.lock")`, then `asdf:load-system`.
  Without a lock, `(dotcl-lock:add-unit "swank@git" "/src/slime/swank.asd")`
  puts one `.asd` in a unit and `dotcl-lock:call-in-unit` runs code there.
  `resolve.lisp` beside it writes the lock from directories holding several
  versions of a system, choosing versions as Cargo does (also runs on SBCL).
- `asdf-version-range` (experimental): a `:version` dependency may name a
  range, `(:version "foo" (:^ "1.2"))` or `(:version "foo" (:>= "1.2" :< "2"))`,
  and ASDF checks it. Other ASDFs accept the form and ignore the range. Also
  runs on SBCL.
- `asdf-parallel` (experimental): builds a system with several files compiling
  at once, on threads, following ASDF's dependencies:
  `(asdf-parallel:load-system "ironclad" :jobs 4)`. Loads stay in the calling
  thread. The same file runs on SBCL, with forked processes.
- `asdf-extra-deps` (experimental): adds dependencies a system uses but does
  not declare, from a supplement file guarded by the hash of its `.asd`,
  without editing it: `(asdf-extra-deps:load-supplements "file.sexp")`.
  `audit.lisp` beside it finds them by building the system in two orders.
  Also runs on SBCL.

### Common Lisp compatibility

What other implementations provide and portable libraries build on.

- `dotcl:interactive-interrupt`: the condition Ctrl-C signals at a safepoint, a `serious-condition`. A library that
  needs a user-abort condition inherits from it (`(define-condition user-abort (dotcl:interactive-interrupt) ())`), the
  way it names `sb-sys:interactive-interrupt` on SBCL.
- `dotcl-posix` (Unix only): a thin layer over libc for pseudo-terminals and
  signals, shaped like Python's `pty`, `os` and `signal`. `spawn-in-pty` starts a
  program with a new pseudo-terminal as its controlling terminal (no fork:
  `posix_spawn` with a new session), `pty-write` / `pty-read` / `pty-expect`
  talk to it, `kill` sends it a signal and `pty-wait` reports its exit code or
  the signal that ended it. For testing interactive programs, such as the REPL's
  Ctrl-C handling (`make test-sigint-repl`).
- `dotcl-thread`: threads, locks, condition variables and semaphores, with a
  bordeaux-threads style surface. `(require "dotcl-thread")`, then
  `(dotcl-thread:make-thread (lambda () ...))`.
- `dotcl-socket`: TCP sockets as bidirectional Lisp streams.
  `dotcl-socket:socket-connect`, or `make-server-socket` and `socket-accept`;
  then read and write the `socket-stream`. For UDP, socket options and
  timeouts, use a portable library such as usocket.
- `dotcl-gray`: Gray streams. Subclass `dotcl-gray:fundamental-character-input-stream`
  and its siblings, and define the `stream-*` generic functions.
- `dotcl-float`: the IEEE bit patterns of floats (`dotcl-float:double-float-bits`,
  `bits-double-float`), the infinities and NaNs as constants, and
  `dotcl-float:float-nan-p` and `float-infinity-p` (as in `sb-ext`).
- `dotcl-rotate-byte`: `dotcl-rotate-byte:rotate-byte`, as in sb-rotate-byte.
  A rotate of a whole `(unsigned-byte 32)` or `(unsigned-byte 64)` word
  (`(byte 32 0)`, `(byte 64 0)`) compiles to one rotate instruction.
- `dotcl-gpu`: `(dotcl-gpu:gpu-map '(lambda (x) (* 2d0 x)) array)` runs a lambda of double-floats over arrays on an ILGPU accelerator (ILGPU is restored from NuGet on first use).
- `dotcl-simd`: 128-bit SIMD values and operations with the names of sb-simd
  (`dotcl-simd:f64.2`, `f64.2+`, `u8.16-aref` ...). [dotcl-simd](dotcl-simd.md)

### The REPL and editors

- `dotcl-repl`: the REPL's line editor, history, completion and comma commands.
  The REPL loads it; elsewhere, `(dotcl-repl:readline "> ")` reads a line with
  it. `dotcl-repl:*terminal*` and `make-terminal` put a host's own key source
  and output in place of System.Console, and `run-repl` / `interrupt-repl` run
  the whole REPL there. [The REPL](repl.md)
- `dotcl-code-info`: what an editor asks a live image about the code at a point:
  `dotcl-code-info:completions`, `documentation-url` and `describe-at`, each given
  the text and an offset into it.
- `dotcl-lsp`: a Language Server Protocol server in the running process, on
  standard input and output (`dotcl-lsp:serve-stdio`) or TCP
  (`dotcl-lsp:start-server`). An early stage: documents, diagnostics and hover.
- `dotcl-lsp-coalton`: Coalton type errors and types for `dotcl-lsp`, checked
  from the editor's text without loading it. Needs Coalton loaded.

### .NET

- `dotnet-class`: `dotnet:define-class` emits a named .NET type from Lisp, for
  .NET code that wants a subclass or an interface implementation.
  [Defining .NET classes](define-class.md)
- `dotnet-library`: builds an ASDF system into a .NET library DLL:
  `(asdf:make ...)` through `:build-operation "dotnet-library-op"`, with the
  `dotnet:library` form in a `(:dotnet-library "file")` component.
  [Building the library from an ASDF system](define-class.md#building-the-library-from-an-asdf-system)
- `dotnet-ffi`: `dotnet:define-ffi` declares a native function and makes a Lisp
  function that calls it (P/Invoke).
- `dotnet-nuget`: resolves NuGet packages and their dependencies, with versions
  and a lock file: `(nuget:require "Newtonsoft.Json" :version "13.0.3")`.
  [Using libraries](libraries.md#net-packages)
- `asdf-nuget`: a `(:nuget "Id" :nuget-version "...")` component for `.asd`
  files, named in `:defsystem-depends-on`. Also `check-portability-op`, which
  lists what would tie a system's fasls to one OS or CPU; `dotcl pack
  --library` runs the same check. [Using libraries](libraries.md#in-a-system-definition),
  [Portable fasls](portable-fasls.md)
- `dotnet-cs`: compiles C# with Roslyn and splices its IL into a Lisp function:
  `(dotnet-cs:inline-cs ((x long a)) :returns long :body "return x * 2;")`.
  `long` arguments and result only, for now.

### Development tools

For looking inside the running process while you develop. The first three
resolve their NuGet package on first use.

- `dotcl-advice`: watch, patch or time any .NET method in the running process
  (HarmonyX): `advice:watch`, `advice:patch`, `advice:trace`.
- `dotcl-clrmd`: walks the managed heap of the running process (ClrMD):
  `clrmd:instances-of`, `clrmd:heap-report`.
- `dotcl-decompiler`: decompiles a .NET type or method back to C# (ILSpy's
  engine): `decompiler:type-source`, `decompiler:method-source`.
- `dotcl-jitdisasm`: makes `dotcl:jit-disassemble` print the native code the JIT
  produced for a function. Not part of a packaged dotcl: build it from a source
  tree with `make contrib-dotcl-jitdisasm`.
- `dotcl-dap`: a Debug Adapter Protocol server in the running process
  (`dotcl-dap:start-server`). A function breakpoint, or a condition that would
  enter the debugger, stops only the thread it happens on; the REPL and other
  threads keep running. Function breakpoints, stack, variables, evaluate,
  continue, stepping, line breakpoints in `defun` and `defmethod`, and resuming
  through a restart. The `error` exception filter also stops where an error is
  signaled, even when a handler would take it.

### Lower layers

Not meant to be used directly.

- `dotcl-bsd-sockets`: TCP and UDP over System.Net.Sockets in the shape of
  SBCL's sb-bsd-sockets. The layer under the dotcl backends of socket
  libraries such as usocket; use those.
- `dotcl-jsonrpc`: JSON and the `Content-Length` framing of DAP and LSP
  messages, under `dotcl-dap` and `dotcl-lsp`.

## Reader syntax

- `1.50m0`: a `System.Decimal` literal, scale kept: digits, a point, `m` and an exponent
  (the scale is the number of fraction digits less the exponent). It is an ordinary number token,
  so it reads in every readtable. dotcl defines no `#M`: a program or a
  library (`named-readtables` `(:merge :standard)`) may define its own. [Numbers](numbers.md#decimal)

## The `dotnet` package

[Calling .NET from Lisp](dotnet-package.md) covers this package with examples.
The names below are grouped as that page is.

Objects and members:

- `dotnet:new`: construct an instance, choosing the constructor by its arguments.
- `dotnet:invoke`: an instance method, property or field; a place.
- `dotnet:static`: a static method, property or field; a place.
- `dotnet:->`: a chain of member accesses in call order; a place.
- `dotnet:doto`: apply several members to one object and return the object.
- `dotnet:invoke-generic`, `dotnet:static-generic`: call a generic method with explicit type arguments.
- `dotnet:call-out`, `dotnet:call-out-generic`: call a method with `out` / `ref` parameters; they come back as extra values.
- `dotnet:call-base`: call the base class implementation of a virtual method.
- `dotnet:box`: pass a value as a particular .NET type, to pick an overload. `dotnet:hint-type` reads that type back.
- `dotnet:null`: an explicit .NET `null` argument (`nil` is not one).
- `dotnet:enum-or`: combine `[Flags]` enum members.
- `dotnet:ref` (from `dotnet-class`): an indexer; a place.
- `dotnet:using` (from `dotnet-class`): C#'s `using`; disposes on the way out.

Types:

- `dotnet:resolve-type`: a `System.Type` from its name.
- `dotnet:make-generic-type`: a closed generic type from an open one and type arguments.
- `dotnet:object-type`: the runtime type of a .NET object.
- `dotnet:is-instance-of`, `dotnet:cast`: type test, and a checked reference cast.
- `dotnet:class-for-type`: the CLOS class dotcl uses for a .NET type. [Dispatching on .NET types](dotnet-package.md#dispatching-on-net-types)
- `dotnet:clear-type-cache`: forget memoized type lookups.
- `dotnet:define-class` (from `dotnet-class`): emit a real .NET class from Lisp. [Defining .NET classes](define-class.md)
- `dotnet:library`, `dotnet:pack-library`, `dotnet:register-class-handlers` (from `dotnet-class`): write several classes into a `.dll` (or a NuGet package) for C# to reference, and attach their Lisp bodies when the `.dll` is used. [Producing a .dll](define-class.md#producing-a-dll-for-c-to-reference)
- `dotnet:*type-aliases*` (from `dotnet-class`): short names for types in `define-class` signatures. [Defining .NET classes](define-class.md#the-shape-of-a-definition)

Arrays, streams, delegates, events, tasks:

- `dotnet:new-array`, `dotnet:make-array`: typed .NET arrays, from elements or from dimensions.
- `dotnet:to-stream`: wrap a `System.IO.Stream` as a Lisp character, binary or bivalent stream.
- `dotnet:make-delegate`: a Lisp function as a .NET delegate. [Delegates and callbacks](dotnet-package.md#delegates-and-callbacks)
- `dotnet:add-event`, `dotnet:remove-event`: subscribe a Lisp function to a .NET event, and unsubscribe it.
- `dotnet:await`: block until a .NET task completes and return its result. [Tasks](dotnet-package.md#tasks)
- `dotnet:ui-invoke`, `dotnet:ui-post` (Windows): run a function on the WinForms / WPF UI thread. [UI threads](dotnet-package.md#ui-threads)

Exceptions:

- `dotnet:handler-bind`: `handler-bind` with .NET exception type names as the types.
- `dotnet:exception-typep`, `dotnet:exception-type`, `dotnet:exception-object`: the .NET exception behind a condition.

Finding what to call:

- `dotnet:members`: the members of a type or object, with signatures. [What can I call?](dotnet-package.md#what-can-i-call)
- `dotnet:documentation`: the XML documentation .NET ships for a type or member.
- `dotnet:type-names`: type and namespace names starting with a prefix.

Assemblies and packages:

- `dotnet:load-assembly`: load an assembly by name or path. [Loading assemblies](dotnet-package.md#loading-assemblies)
- `dotnet:require`: download and load a NuGet package by name. For anything beyond a quick script, `nuget:require` from `dotnet-nuget` is the one with versions, lock files and packaging. [Using libraries](libraries.md#net-packages)

Native code:

- `dotnet:ffi`: call a function in a native library, giving argument and return types.
- `dotnet:define-ffi` (from `dotnet-ffi`): define a Lisp function that calls a native function.
- `dotnet:load-library`, `dotnet:free-library`, `dotnet:library-path`: load and unload a native library.
- `dotnet:find-symbol`, `dotnet:find-symbol-any`: the address of an exported native symbol.
- `dotnet:alloc-mem`, `dotnet:free-mem`, `dotnet:mem-read`, `dotnet:mem-write`: unmanaged memory.
- `dotnet:type-size`, `dotnet:type-align`: the marshalled size and alignment of a type.
- `dotnet:make-ffi-callback`: a Lisp function as a native function pointer.

## The `dotcl` package

Scripts and the process:

- `dotcl:script-arguments`: the arguments a script was given. [Writing scripts](scripting.md#arguments)
- `dotcl:command-line-arguments`: the command line, in the shape UIOP expects. [Writing scripts](scripting.md#arguments)
- `dotcl:exit`: `sb-ext:exit` for scripts written against SBCL: `(dotcl:exit :code 1 :abort nil)`. The same exit as `dotcl:quit`; `:timeout` is accepted and ignored. A bare `(exit)` in a script or REPL reaches it.
- `dotcl:quit`: exit the process with a code. [Writing scripts](scripting.md#exit-code)
- `dotcl:*exit-hooks*`: functions of no arguments called, in order, when the process exits through `dotcl:quit`, at the end of the program, or on SIGTERM / SIGHUP (Unix; status 143 / 129, no unwinding), as `sb-ext:*exit-hooks*`. An error in one is printed and the rest still run.
- `dotcl:getenv`, `dotcl:setenv`, `dotcl:unsetenv`: environment variables.
- `dotcl:posix-environ`: the whole environment as a list of `"NAME=VALUE"` strings, as `sb-ext:posix-environ`; the form `dotcl:launch-process` takes for `:environment`.
- `dotcl:getpid`: the process id, as `sb-posix:getpid`.
- `dotcl:last-errno`: the errno left by the most recent foreign call (through cffi or the .NET foreign-call functions) on this thread; it is what a library that wraps `read(2)` needs to tell EAGAIN from ECONNRESET.
- `dotcl:stream-fd`: the operating system file descriptor of a file stream (a fixnum on Unix, the OS handle value on Windows), as `sb-sys:fd-stream-fd`; `nil` for a stream with no file under it or a closed one.
- `dotcl:sxhash-equalp`: `sxhash` for `equalp`, the hash the `equalp` hash tables use: `(equalp x y)` implies the same value, a non-negative fixnum.
- `dotcl:unix-time`: the wall clock as two values, the seconds since 1970-01-01T00:00:00Z and the nanoseconds past that second (to 100 ns): `(multiple-value-bind (sec nsec) (dotcl:unix-time) ...)`. `get-universal-time` is whole seconds.
- `dotcl:getcwd`, `dotcl:chdir`: the process's current directory.
- `dotcl:native-namestring`, `dotcl:parse-native-namestring`: convert between a pathname and the operating system's spelling of it.
- `dotcl:delete-directory`: delete a directory; `:recursive t` deletes its contents too.
- `dotcl:user-init-file`: the init file dotcl loads at startup. [The REPL](repl.md#the-init-file)
- `dotcl:dotcl-homedir-pathname`: the directory dotcl's bundled modules are found under.
- `dotcl:*host-features*`: the features of the platform dotcl is running on, even while `*features*` is rebound for another target.

External processes:

- `dotcl:run-process`: run a program to completion; returns the exit code, standard output and standard error.
- `dotcl:launch-process`: start a program with its standard streams as Lisp streams, or redirected to files. As with `sb-ext:run-program`, `:input`, `:output` and `:error` also take any Lisp stream (a string stream, `*standard-output*`, a Gray stream), copied in a thread until the pipe ends, and `:error :output` sends the error output where the output goes. `dotcl:process-wait` returns once the copies are done, and signals an error that stopped one. On Unix the child leads a process group of its own unless `:input` is `t` (as with SBCL), so killing its group does not reach the caller. `:on-exit FUNCTION` calls FUNCTION with the process in a new Lisp thread once the child has exited and the copies to and from Lisp streams are done, so a program can react to a child ending without a thread blocked in `process-wait`. An error in FUNCTION is reported on the standard error and ends nothing else; `process-wait` still returns the exit code and signals a copy failure as before.
- `dotcl:process-input`, `dotcl:process-output`, `dotcl:process-error`: those streams.
- `dotcl:process-wait`, `dotcl:process-alive-p`, `dotcl:process-exit-code`, `dotcl:process-pid`, `dotcl:process-kill`: wait for, query and stop a launched process. With no signal, `dotcl:process-kill` asks the process to stop with SIGTERM (so it can clean up, and exits with 143) and kills it if it is still there 3 seconds later; Windows has no such signal and kills at once. A signal of `:kill` or `9` kills at once; any other signal (a number, or `:term` `:int` `:hup` `:quit`) is sent as it is.

Threads:

- `dotcl:make-thread`, `dotcl:current-thread`, `dotcl:all-threads`, `dotcl:thread-join`, `dotcl:thread-yield`: create and join threads (they are .NET threads).
- `dotcl:threadp`, `dotcl:thread-name`, `dotcl:thread-alive-p`, `dotcl:thread-object`: about a thread.
- `dotcl:interrupt-thread`, `dotcl:destroy-thread`: run a function in another thread, or stop it. They take effect at a safe point, while the thread waits in Lisp (sleep, locks, condition variables), or while it waits on a socket (`socket-accept`, a read from a socket stream, `wait-for-input`). A thread that sits inside a call to a native function, such as a cffi call that does not return, is not reached until that call returns. [Deviations](deviations.md)
- `dotcl:without-interrupts`, `dotcl:with-interrupts`, `dotcl:allow-with-interrupts`, `dotcl:with-local-interrupts`, `dotcl:*interrupts-enabled*`, `dotcl:*allow-with-interrupts*`: hold back `interrupt-thread`, `destroy-thread` and Ctrl-C until the body is left (normally or by a non-local exit), as in SBCL. A sleep or wait inside the body is not cut short, except that `destroy-thread` still ends a thread blocked in one. `with-local-interrupts` lets them in again inside the body; `with-interrupts` does only under `allow-with-interrupts`.
- `dotcl:with-timeout`, `dotcl:call-with-timeout`, `dotcl:timeout-error`, `dotcl:timeout-error-seconds`: `(dotcl:with-timeout (seconds) body...)` runs the body for at most `seconds` and then signals `dotcl:timeout-error` in the calling thread (`seconds` `nil`: no limit). It is built on `interrupt-thread`, so the error comes at the thread's next wait or safepoint (a sleep, a lock, a loop); the cleanup forms of what the body unwinds through run, calls nest, and a timeout never fires after its body is over. `call-with-timeout` takes a function instead of a body.
- `dotcl:make-lock`, `dotcl:acquire-lock`, `dotcl:release-lock`, `dotcl:lockp`, `dotcl:make-recursive-lock`, `dotcl:recursive-lock-p`: locks.
- `dotcl:make-condition-variable`, `dotcl:condition-wait`, `dotcl:condition-notify`, `dotcl:condition-broadcast`, `dotcl:condition-variable-p`: condition variables.
- `dotcl:make-semaphore`, `dotcl:signal-semaphore`, `dotcl:wait-on-semaphore`, `dotcl:semaphore-p`: semaphores.
- `dotcl:compare-and-swap`, `dotcl:atomic-incf`, `dotcl:atomic-decf`: atomic operations on a place. On a cons field named by a standard accessor (`car`, `cdr`, `first`, `rest`, `cadr` and the other `c[ad]r` compositions, `second` to `tenth`, `nth`) they are lock-free, an interlocked compare-exchange on the cons; on any other place they take one global lock.
- `dotcl:make-atomic-long`, `dotcl:atomic-long-value`, `dotcl:set-atomic-long-value`, `dotcl:atomic-long-cas`, `dotcl:atomic-long-incf`, `dotcl:atomic-long-decf`, `dotcl:atomic-long-p`: a 64-bit cell with atomic operations.
- `dotcl:call-on-main-thread`, `dotcl:main-thread-p`: run a function on the thread the process started on, which macOS UI work needs. [UI threads](dotnet-package.md#ui-threads)
- `dotcl:set-parallel-eval`, `dotcl:parallel-eval-p`: let `eval` and `compile` run on several threads at once instead of one at a time.

Asynchronous code:

- `dotcl:async`, `dotcl:await`: write a body that waits for .NET tasks without blocking a thread; `async` evaluates to a task. Unlike `dotnet:await`, which blocks.

Memory:

- `dotcl:gc`: run a collection and the pending finalizers. With no arguments it collects every generation; `:full t` does the same, `:full nil` collects generation 0, and `:gen n` collects up to generation `n`.
- `dotcl:gc-stats`: collection counts per generation, heap size, bytes allocated, and the total time the collector has paused the process in internal time units (as `sb-ext:*gc-run-time*`).
- `dotcl:make-weak-pointer`, `dotcl:weak-pointer-value`, `dotcl:weak-pointer-p`: weak pointers.
- `make-hash-table :weakness` and `dotcl:hash-table-weakness`: weak hash tables (`:key`, `:value`, `:key-and-value`, `:key-or-value`).
- `dotcl:finalize`, `dotcl:cancel-finalization`, `dotcl:run-finalizers`: run a function after an object is collected.
- `dotcl:make-pinned-vector`, `dotcl:pinned-vector-address`, `dotcl:unpin-vector`: a vector the collector does not move, so native code can use its address. `(dotcl:make-pinned-vector length element-type &key alignment)` puts element 0 at a multiple of `alignment` bytes (a power of two up to 65536); it is still an ordinary simple vector, not a displaced one. `adjust-array` gives it unpinned storage, as without `:alignment`.
- `dotcl:pinned-vector-p`: true for a pinned vector whose storage has not been replaced (by `adjust-array`); never signals.

Packages:

- `dotcl:add-package-local-nickname`, `dotcl:remove-package-local-nickname`, `dotcl:package-local-nicknames`, `dotcl:package-locally-nicknamed-by-list`: package-local nicknames; `defpackage` takes `:local-nicknames` too.
- `dotcl:lock-package`, `dotcl:unlock-package`, `dotcl:package-locked-p`: package locks. Redefining an external symbol of a locked package signals `package-error`.
- `dotcl:without-package-locks`, `dotcl:*package-locks-disabled*`: suspend the locks for a body.

Introspection and debugging:

- `dotcl:function-lambda-list`: the lambda list of a function or macro. [Using libraries](libraries.md#what-ships-with-dotcl)
- `dotcl:function-name`: the name of a function object: the symbol of a global function, `(setf symbol)` of a setf function, the name of a generic function, and `nil` for a closure, a lambda or anything that is not a function.
- `dotcl:function-source-location`: the file and line where a name was last defined.
- `dotcl:*evaluator-mode*`: `:compile` (the default) sends `eval` of a compound form through the CIL compiler; `:interpret` sends it through the tree-walk interpreter, which needs no code generation. A build without code generation always interprets, whatever this says. Test whether a build can generate code with `(member :dotcl-emit *features*)`; the variable answers `:compile` on both.
- `dotcl:watch-fdefinition`: call a function after each change to a symbol's global function definition (a debugger re-wrapping a redefined function).
- `dotcl:definition-sources`: every recorded definition of a name (function, macro, compiler macro, generic function and each method, variable, class, type, method combination, ...; a package's `defpackage` given its name), each with its kind, file and line.
- `dotcl:definition-source`: the file and line where a function, macro function, generic function, method, class or package object was defined.
- `dotcl:record-definition-sources`: attribute the definitions in a form to a file and line, for a tool that compiles one form at a time.
- `dotcl:*source-path-map*`, `dotcl:register-source-root`: where a fasl's source is. `compile-file` writes the source path of each definition into the fasl. A build that must give the same bytes wherever the checkout is sets `dotcl:*source-path-map*` to a list of `(from . to)` strings (or the environment variable `DOTCL_SOURCE_PATH_MAP`, `"from=to;from=to"`, when the variable is NIL); a leading `from` directory in a recorded path is replaced by `to`, the longest `from` winning. A package's fasls use `/dotcl-src/NAME/...` for the library NAME. `(dotcl:register-source-root "NAME" "/real/directory")` says where that library's source is on this machine, so `dotcl:function-source-location` and `dotcl:definition-sources` answer with real files. `(require "NAME")` of a contrib module registers the directory its fasl was found in, and a system ASDF has loaded is found through `asdf:system-source-directory`.
- `dotcl:compiler-condition-source`, `dotcl:*compiler-context*`: where a condition signalled during compilation came from. Inside a handler for a warning or error from `compile-file` or `compile` (or a warning during `load` of source), `(dotcl:compiler-condition-source)` and `dotcl:*compiler-context*` describe the current top-level form and the subform being compiled, as a plist: `:file`, `:line` and `:position` (the top-level form's 1-based line and 0-based character offset), `:subform-line` and `:subform-position` (the innermost source form the compiler knows, when it does), `:form` and `:top-level-form`. `(dotcl:compiler-condition-source condition)` returns the position saved when that condition was signalled, so it can be read after the handler has returned. The undefined-function and undefined-variable warnings that `compile-file` reports at the end of a compilation unit carry the position of the first use. NIL outside compilation.
- `dotcl:who-calls`, `dotcl:who-is-called-by`: cross references between functions.
  `dotcl:who-references`, `dotcl:who-sets`, `dotcl:who-binds`: the definitions that read, assign
  or bind a global variable; `dotcl:who-macroexpands`: the ones that expand a global macro.
  A DEFMETHOD body is named `(defmethod name qualifier... (specializer...))`, a macro's expander
  `(macro-function name)`, a top level form of a file `(:top-level-form file line)` and
  `(compile nil ...)` `(lambda lambda-list :in file)`. Standard functions and macros
  (`print`, `car`, `when`, ...) are recorded too. Recorded when code is compiled;
  `dotcl:*record-xref*` NIL turns the recording off, `dotcl:*record-xref-standard*` NIL only
  that of the standard functions and macros the compiler lowers itself.
  The fasls that ship with dotcl (asdf, the contrib libraries) are built with it off, so these
  answer for code you compile or load from source, not for those.
- `dotcl:typexpand-1`, `dotcl:typexpand`: expand a `deftype`.
- `dotcl:valid-type-specifier-p`: true if the object is a well-formed type specifier, else false; never signals. It checks the arguments of a compound specifier (the bounds of `integer`, the dimensions of `array`, the lambda list of `function`) and expands `deftype`s (a failing or self-referential expander gives false). As `sb-ext:valid-type-specifier-p`.
- `dotcl:symbol-global-value`: the global value of a symbol, ignoring dynamic bindings; a place.
- `dotcl:charpos`: the column an output stream is at.
- `dotcl:pretty-stream-p`: true for the stream of a logical block being pretty printed, including the stream a `print-object` method or a condition report is handed inside one; as `sb-pretty:pretty-stream-p`.
- `dotcl:backtrace`, `dotcl:backtrace-with-args`, `dotcl:print-backtrace`: the Lisp call stack.
- `dotcl:frame-locals`, `dotcl:print-frame-locals`, `dotcl:frame-specials`: a frame's lexical variables (when compiled with `dotcl:*emit-frame-locals*` true) and the dynamic bindings in effect. [The REPL](repl.md#when-a-form-signals)
- `dotcl:*debug-stacktrace*`: print the .NET stack trace with an unhandled error.
- `dotcl:*invoke-debugger-hook*`: a function of two arguments, the condition and the hook, called by `invoke-debugger` before `*debugger-hook*`, with itself bound to NIL during the call, as `sb-ext:*invoke-debugger-hook*`; `break` is seen too. If it returns normally the debugger still runs.
- `dotcl:*foreign-callback-handler*`, `dotcl:*foreign-callback-propagate*`: what happens to a Lisp error inside a callback from .NET. [Delegates and callbacks](dotnet-package.md#delegates-and-callbacks)
- `dotcl:jit-disassemble`: the native code of a function; needs the `dotcl-jitdisasm` module.

Compiling and shipping:

- `dotcl:save-application`: bundle sources into a FASL or an executable. [Packaging an app](dotcl-pack.md)
- `dotcl:build-library`: write the .NET library a `dotnet:library` form defines, from files or from an ASDF system (`:system`), after loading the assemblies it references, compiling in the functions of those sources its bodies reach; what `dotcl build-library` and the SDK's `LispLibrary` / `LispSystem` items run. [Building the library](define-class.md#building-the-library-from-a-project-or-the-command-line)
- `dotcl:combine-fasls`: one FASL that loads several; what `uiop:combine-fasls` calls.
- `dotcl:fasl-version-mismatch`, `dotcl:fasl-version-mismatch-pathname`, `dotcl:fasl-version-mismatch-built-by`, `dotcl:load-as-is`: the error LOAD signals for a FASL another dotcl compiled; the restart `dotcl:load-as-is` (or `continue`) loads it anyway, except when it needs a newer `DotCL.Runtime`. ASDF's `load-op` compiles such a file again instead.
- `dotcl:fasl-host-mismatch`, `dotcl:fasl-host-mismatch-pathname`, `dotcl:fasl-host-mismatch-features`, `dotcl:*warn-host-dependent-fasl*`, `dotcl:*host-feature-ignore*`, `dotcl:fasl-host-features`: `compile-file` records the host-dependent features (`:x86-64`, `:windows`, `:64-bit`, ...) that `#+` / `#-` examined, with their truth, in the FASL. LOAD warns `dotcl:fasl-host-mismatch` when one is true or false differently on this host (the FASL still loads); bind `*warn-host-dependent-fasl*` to NIL to silence it, or list features in `*host-feature-ignore*` while compiling to leave them out of the record. `fasl-host-features` reads the record (an alist of keyword and truth) from a FASL without loading it.
- `dotcl:*compile-r2r*`, `dotcl:*load-r2r*`, `dotcl:write-r2r-sibling`, `dotcl:r2r-stats`: ahead-of-time compiled siblings of FASLs. [ReadyToRun](readytorun.md)
- `dotcl:package-rid`: the portable RID (`linux-x64`, `osx-arm64`, `linux-musl-x64`, ...) that compiled packages are made and looked up for. [Libraries](libraries.md)
- `dotcl:precompiled-only`: refuse to generate code at run time, so only precompiled code runs. [Embedding dotcl](embedding.md#without-run-time-code-generation)
- `dotcl:register-assembly-path`, `dotcl:register-native-path`: tell the assembly resolver where a managed or native library is.

Text and octets:

- `dotcl:string-to-octets`, `dotcl:octets-to-string`: encode a string to a `(simple-array (unsigned-byte 8) (*))` and back, as in `sb-ext`. `:external-format` takes what `open` takes and defaults to UTF-8; `:start`, `:end`, and `:null-terminate` for encoding. A character that cannot be encoded, or bytes that are not valid in the format, become the format's replacement character.

Numbers:

- `dotcl:decimal`, `dotcl:decimalp`: the `System.Decimal` type. [Numbers](numbers.md#decimal)
- `dotcl:double-float-positive-infinity`, `dotcl:double-float-negative-infinity`, `dotcl:double-float-nan`, and the same three for `single-float`: constants that cannot be written as literals.
- `dotcl:float-nan-p`, `dotcl:float-infinity-p`: tell a NaN or an infinity (either sign) from a float number; the argument must be a single or double float. Floating-point arithmetic in dotcl does not trap, so an overflow is an infinity and `0.0/0.0` a NaN, and these are how a program sees such a value.
- `dotcl:with-float-traps-masked`: `(dotcl:with-float-traps-masked (:overflow :invalid) body...)` runs the body. There are no traps to mask, so it only exists for code written around arithmetic that traps on other implementations.

Profiling:

- `dotcl:alloc-report`, `dotcl:alloc-stacks`, `dotcl:alloc-reset`: per-type allocation counts and sampled stacks, with `DOTCL_ALLOC_PROF=1`. [Profiling](profiling.md#allocation-rather-than-time)
- `dotcl:phase-report`, `dotcl:phase-reset`: where `compile-file` spent its time, with `DOTCL_PHASE_PROF=1`.

## Elsewhere

- The command line, `--load`, `--eval` and shebang scripts: [Writing scripts](scripting.md).
- The REPL's commands and init file: [The REPL](repl.md).
- `dotcl pack`, which turns an ASDF system into a .NET tool: [Packaging an app](dotcl-pack.md).
- Running Lisp inside a .NET program (`DotclHost`): [Embedding dotcl](embedding.md).
- Compiling `.lisp` files in a .NET build (`DotCL.Sdk`): [SDK and MSBuild properties](sdk.md).
- Where dotcl differs from the standard or from SBCL on purpose: [Deliberate deviations](deviations.md).
