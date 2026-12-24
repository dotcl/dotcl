# Releases

User-facing release notes for dotcl. Each section corresponds to a tagged
release on the public mirror (dotcl/dotcl).

## v0.1.39 -- 2026-12-23

This release makes ratio, integer and typed numeric code, structures, streams, generic functions and .NET calls
allocate less and run faster, makes more wrong arguments signal errors, fixes several concurrency bugs, and
changes how decimals are written.

### Upgrading

- **Decimals are written and printed as `1.50m0`, and only so.** `[sign] digits . digits m [sign] digits` is an ordinary
  number token, read in every readtable, and printing a decimal gives the same token back with its scale kept: `1.50m0`,
  and `15.m0` for scale 0. The decimal point and the exponent are both required. The digits are always base 10, whatever
  `*read-base*`, `*print-base*` and `*print-radix*` are. The value is the mantissa times ten to the exponent, and the
  scale is the number of fraction digits less the exponent (never below 0): `1.50m0` keeps its trailing zero (scale 2),
  `1.50m1` is `15.0` (scale 1) and `1.5m1` is `15` (scale 0). A literal that does not fit a `System.Decimal`, or whose
  scale would exceed 28, is a reader error. `1m0` (no point) is still an ordinary symbol, or an integer in base 23 and
  up, as before. A decimal is also written into a fasl and read back by another process.
- **`#m1.50` and `#m"1.50"` are gone, and `#M` is no longer defined in any readtable**: a program or a library may
  define its own `#M` (a `named-readtables` `(:merge :standard)` that adds `#M` works). Replace `#m1.50` by `1.50m0` and
  `#m15` by `15.m0`; to make a decimal from a string use `(read-from-string "1.50m0")` or `(coerce 3/2 'dotcl:decimal)`.
- **More wrong arguments and malformed forms signal errors**: assigning a non-package to `*package*` is a
  TYPE-ERROR; `format` rejects `~:[` with fewer than two clauses, `~?` without its argument list, a repeated
  modifier, a colon or at-sign a directive does not define, and a `V` parameter that is not a real number, a
  character or NIL; `~<...~:>` with no argument left signals instead of reading NIL; `make-pathname` and `logical-pathname`
  reject components of the wrong type; `(concatenate 'cons)` of nothing and `rassoc` on a non-cons element signal;
  `error` and `signal` with a condition object and further arguments signal a TYPE-ERROR; `make-array` rejects an
  invalid `(unsigned-byte s)` element type; a `declaim`ed special with a type checks its value in `set`, `progv`,
  `let` and `defvar`.
- **Declared types are checked at binding**: a `let`, `let*`, `multiple-value-bind`, `destructuring-bind` or `&aux`
  variable bound to a value of another type is a TYPE-ERROR (0.1.38 went on); `(safety 0)` does not check.
- **Numbers**: an integer too large for a double is a FLOATING-POINT-OVERFLOW in `/`, `sqrt` and `expt` (not an
  infinity); a bignum past the double range is less than an infinity, not equal to it; the imaginary part of an
  infinite or NaN float is a float zero; complex `atanh`, `atan`, `asin`, `acos` and `asinh` follow Kahan's
  formulas (poles, large and tiny parts, signs of zero).
- **Array classes**: methods on `simple-vector`, `simple-string` and `simple-array` are chosen only for simple arrays, and
  `(class-of "abc")` is the class `simple-string`, not `string`; methods on `string` and `vector` still apply.
- `./` at the start of a namestring stays in the directory: `(merge-pathnames "./x" "/a/")` is `/a/./x`.
- **Foreign calls**: a Lisp string passed as a pointer is freed when the call returns, so a C function that keeps the
  pointer (`putenv`) needs memory you allocate yourself; an `:int` argument has to be an integer that fits (`nil` and
  `t` are for `:bool`).
- **Output**: `print` and `prin1` no longer flush a file stream each time, and standard output to a pipe or a file is
  written at a newline, before a read from standard input, and at exit; use `finish-output` to have it earlier.
- `compile-file` signals a read error to the handlers around it before it returns failure; `dotnet:mem-write` of a value
  that does not fit is a TYPE-ERROR.
- A Gray character input stream needs a `stream-unread-char` method for `(peek-char t s)` and `(peek-char #\x s)`, as in the
  Gray streams proposal.
- **REPL**: the REPL and debugger prompt print every value a form returns, one per line, and nothing for `(values)`.
- The expansion of a `deftype` is kept: `typep`, `typecase` and `check-type` have the one from when they were compiled, and
  `make-array` and `make-string` the first one. After changing a `deftype`, compile the functions that use it again; after
  changing a variable its expansion reads, evaluate the `deftype` again first.
- **C# hosts**: `LispStringOutputStream` is sealed, `LispCondition.CompilerSource` is no longer public, and
  `ByteTrackingReader.TryReadLineAscii` is replaced by `TryReadLineChars`. `DotclHost` is unchanged.

### Added

- `dotcl:float-nan-p`, `dotcl:float-infinity-p`, `dotcl:with-float-traps-masked`, `dotcl:with-timeout` and
  `dotcl:timeout-error` (the body that runs too long gets the error in its own thread; cleanups run; calls nest),
  `dotcl:unix-time` (seconds and nanoseconds), `dotcl:function-name`, `dotcl:stream-fd`, and `dotcl:last-errno`
  (the errno a foreign call left, per thread).
- `dotcl:process-kill` sends SIGTERM by default and kills after a grace period; it takes a signal.
- `dotcl:async` accepts `if`, `when`, `cond`, `case`, `and`, `or`, `setq`, an `await` in a call argument or a `let`
  binding, `multiple-value-bind`, and `dotimes` / `dolist` / `do` / `loop` / `block` / `tagbody` loops with an
  `await` in the body; `dotcl-async` has a green-thread backend.
- `inspect` is an interactive inspector (numbered components, descend, up, evaluate, quit); `describe` of a function
  defined in a file names that file.
- `load`, `compile-file` and `dotcl --load` skip a first line that starts with `#!`. An application fasl started
  with `dotcl app.fasl a b` gets `(a b)` from `uiop:command-line-arguments`.
- `save-application :executable t` embeds the ReadyToRun core when it sits beside `compiler/dotcl.core` (start
  0.65 to 0.25 s).
- `dotcl-dap` (debug adapter for editors): `launch` works like `attach`, with an optional token, `dotcl/eval` and
  `dotcl/loadFile`; `jack-in-lite.lisp` starts it for an editor (token required). Also `completions`, `setVariable` (the debugger's copy
  of a local), breakpoints in `defmacro`, and conditions and `evaluate` that read symbols in the frame's package.
- **.NET interop**: a name that is not a member of an enum parameter's type is a type error that lists the members;
  extension methods and properties with arguments (`match.Groups[1]`) work and have clearer messages; a `void*`
  result is an integer address and an integer is accepted for a `void*` parameter; `dotnet:mem-read-utf8` and
  `dotnet:alloc-utf8`; a member two interfaces declare takes the one that hides the other (`Request.Headers`); an
  omitted trailing argument takes its default from the base declaration when an override does not repeat it.
- **MOP**: a class made with `make-instance` on a metaclass defines the reader and writer methods of its direct
  slots; custom slot-definition classes run their `initialize-instance` methods; the `finalize-inheritance` methods of a
  custom metaclass run at the first `make-instance` or subclass definition, as in SBCL; `no-primary-method` is called
  when methods apply but none is primary.
- **Library compatibility**: the library status table (`docs/library-status.md`, Quicklisp 2026-01-01, published dotcl
  dist) has 437 rows, 179 `ok` (the library's own test suite passed), up from 169 of 425 in 0.1.38; of the rows in both,
  17 became `ok` and 13 no longer are, each with its reason in the `why` column.

### Faster

Against v0.1.38 on one Linux x64 machine, the geometric mean of the run time is 0.26 over 7 typed numeric benchmarks
(matrix multiply 0.05), 0.73 over 63 basic operations and 0.79 over 21 typical programs, none of which is slower. Slower:
`gethash` of a fixnum key 34 to 46 ns, `assoc` over 10 pairs 26 to 41, `pop` 12 to 18, `member` of 10 20 to 23, `nth` 15
to 18, and some calls of small functions by 8 to 20 percent. Also slower than v0.1.38 in cl-bench on an arm64 Mac: about
30 percent for a CLOS method-combination benchmark and 10 percent for a double-float loop. The numbers below are one
before/after measurement per change, on the maintainer's machines.

- Rationals: a ratio whose parts fit a long is computed as two longs: `+` of two small ratios 91 to 48 ns, `floor` of one 64 to 31 ns.
- Integer arithmetic on int64: `(mod (+ a i) d)` 7.5 to 1.9 ns, `(ceiling x 60)` 8.83 to 1.31 ns, `(floor (* (+ a i) b) d)`
  16.57 to 6.58 ns, `(incf s (logcount i))` over 3M calls 62 to 7.6 ms, `(ldb (byte n p) x)` with a variable size about
  100 to 19 ns.
- Loops: a `do` counted up to a fixnum variable 5.30 to 0.94 ns per iteration; a type-declared `make-string` filled in a loop
  4.13 to 1.04 ms; `(reduce #'+ v)` over 1e6 doubles 18.1 to 1.0 ms.
- A `loop` with several arithmetic `for` clauses or `with` variables keeps its counters on raw integers behind a guard
  whatever their initial values (chipz's `copy-match` over 1000 steps 77 to 56 us, a 64 KB zlib inflate 5% faster;
  inflating a run of zero bytes allocates about one sixth as much).
- Bit operations in a loop (chipz's `read-bits`): `(ldb (byte s p) x)` with a size variable the compiler proves to be
  below 63, and a `prog1` or `progn` whose value is a fixnum, are computed on raw integers; a `logxor` of such an `ldb` over 1000
  steps 6164 to 647 ns, chipz `read-bits` 6451 to 2340 ns.
- Structures: `incf` of a fixnum slot 9.8 to 0.56 ns with no allocation, a read through `:include` 5.2 to 3.1 ns,
  `atomic-incf` and `compare-and-swap` of a slot or an `svref` no longer take a lock (70.4 to 28.6 ns).
- Non-local exits: `throw` inside typed code no longer raises an exception (cl-bench ctak 48 to 1.2 ms), and a
  `return-from` out of an `unwind-protect` cleanup is a jump (3106 to 20 ns).
- `handler-bind` builds its binding array once per frame and the handler stack is an array: a `handler-bind` in a loop
  32.6 to 18.9 us per 1000 entries (`#'identity` as the handler 28.5 to 14.1).
- A small local function (`flet` or `labels`) whose `declare` carries `optimize` is substituted at its call sites: an
  `flet` with `(optimize (speed 3))` 8.9 to 2.1 us per 1000 calls. `typep` and `typecase` of a `deftype` written with
  arguments, such as `(index 5000)`, are answered from a test built once: 22066 to 119 ns per 16 values.
- Generic functions and `make-instance`: a dispatch on EQL values scans its cache once (cl-store restore 950 to
  471 ms), `slot-value` with a computed name 34 to 5.0 ns, a five-slot `make-instance` 38 to 31 ns, a ContextL layered
  call 176 to 120 ns, and `make-instance` of a class with an `:around` method of `initialize-instance` 183 to 127 ns (the
  same for `shared-initialize` and an `:around` that calls `call-next-method` with `apply`).
- Streams and strings: `read-line` and `read-char` on UTF-8 and UTF-16 files decode in blocks (`read-sequence` of Japanese
  text 30 to 2013 MB/s), `string-equal` of long strings 2.86 to 0.11 ns per character, `(elt string i)` and `(setf (elt string i) ch)` with a fixnum
  subscript 6.25 and 5.89 to 2.91 ns (cxml's string buffer store 21% faster), `search` of two strings
  3.98 to 0.63 ms per 20000, `(format nil "~,2F" x)` 369 to 308 ns, `(setf gethash)` 15.3 to 12.8 ns.
- Arrays and sequences: a 64M-bit `subseq` of a bit vector 329 to 4.5 ms, `make-array :initial-element` of 1M octets
  1.57 to 0.026 ms, `remove-duplicates :test #'string=` of 20000 strings 840 to 1.3 ms.
- .NET interop: `dotnet:invoke`, `dotnet:static` and `dotnet:new` answer from a call table (LINQ `Where(function)`
  6.1 to 0.2 us and `Select(function)` 7.2 to 1.4 us, `StringBuilder.Append` 177 to 101 ns).
- Loading: bundled contrib systems are found by one search (903 lookups 200 to 9 ms), reloading a fasl 0.26 to
  0.031 s, `(expt 2 100000000)` 83 s to 6 ms.
- Libraries: babel's UTF-16 decoder about 5%, cxml's string sink about 4.5%, `cl-ppcre` `do-matches` about 4%,
  `str:contains?` 5.35 to 1.93 ms.

### Fixed

- `setq` and `multiple-value-setq` could skip the assignment when an `inline` function left by `return`.
- The `end-of-file` error of an unbalanced source file read by `load` or `compile-file` names the file: `Unexpected end of
  input in list (the "(" opened at line 2, column 10 is never closed) in /path/bad.lisp`, so a broken system in the middle
  of a `ql:quickload` dependency chain can be found. A `handler-bind` around `compile-file` now sees it as well.
- The REPL starts the value of a form on a fresh line: `(princ "abc")` no longer prints `abc"abc"`.
- `(sleep 60)` at the REPL can be stopped with Ctrl+C: `sleep` waits in 50 ms slices and checks for the interrupt after
  each (the total length is unchanged).
- A script read from a pipe is run whole: `echo '(print 1)' | dotcl /dev/stdin` and `dotcl <(cmd)` no longer exit silently.
- Method combination objects are one per name and `equal` options, and are instances of the `metaobject` class tree: `generic-function-method-combination` and `find-method-combination` return the same object.
- An error that nothing handles in a worker thread ends only that thread (its `join-thread` returns NIL); set `*debugger-hook*` to a function that calls `dotcl:exit` if you want it to end the process with a non-zero status.
- `destroy-thread` now ends a thread that is accepting connections or waiting in `usocket:wait-for-input`, and waits
  up to 250 ms for it to unwind, so a server stopped from another thread releases its listening socket.
- A weak hash table no longer loses entries whose key or value is a fixnum, a character or a single float when the garbage collector runs; these values are not collected, as in SBCL.
- `~F`, `~E`, `~G` and `~$` of an integer or ratio too large for a single float signal FLOATING-POINT-OVERFLOW instead of printing `Infinity` or a garbled string, as SBCL does.
- `~E` of zero with a scale factor prints the mantissa `0.d` and the exponent `1-k` (`(format nil "~,2,2,3E" 0.0)` gives `0.0e-02`), as SBCL does, not a row of zeros with `e+00`.
- `slot-missing` and `slot-unbound` have a default method, and `slot-missing` dispatches on its instance: a `:before` method alone no longer ends in "No primary method", and a method on one class is no longer run for an instance of an unrelated class.
- Redefining a class while other threads call `make-instance` or read slots, or call `shared-initialize` or
  `reinitialize-instance` on its instances, no longer raises index errors.
- A receive timeout on a connection the peer already reset is not an error: one reset client no longer kills an acceptor.
- A `defun` of five or more fixnum parameters compiles to a valid program; a circular literal no longer hangs the compiler.
- `abs` and `signum` of a masked integer read the exact operand (`(logand (signum (ash a 5)) 255)` was 1 and is 255).
- A struct accessor `setf` stores into the object the structure form named, even when the value form assigns that
  variable.
- `format`: `~D ~B ~O ~X` of a non-integer, `~_` `~I` and `pprint-newline` on a stream that wraps the block's
  stream. A shared cons under a user pprint-dispatch entry is printed as `#n#` the second time.
- An integer that does not fit the declared width of an `ffi` argument is an error, not its low bits; a string
  passed to `dotnet:%ffi-call` as a pointer is freed after the call.
- A compiler warning names the file, line and definition (`file:` and `in:` lines), also in `load` and project builds.
- `dotnet build` of a second copy of a project, for example in another Git worktree, no longer fails with "that name
  resolves to" the first copy: a build does not use the systems an earlier build left in the MSBuild process.

### Thanks

- Douglas P. Fields, Jr. -- for reporting that FSet from the dotcl dist did not compile against Quicklisp 2026-11-29,
  and for asking for check-it and cl-quickcheck in the library status table.

## v0.1.38 -- 2026-11-23

This release makes more malformed code and wrong arguments signal errors,
brings `format`, the pretty printer, the reader and `subtypep` closer to the
standard, and makes many built-in functions and typed numeric loops allocate
less. Some code that was accepted before now signals; see Upgrading. It also
adds `dotcl-posix` and language-server completion, and extends .NET interop.

### Upgrading

- **Malformed definitions signal PROGRAM-ERROR**: `defclass`, `defgeneric`,
  `defmethod`, `define-condition`, `defstruct`, `define-method-combination`,
  `with-slots`, `with-accessors`, `restart-case`, `restart-bind`, the lambda
  list of `destructuring-bind`, a number or string used as a place, a
  `let` that binds a variable twice, a duplicate `tagbody` tag, `(list*)`.
  A `defstruct` or `define-condition` of a COMMON-LISP symbol is refused.
- **Constants and locked names**: `defparameter` / `defvar` of a constant,
  `define-symbol-macro` of a special or constant, `set` / `(setf symbol-value)`
  of a constant, and `progv` on a constant signal an error. `unintern` and
  `rename-package` on COMMON-LISP signal PACKAGE-ERROR.
- **Wrong arguments to built-ins signal TYPE-ERROR** instead of being
  ignored: `:count` of `find` / `position` / `count`, a package name that is
  not a string designator, `write` keywords such as `:case` and `:base`, set
  operations on a non-list, `coerce` of a dotted list, `byte`, non-integer
  `:start` / `:end`, invalid `make-array` options, `read-char` or
  `write-string` on a stream of the wrong direction. Many messages now name
  the value and the expected type, as SBCL does.
- **An array of rank other than 1 is not a sequence**: `(length (make-array
  '(2 2)))` signals instead of returning 4.
- **`make-instance`**: a key that only appears in `:default-initargs` and is
  not a valid initarg is an error; `make-condition` rejects a non-condition
  class. `print-object` methods that are only `:around`, `:before` or
  `:after` now take effect. `(funcall nil)` and `(funcall t)` signal
  UNDEFINED-FUNCTION.
  `funcall` / `apply` of a symbol no longer reach the COMMON-LISP function
  of the same spelling from another package.
- **Reader**: `:::x`, `cl:::car` and a token that ends in a package marker are
  READER-ERRORs, as are `#:` before an integer and a ragged `#nA`.
- **Numbers**: an integer or ratio too large for a float signals
  FLOATING-POINT-OVERFLOW in `float`, `coerce`, mixed arithmetic, `sqrt`,
  `expt` and `atan`. At `(safety 3)` a `setq` of a declared variable is
  checked.
- **Changed output**: `char-name` gives the Unicode name in upper case
  (`#\GREEK_SMALL_LETTER_LAMDA`; `Nul`, `Esc`, `Del`, `Sp`). A float whose
  shortest digits end in an exact tie prints the larger last digit. `sxhash`
  of an integer mixes all 64 bits, so its values differ. Edge cases of
  `~F` / `~E` / `~G` and `~@(` changed to match SBCL.
- **`compile-file`** now warns about argument-count mismatches, duplicate
  definitions, literal type conflicts and `format` argument counts, so
  `failure-p` can be true where it was not. One bad form no longer loses the
  rest of the file. `*macroexpand-hook*` is now called for macros that
  `compile`, `compile-file` and `eval` expand.
- **.NET**: NIL passed where every overload takes a numeric or enum value is a
  type error, not `default(T)`; `dotnet:new` returns NIL for an empty
  `Nullable<T>`; `dotnet:library` DLLs no longer export `CompiledModule` and
  the data-blob types.
- **`save-application :r2r nil`** now turns ReadyToRun off; it was ignored.

### Added

- **Better first-day messages.** An unclosed paren or string says where it
  began; a missing `(require "quicklisp")` is named; a mistyped `-e` gets a
  suggestion. Running out of memory in a script reports Heap exhausted
  (STORAGE-CONDITION); the docs say how to cap the heap.
- **`dotcl-lsp`** answers completion, signature help and go-to-definition.
- **`dotcl-posix`** (macOS and Linux): pseudo-terminals, process spawning in a
  pty, `kill` and `wait-pid` through libc.
- `map-environment-variables`, `-functions`, `-blocks` and `-tags` for code
  walkers; `launch-process :on-exit`; `dotcl:interactive-interrupt` exported;
  `dotcl:gc :full` / `:gen`.
- **.NET interop**: `error` can signal a .NET exception object; `length`,
  `elt`, `map` and the sequence functions read .NET arrays and collections; a
  pathname is accepted where a method takes a string; generic type arguments
  are inferred for `Task.Run` with a `Func<int>`, LINQ and `System.Array`
  methods; `[Flags]` enums combine with `logior`; ratios and bignums go to
  `double` parameters; types are found in NuGet assemblies such as EF Core
  Sqlite. `dotnet:library` writes XML documentation and throws typed
  exceptions.

### Faster

Numbers are single before/after measurements from when each change was made,
on the maintainer's machines; they were not re-run against v0.1.37.

- Reading a child process's output line by line: 1,000,000 lines 8.3 s to
  0.64 s.
- `eval` of a `defun`: 2.5 ms to 0.3 ms.
- Compiling nested integer arithmetic 900 levels deep: 2.8 s to 0.12 s.
  `cond` and `case` with 10000 clauses now compile, in time linear in them.
- Loading 20000 functions that call the same names: 23 s to 0.3 s. A file of
  `trivia` `match*` clauses that took 900 s+ to load takes 7 s.
- Typed numeric loops: undeclared `double-float` and integer variables stay
  unboxed in more shapes (a Mandelbrot kernel 95 to 4 ms, 202 MB to none).
- Printing a bignum: 3^1000000 5.16 s to 0.49 s.
- Calls with `&optional`, `&key` or `&rest` build no argument array:
  `(funcall #'+ 1 2 3)` 49 to 11 ns.
- `make-instance` of a class with `:before`, `:after` or `:around` methods
  uses the fast path: 326 to 71 ns.
- `typep` of a constant compound type: `(and sequence (not list))` 35 to
  2.8 ns. `reverse`, `nreverse` and `subseq` of a vector copy a block.
- A self tail-recursive `labels` called once is a loop: 610 to 310 ns.
- File output uses a 64 KB buffer (binary write 0.255 s to 0.13 s). The GC
  gen0 budget is 64 MB by default.
- Library kernels: `ironclad` SHA3 1857 to 14.5 ns per byte, `alexandria`
  `shuffle` of 16000 elements 311 to 5 ms.

### Fixed

- **Pretty printer and `format`**: per-line prefixes, fill and mandatory
  newlines, nested blocks, `*print-circle*`, `*print-lines*`, `~@<...~:>` and
  `~&` inside logical blocks now follow SBCL in the cases that differed;
  `~$` keeps the sign of negative zero.
- **Reader and printer**: `KEYWORD:NAME` for a new symbol,
  `set-macro-character` with NIL, nested `#+` / `#-` in a skipped form,
  symbol bars, and case mapping that does not depend on the host's ICU.
- **Types**: `subtypep` decides many more cases (disjoint classes, integer and
  rational ranges, `(not (not x))`, array type names); a bare `*` is the type
  T; `upgraded-array-element-type` returns one value.
- **CLOS and MOP**: `defgeneric` redefinition replaces the method
  combination; `ensure-class` keeps the slots it is not given;
  `make-instances-obsolete` reaches subclass instances; `allocate-instance`
  methods on `(eql class)` are used; a failed `defmethod` leaves no empty
  generic function; redefining a class from several threads no longer fails.
- **Compiler**: a symbol macro named like a function and a circular literal no
  longer hang the compile; a macro-made `return-from` to a `labels` / `flet`
  block is found; `load-time-value` runs once; `eq` on fixnums above 65535
  compares values; a `defun` in `eval-when` is not installed by `load` before
  the forms ahead of it; a self call inside `handler-case` runs under it.
- **Streams and pathnames**: echo, broadcast and synonym streams,
  `file-position` after `unread-char`, `:replacement` in an external format,
  `directory` following `..`, logical pathnames, wild characters in names.
- **Threads and fasl**: `typep` from 50 threads no longer fails with a
  duplicate key; on Unix one Ctrl-C raises one INTERACTIVE-INTERRUPT;
  literals shared between `make-load-form` instances stay shared; a function
  loaded from a fasl names its parameters in the package being loaded into.
- **Misc**: a `defpackage` redefinition drops old nicknames and a failed one
  leaves no half-made package; `adjust-array` of a simple string, `maphash`
  with a function name, `#'(setf car)`, `decode-universal-time` in a DST overlap.
- A `save-application :executable` no longer recompiles contribs at every start.
- Recompiling a system in one process keeps far less memory (ironclad reload
  loop 4.0 MB to 0.37 MB per round).

### Known issues

- Code compiled at the default safety does not check a `let` variable's
  declared type at the binding, and `svref` / `schar` read from a non-simple
  array. Both are listed in docs/deviations.md.
- A build without ReadyToRun starts 8-14% slower than v0.1.37 (a hello script
  289 to 328 ms on one machine), because the core file is 17% larger. The
  ReadyToRun build that is shipped starts as before (hello 106 to 108 ms).

## v0.1.37 -- 2026-11-07

This release makes common operations faster and many built-in forms stricter.
Malformed special forms and wrong arguments to built-in functions now signal
errors where they were accepted before, so code that relied on that may stop
working; see Upgrading. The metaobject protocol is closer to AMOP, and a
`.fasl` and the `nupkg` files are now partly reproducible.

### Upgrading

- **Malformed special forms and standard macros signal PROGRAM-ERROR**: dotted
  forms (`(and . x)`, `(case x . y)`), a wrong number of arguments to `quote` /
  `if` / `the` / `function`, bad `let` / `do` / `dotimes` / `dolist` / `prog` /
  `cond` / `block` / `return-from` / `go` / `throw` / `catch` / `handler-case` /
  `restart-case` forms, declarations after the body of `let`, `flet`, `labels`
  and `locally`, and repeated lambda list parameters. A `go` or `return-from`
  to a block or tagbody that has exited is a CONTROL-ERROR.
- **`defstruct` rejects bad definitions** (duplicate slots, a redefined
  included slot, a duplicate option, `:include` of an undefined structure or of
  a different `:type`). **`defpackage` rejects unknown options, and `export`
  signals a name conflict.** Invalid type specifiers are rejected by `typep`,
  `subtypep`, `upgraded-array-element-type` and `:element-type`.
- **Argument checks on built-in functions.** `write-char` / `write-string` /
  `write-sequence` to a non-output stream, `read-byte` / `read-char` on the
  wrong kind of stream, out-of-range `:start` / `:end`, `make-string`,
  `digit-char-p`, `find-symbol`, `intern`, `find-package`,
  `encode-universal-time` and `subseq` with a negative start on a list signal
  TYPE-ERROR (PACKAGE-ERROR for a package that does not exist). An index
  beyond `int` or a time beyond the year range signals instead of wrapping.
- **`open` rejects an invalid `:if-exists` / `:if-does-not-exist` value and an
  unknown `:element-type`.** `(compile name nil)`, `(compile nil nil)` and
  `(compile-file f :output-file nil)` are errors.
- **A `format` directive with an unclosed `~[`, `~(`, `~{` or `~<` is an
  error.** `push`, `pop`, `incf` and `decf` check their argument counts, `setf`
  of a standard accessor with the wrong number of arguments is an error, and
  `setq` of a constant is an error.
- **Generic function protocol**: `compute-class-precedence-list` is a generic
  function and a method on a metaclass decides the order; effective slots
  follow AMOP (inherited slots first).
- **`*features*` has `:ansi-cl` and `:ieee-floating-point`**, so `#+ansi-cl`
  branches change.
- **Scripts**: `*debugger-hook*` is NIL (the reporting hook is
  `dotcl:*invoke-debugger-hook*`), and an uncaught error exits after running
  `unwind-protect` cleanups.
- **Pathnames**: on Unix `*`, `?` and `[` in a name read from the file system
  are quoted in a namestring; `probe-file`, `truename` and
  `ensure-directories-exist` signal FILE-ERROR for a wild pathname.
- **A `:utf-16` or `:utf-32` file written without an endianness** skips the BOM
  when read back; `:utf-16be` writes no BOM.
- **A `.fasl` built by dotcl 0.1.34 or later is read without a warning**; one
  built earlier is replaced by the source.

### Added

- **Reproducible builds (partly).** Compiling the same file twice gives the
  same `.fasl` bytes. `dotcl:*source-path-map*` and `DOTCL_SOURCE_PATH_MAP` map
  the recorded source paths, and `make pack` fixes them and the `nupkg` zip
  times. On macOS arm64, two trees give byte-identical `DotCL.Runtime`, `dotcl`
  and `dotcl.osx-arm64` packages. Other platforms, `dotcl pack --system` and
  the version string taken from git are not covered yet.
- **Better errors in scripts.** An uncaught error reports `file:line` of the
  failing Lisp function; `DOTCL_BACKTRACE=1` prints Lisp frames. Reader errors,
  undefined functions and variables carry the position.
- **More of the metaobject protocol.** `defclass`, `defmethod` and `defgeneric`
  go through `ensure-class-using-class`, `add-method` and
  `ensure-generic-function-using-class`; 31 introspection functions are
  generic; `make-method-lambda` returns two values.
- `dotcl:valid-type-specifier-p`, `dotcl:exit`, `(step form)`, `dribble` that
  records, and `trace` that works on COMMON-LISP functions.

### Faster

Numbers are from one Mac (arm64) against v0.1.36, best of five runs.

- `read-line` on a character file: 582 to 76 ns per line. `equal` on lists:
  200 to 18 ns. `parse-integer` of nine digits: 152 to 68 ns.
- `format "~{~a ~}"` over 40000 elements is linear again: 1.38 s to 6 ms.
- A call with up to four `&key` pairs builds no argument array: 112 to 38 ns.
- Typed numeric code boxes less: a five-body n-body step loop allocated 600 MB
  over 500000 steps and now allocates nothing.
- `compile` no longer keeps about 1 KB of memory per call.

### Fixed

- `format ~( ~)` no longer shares the argument list with the directives around
  it; `~E` without a width prints the shortest digits of a single-float.
- A class redefinition that adds a superclass, or slots to a slotless class,
  updates the existing instances; one initarg that fills two slots fills both.
- Loading the same fasl or system again (for example `clear-system` and
  `load-system` after an edit) no longer leaves the old assemblies loaded: the
  second and later loads of a file go into a collectible load context and are
  freed after a garbage collection. The first load of each file still uses the
  ReadyToRun image.

### Known issues

- Not unloaded when a fasl or system is loaded again: the assembly of each
  path's first load, the dynamic assembly of a `defclass` made for .NET
  interop, and the FFI callback assembly. See docs/deviations.md.
- Recompiling a system again and again in one process (edit, `compile-file`,
  load) keeps the literal data that the compiler evaluates, so the managed heap
  grows with every full recompile of a large system. Restart the process after
  many recompiles of a large system.
- Compiling a form with about 10000 clauses fails with "Compile depth limit
  exceeded"; the interpreter handles it.

### Thanks

- David John Cooper -- for four pull requests and for reporting the
  one-initarg-two-slots, class-precedence-list, direct-slot-definition and
  `:supersede` issues.

## v0.1.36 -- 2026-10-31

This release lets you write a .NET library in Common Lisp: the function and
method bodies are compiled into a DLL that needs only the `DotCL.Runtime`
package at run time. The debugger server gains conditional breakpoints and
logpoints, compiler warnings carry their source position, and cross references
cover more of the code. Many built-in functions now check their arguments as
the standard requires, so code that passed wrong arguments without an error may
now signal one; see Upgrading.

### Upgrading

- **Built-in functions check their argument count and keyword arguments.** Too
  many or too few arguments, an odd number of keyword arguments, and an unknown
  keyword signal PROGRAM-ERROR; before, they were often ignored. When a keyword
  is given twice, the first value is used (CLHS 3.4.1.4).
- **`destructuring-bind`, `defmacro` and `restart-case` clause lambda lists
  reject unknown keywords.**
- **Arguments that were accepted silently now signal an error**, for example
  `(compile nil 42)`, `make-array` with a bad `:fill-pointer` or
  `:initial-contents`, `make-hash-table` with an invalid `:test`, `coerce` of a
  character to a string, `:test` given to a `-if` function, and out-of-range
  `:start` / `:end`.
- **`define-condition` requires condition parents.** A parent such as
  `standard-object`, a structure, or an undefined name is an error.
- **`(the <array type> x)` is checked at safety 1 and above**; a mismatch
  signals TYPE-ERROR.
- **Floating-point exceptions follow one rule.** At `(safety 3)`, overflow,
  division by zero and invalid operations signal; at lower safety, the default
  included, the results are IEEE infinities and NaN. This now includes `exp`,
  `expt` and `(log 0)`, which used to signal at every safety. Rational division
  by zero always signals. See docs/deviations.md.
- **A namestring without a version parses with version `:newest`**
  (`(pathname-version #p"x.txt")` was NIL).
- **`directory` matches the type**: `(directory "d*")` no longer returns
  `d.txt`; write `"d*.*"`.
- **Character case follows CLHS 13.1.4.3.** A character has case only when its
  upper and lower forms map to each other; `alphanumericp` now leaves out
  non-ASCII decimal digits.
- **A float token whose exponent is too large is a READER-ERROR** instead of an
  infinity.
- **`compile-file` and `compile` report undefined functions and variables** as
  style warnings at the end of the compilation unit.

### Added

- **Common Lisp libraries for C#.** The functions, classes and methods of a
  `dotnet:library` form are compiled into a DLL together with the core
  functions they reach. A C# project references the DLL and `DotCL.Runtime`;
  no Lisp source or core is loaded. The DLL can be built by `dotnet build`
  (`DotCL.Sdk`), `dotcl build-library` or `dotcl:build-library`, from files or
  an ASDF system, and packed as a `.nupkg`. Bodies may use delegates, classes
  may declare `:events`, and what a body may not do (call generic functions,
  `eval`, ...) is an error naming the call at build time. See
  docs/define-class.md and samples/PluginHostDemo.
- **`dotcl-dap`**: conditional breakpoints, hit counts and logpoints; an
  exception filter that stops on a signalled error with its restarts; line
  breakpoints in `defmethod`. No VS Code extension for it is published yet.
- **Source positions for compiler warnings**: `dotcl:compiler-condition-source`
  and `dotcl:*compiler-context*` give the file, line and position of the
  top-level form and the innermost subform.
- **More cross references**: `dotcl:who-references`, `who-sets`, `who-binds`
  and `who-macroexpands`; `who-calls` now sees calls inside `defmethod` bodies
  and calls to standard operators such as `car` and `+`. Fasls are about 11%
  larger and `compile-file` about 3% slower; `dotcl:*record-xref*` NIL turns
  recording off.
- `dotcl:function-lambda-list` answers for all operators of COMMON-LISP and the
  exported operators of the dotcl packages.
- `dotcl:*invoke-debugger-hook*`, as `sb-ext:*invoke-debugger-hook*`.
- USE-VALUE and STORE-VALUE restarts for an unbound variable and an undefined
  function.
- A `handler-bind` handler for a .NET exception runs before the stack unwinds
  and can invoke a restart established inside the call that threw.
- A fasl records the host features `#+` / `#-` looked at; loading it where one
  differs warns `dotcl:fasl-host-mismatch`.
- docs/gc-tuning.md: GC settings for compute-heavy programs.

### Faster

Numbers are from one Mac unless marked Linux (one x86-64 machine).

- The per-platform packages JIT Lisp code optimized on its first call: four of
  six cl-bench cold runs 9-25% faster (Linux).
- A self-recursive function declared `integer` runs on fixnums while its
  arguments fit: cl-bench `fib` 0.218 to 0.098 s (Linux).
- `return-from` out of a `lambda` given to `maphash` or `(map nil ...)` no
  longer throws a .NET exception: 6109 to 194 ns per exit (Linux).
- `dotnet:static` with typed or no arguments is resolved at compile time:
  `Math.Max` 230 to 25 ns.
- `make-instance` of a class with `:default-initargs` 283 to 43 ns.

### Fixed

- FORMAT (`~F`, `~E`, `~G`, `~$`, `~R`) and pretty printer (`pprint-tabular`,
  `~T`, `*print-level*`) conformance cases.
- Printer: `*print-readably*` signals PRINT-NOT-READABLE for unreadable
  objects; radix prefixes are lower case (`#3r`).
- Reader: `read-delimited-list` after a skipped `#+` / `#-`, and several
  readtable differences.
- Numbers: `log`, `expt` and the transcendental functions on rationals,
  singles and branch cuts; bignum to double rounding.
- Files: `open :if-exists :rename` keeps the old file; `close :abort` and an
  abnormal exit from `with-open-file` remove a created file and restore a
  superseded one.
- CLOS: `call-next-method` with no next method calls `no-next-method`;
  subclasses see `:default-initargs` changed by redefining a superclass.
- `defstruct`: ten conformance cases (read-only slots, `:include` of a typed
  structure, copiers, ...).
- Packages: `use-package`, `export`, `import` and `unintern` report name
  conflicts with restarts.
- Integer code: a `the` of a wide integer range made fixnum products signal
  TYPE-ERROR, and fixnum products or `ash` in an `if` branch failed on a bignum.
- Unbounded recursion in a typed function signals STORAGE-CONDITION instead of
  ending the process with a stack overflow.
- `listen` and `read-char-no-hang` on standard input return NIL when no input
  is waiting, instead of blocking.
- SIGTERM and SIGHUP end the process through its exit hooks.
- The runtime could corrupt the heap inside a host that had used up its
  thread-local storage (seen in MSBuild tasks under frequent GC).
- `macroexpand-all` looped on macros that expand to themselves.
- `sxhash` of strings, symbols, characters and numbers is the same in every
  image.

### Known issues

- Compiling `defclass` and `defmethod` forms is 15-22% slower than in v0.1.35
  the first time in a process, from recording source positions for warnings.
  Later compiles are about as fast as before.

## v0.1.35 -- 2026-10-23

This release adds the server side of two editor integrations, a Debug
Adapter Protocol server and a Language Server Protocol server (with Coalton
support). Neither has an editor extension yet and neither has been tried from
an editor, so treat them as a base to build on. It also adds an experimental
way to load two versions of one library into the same image, and speeds up
typed numeric code, `catch`/`throw`, generic function calls and
`make-instance`. A few checks became stricter; they are listed under Upgrading.

### Upgrading

- **A structure accessor checks its argument.** An accessor applied to an
  instance of an unrelated structure signals TYPE-ERROR instead of reading the
  slot. Instances of `:include` children are accepted. `(safety 0)` skips the
  check.
- **A local function substituted for `inline` checks its declared argument
  types**, as a call to the function does.
- **`compile-file` and `load` bind the optimize policy, `*package*` and
  `*readtable*`**, so a `declaim` in a file no longer outlasts the call (as in
  SBCL). Several threads can call `compile-file` at the same time.
- **A runtime `proclaim` of `optimize` (`safety`, `debug`) applies to later
  `compile-file` calls**, not only to `declaration-information`.
- **`compile` evaluates `load-time-value` when it compiles**; `compile-file`
  still evaluates it at load time.
- **`warnings-p` and `failure-p` of `compile` and `compile-file` are true when
  a macro expansion signalled an error**, even if an outer handler muffled the
  warning.
- **`compute-restarts` with a condition honours each restart's `:test`**, and
  without a condition it no longer calls `:test`.
- **Two structures with the same name in different packages are different
  types** for `typep`, `typecase` and `equalp`.
- **A subclass whose `:conc-name` equals its parent's** keeps the parent's
  accessors for inherited slots instead of redefining them.
- **Passing a Lisp vector to a .NET `T[]`, `Span<T>`, `ReadOnlySpan<T>` or
  `Memory<T>` argument shares its storage** instead of copying, so writes by
  the .NET method are visible in Lisp. A vector with a fill pointer or a
  displaced vector is a TYPE-ERROR there.
- **`dotnet:new` picks the constructor whose parameters the arguments convert
  to**: `(dotnet:new "System.IO.MemoryStream" octets)` wraps the octets.

### Added

- **`dotcl-dap`** (server only): a Debug Adapter Protocol server inside a
  running dotcl, with breakpoints at function entry and on lines of `.lisp`
  files, `next` / `stepIn` / `stepOut`, frame variables, evaluation and
  restarts. It is tested by exchanging DAP messages over a socket; it has not
  been driven from an editor yet.
- **`dotcl-lsp` and `dotcl-lsp-coalton`** (server only): a Language Server
  Protocol server (stdio or TCP) with diagnostics and hover; with Coalton it
  type-checks an open document without loading it. There is no editor
  extension for it yet.
- **Package units (experimental)**: code compiled in a unit sees its own
  version of a package, so two versions of one library can live in one image.
  `dotcl-lock` reads a lock file naming the `.asd` of each version and loads
  the conflicting one into a unit; `resolve.lisp` beside it writes the lock
  from a directory of system versions. Loading two versions of `swank` and
  starting one server from each works. The lock format may change. See
  docs/extensions.md.
- **`asdf-parallel`** compiles independent systems of an ASDF plan on several
  threads. **`asdf-version-range`** accepts `(:>= "1.2" :< "2")` as a
  `:version` dependency. **`asdf-extra-deps`** adds dependencies a `.asd`
  leaves out.
- **`dotcl:without-interrupts`, `with-interrupts`, `allow-with-interrupts` and
  `with-local-interrupts`**, with the SBCL meaning. `interrupt-thread`,
  `destroy-thread` and Ctrl-C wait until the region ends.
- **`dotnet:call-out` works on interface members** (cast objects and explicit
  implementations) **and on COM `IDispatch` members**, returning by-reference
  arguments after the result. docs/windows.md has a rewritten COM chapter.
- **docs/gc-latency-report.md** lists the GC settings that can be changed after
  start-up and what they do.

### Faster

Numbers are from one Mac unless marked Linux (one x86-64 machine), minimum of
alternating runs.

- Typed calls: a call of a `defun` with declared `fixnum` arguments that only
  uses checked arithmetic 12.4 to 4.2 ns (Linux); `double` 11.6 to 2.6 ns.
- `catch`/`throw` across calls does not raise a .NET exception: cl-bench
  `ctak` 2636 to 81 ms, a `throw` from depth 6 of a tree search 126 to 5 ms
  (Linux).
- Counting loops: `(loop for i from k to n ...)` with `fixnum` bounds runs in
  64-bit integers (20 million iterations 889 to 20.9 ms, Linux). `do` too.
- Floating-point loops and structures: Coalton `mandel-f64` 6.5 s to 0.53 s
  (Linux). Nested `+`, `-`, `*` on fixnums and `double` values no longer box
  intermediate results.
- Binding special variables: cl-bench `stak` 516 to 268 ms (Linux).
- Generic functions: a one-argument call 29.8 to 22.3 ns (Linux).
  `make-instance` of a class without `initialize-instance` methods 150 to
  65 ms in the `simple-instantiate` test; reader and writer calls through a
  loaded fasl 16.2 to 7.1 ns and 36.3 to 11.9 ns.
- `funcall` of a closure from a fasl 7.0 to 4.0 ns.
- `sort` with a `lambda` predicate 66 to 49 ms; `(find-symbol ...)`,
  `intern` and other two-value calls leave less work behind.
- ironclad: SHA-512 over 1 MB 191.6 to 50.8 ms, RIPEMD-160 392.6 to 189.2 ms,
  AES 32.6 to 19.5 ms, Streebog 583 to 178 ms (Linux).
- Compiling: with 12000 special variables defined, 300 `compile` calls
  2031 to 655 ms; 300 nested `let` forms 2.3 s to 0.03 s; a macro whose
  expansion signals an error is expanded once per `compile-file`, not
  several times.
- A closure object is 8 bytes smaller.

### Fixed

- `(coerce base-string '(simple-array character (*)))` returned the base-string
  itself instead of a new character string (a 0.1.34 regression; it broke
  babel and xpath).
- A `return-from` (or `go`) inside a local function that is never called failed
  to compile ("Undeclared local") when the function around it became a
  closure, for example one with `&optional` or `&key` arguments.
- A `flet` function declared `inline` and called from a closure two levels
  deep signalled UNDEFINED-FUNCTION (a 0.1.34 regression).
- Several threads compiling at once could lose a `defstruct`, hand two forms
  the same `load-time-value` slot, drop a `defmethod`, repeat a `gensym` name,
  lose a `defvar` special declaration or expand a `macrolet` macro for
  another thread.
- Functions returning one value could return a second value left behind by an
  earlier call (`find-symbol`, `intern`, `read-line`, `subtypep`, and C#
  builtins that call back into Lisp such as `find-if`, `format`,
  `print-object`).
- `(dotnet:null)` is a .NET null when passed to an untyped argument.
  `define-class` methods with by-reference arguments convert the value
  written back. A COM member that does not exist signals a Lisp ERROR.
- The runtime can be loaded into an `AssemblyLoadContext` other than the
  default one (COM host and plugin hosts).
- A script that loads `asdf`, `uiop` or a system depending on them no longer
  replaces the running ASDF with the one found on the source registry. This
  broke `uiop:parse-unix-namestring` on Windows.
- `(require "quicklisp")` works when the source registry is a `:tree` that
  includes the `quicklisp-client` directory.
- Argument-count errors from open-coded builtins name the function.
- `write-to-string` very rarely returned `(NIL NIL)`.

### Thanks

- Bohong Huang -- for reporting the `inline` `flet` regression.

## v0.1.34 -- 2026-10-17

This release adds `dotcl-simd`, a contrib with 128-bit SIMD types and
operations, and speeds up several kinds of typed numeric code. Several changes
make code that used to run quietly signal an error or return a different
value; they are listed under Upgrading.

### Upgrading

- **Declared argument types are checked on entry at safety 1 or higher**
  (`defun`, `lambda`, `flet`, `labels`, `defmethod`, and `ftype`
  declarations), compiled and interpreted. A wrong argument signals
  TYPE-ERROR. `(safety 0)` skips the check.
- **`base-char` is a character with code below 128, and a string of element
  type `character` is no longer a `base-string`.** `(type-of "abc")` is now
  `(SIMPLE-ARRAY CHARACTER (3))`.
- **`upgraded-array-element-type` and `make-array` round integer element
  types up to a fixed list of widths.** `(integer -10 0)` gives
  `(signed-byte 8)` (it gave `(signed-byte 5)`), and `(unsigned-byte 3)`
  gives `(unsigned-byte 4)`.
- **Loading a fasl built by a different dotcl core signals
  `DOTCL:FASL-VERSION-MISMATCH`** (restarts `LOAD-AS-IS` and `CONTINUE`); it
  used to warn and load. ASDF recompiles by itself.
- **`subtypep` splits `real` into `rational`, `float` and `dotcl:decimal`**,
  so `(subtypep 'real '(or rational float))` is `NIL, T`.
- **`random-state` is MT19937.** A seed gives different numbers than in
  0.1.33, and the printed form is `#S(RANDOM-STATE :STATE ...)`.
- **`class-of` returns `fixnum` or `bignum`** instead of `integer`.
- **Standard method combination:** `:before` and `:after` methods no longer
  contribute values, and operator combinations (`and`, `+`, `append`, ...) use
  each method's primary value only.
- **Unused lexical variables produce a STYLE-WARNING.**
- **In a script, an unhandled runtime error calls `*debugger-hook*`.**
- **`thread-join` on the calling thread signals an error** instead of hanging.
- **`file-position` on a string input stream counts from `:start`.**
- **`coerce` of a sequence containing `nil` to a numeric or bit vector signals
  TYPE-ERROR** (it stored 0).
- **A Gray stream that inherits only a binary class has no character
  defaults**: `read-line`, `format` and the like signal
  NO-APPLICABLE-METHOD-ERROR. Inherit a `fundamental-character-*-stream` class
  too.
- **A published app that uses `DotclProjectAsd` includes only the contribs its
  manifests require.** `DotclPublishAllContribs=true` restores all of them.
- **`dotcl pack --library` builds ReadyToRun code for the six desktop
  platforms by default** (`--no-r2r` turns it off).
- **`--` on the command line ends dotcl's own options.**
- **`launch-process` starts the child in its own process group** unless
  `:input t` (Unix).
- **On Windows, `warn` and `trace` end lines with LF.**
- **`dotcl-lsp-api` is renamed `dotcl-code-info`**, with no alias.

### Added

- **`dotcl-simd`** (`(require "dotcl-simd")`): ten 128-bit pack types
  (`f64.2`, `f32.4`, `s64.2` ... `u8.16`), arithmetic, comparisons, shifts,
  horizontal operations, conversions and array access, with the names sb-simd
  uses. On net8 and net10 they use `Vector128<T>`; on netstandard2.0 they run
  lane by lane. Compiled code keeps packs unboxed in nested operations and in
  `let`, `let*`, `do` variables and `defun` arguments declared with a pack
  type; elsewhere a pack is a boxed object. See docs/dotcl-simd.md.
- **`dotcl-repl:run-repl`** runs the REPL on a terminal supplied by a host
  program (`dotcl-repl:make-terminal`), for programs that embed dotcl.
- **`dotcl:definition-sources` / `dotcl:definition-source`** list where each
  function, macro, method, variable, class and package was defined.
- **Gray streams follow the Gray stream proposal more closely** (direction is
  no longer decided by the class, `read-line` calls `stream-read-line`,
  `close` makes `open-stream-p` false).
- **`&environment` carries the lexical environment**, and `dotcl-cltl2`
  answers from it.
- **Counterparts of `sb-ext` functions:** `dotcl:posix-environ`,
  `dotcl:getpid`, `dotcl:string-to-octets`, `dotcl:octets-to-string`,
  `dotcl:*exit-hooks*`, `dotcl:pretty-stream-p`; `float-nan-p` and
  `float-infinity-p` in `dotcl-float`.
- **Contribs `dotcl-bsd-sockets`** (TCP and UDP sockets with the
  `sb-bsd-sockets` interface) **and `dotcl-rotate-byte`** (the
  `sb-rotate-byte` `rotate-byte`).
- **Division-by-zero conditions carry `operation` and `operands`.**
- **`launch-process` accepts any Lisp stream** for `:input`, `:output` and
  `:error`.
- **A NuGet `:source` can be a relative path.**
- **`quickload` can load a prebuilt nupkg listed by the dist** for this dotcl
  version and platform. The dist lists none yet.

### Faster

Numbers are from one Mac unless marked Linux (one x86-64 machine), minimum of
alternating runs.

- single-float code no longer boxes in declared and inferred `let` variables.
- Multiple values read at once by the caller do not allocate (`gethash` 40 B
  to 0 B).
- Calls: a direct call within a file, `funcall`, typed `defun`s and
  `&optional`/`&key` entries cost less (`funcall` 5.05 to 4.07 ns per loop).
- Generic function dispatch: two arguments of five classes 30.3 to 17.6 ns.
- `(unsigned-byte 64)` arguments, slots and `ldb`/`dpb` use raw 64-bit values
  (ironclad SHA-256 over one block about 7.6 to 0.54 us).
- Bignum `*` up to 2048 bits, and `mod`/`rem` by multi-word divisors.
- `(loop for x in l ...)` 8.8 to 1.95 ns per element.
- Compiling: alexandria 9.8 to 1.9 s, generic-cl 18.2 to 12.1 s.
- Fasls with large octet-vector literals store them packed.
- `write-sequence` of an octet vector no longer flushes on every call;
  `format` and `princ` compute the output column only when needed.
- A `PublishReadyToRun` publish also precompiles the shipped fasls (process
  start-up on a Mac 335 to 177 ms).
- cl-bench against 0.1.33 (Linux, 57 kernels): geometric mean 0.967.
  `clos/defmethod` and `clos/complex-methods` are slower by 30% and 17%.

### Libraries

docs/library-status.md (425 libraries, one Mac, the dist overlay) lists 134
that load and pass their own tests (114 in 0.1.33) and 22 that do not load
(32). Part of the change is the measuring script reading more test output, not
dotcl. Coalton's tests pass on Coalton's upstream main; the 2026-01 Quicklisp
release of Coalton does not load.

### Windows

- Variadic C calls on x64 pass `double` correctly (`sprintf` with `%f`).
- A loaded fasl that is overwritten or removed by NuGet is renamed out of the
  way.
- `dotnet:find-symbol-any` also searches modules already loaded into the
  process.

### Browser (browser-wasm)

The browser build starts again; builds against 0.1.27 through 0.1.33 stopped
while loading the core. browser-wasm is not a supported target.

### Fixed

- `coerce` to a simple array type copies a fill-pointer or adjustable vector
  instead of returning it.
- A `defmethod` body declaration applies as in `defun`.
- `make-pathname`, `launch-process` and .NET entry points accept fill-pointer
  and displaced strings.
- x86-64 System V variadic C calls set the vector-register count.
- Warnings muffled by an outer `handler-bind` no longer count in
  `compile-file`'s `warnings-p` and `failure-p`.
- `defsetf`, `define-setf-expander`, `define-compiler-macro` and `deftype`
  keep declarations at the head of their bodies.
- After C# catches an error from a Lisp callback, a later non-local exit no
  longer loops or crashes.
- On macOS and Linux, overwriting a loaded fasl no longer breaks its uncalled
  functions.
- `interrupt-thread` reaches a thread blocked reading a socket.

### Thanks

- Bohong Huang -- for reporting that `coerce` to a simple array type returned
  the original fill-pointer or adjustable vector.

## v0.1.33 -- 2026-10-09

This is a performance release. For small kernels whose types are declared,
dotcl now generates code close to what C# gets for the same code: on one
Linux x86-64 machine (minimum of alternating runs), the ratio to C# for a
`tak` kernel went from 2.70 to 0.96, for `fib` from 4.68 to 1.46, and for a
loop over struct slots from 4.06 to 1.00.

Real libraries, which mix typed and untyped code, are faster too but still
behind SBCL. Compared with 0.1.32 on the same machine, ironclad's own test
suite (470 tests) takes 35.8 s instead of 156.2 s (SBCL 2.6.8: 6.8 s), and
compiling Coalton's `tests/seq-tests.lisp`, which mostly runs Coalton's own
type checker, takes 411 s instead of 1,112 s (SBCL 2.6.8: 76 s).

### Upgrading

Some code that used to pass quietly now signals an error, as it does in SBCL.

- **Storing a value outside the element type of a specialized array signals
  TYPE-ERROR.** `(setf (aref a i) #x1ffffffff)` on an `(unsigned-byte 32)`
  array used to store the value without an error. This covers
  `(unsigned-byte 32)`, `(signed-byte 8)`, `(signed-byte 16)` and the other
  integer arrays whose element type is narrower than their storage.
- **Storing an integer or a float of another width into a `double-float` or
  `single-float` array signals TYPE-ERROR.** It used to be converted. The
  `:initial-element` of `adjust-array` is checked the same way.
- **With safety 1 or higher, a variable declared as one array type that
  receives an array of a different element type signals TYPE-ERROR.**
- **`upgraded-array-element-type` of a range type such as
  `(integer 0 4294967295)` is now `(unsigned-byte 32)`, the specialized type of
  matching width.** It used to be `(signed-byte 64)`.
- **`write-byte` and `write-sequence` to a binary stream signal TYPE-ERROR for
  an integer that does not fit the element size.** They used to write the low
  bits.
- **Wide writes that run past the end of a vector, such as ironclad's
  `(setf ub32ref/le)`, signal TYPE-ERROR and write nothing.**
- **ASDF stops with COMPILE-FILE-ERROR when `compile-file` fails**, as in SBCL
  (`uiop:*compile-file-failure-behaviour*` is `:error` after
  `(require "asdf")`).
- **`(defun "name" ...)` signals TYPE-ERROR**, in compiled and interpreted code.
  `read-char` and the other input functions signal TYPE-ERROR when given a
  string or a number instead of a stream.
- **`dolist` makes a fresh binding of the variable for each element**, so a
  closure made in the body sees its own element.
- **`directory` returns truenames** (symbolic links resolved), as in SBCL; pass
  `:resolve-symlinks nil` to keep the names as found.
- **FFI `long` and `unsigned long` have the size of the running OS's ABI**: 4
  bytes on Windows, 8 on 64-bit Linux and macOS.

The bundled modules are now named by kind, and docs/extensions.md lists them
that way:

- **`dotcl-cs`, `dotcl-nuget` and `dotcl-nuget-asdf` are now `dotnet-cs`,
  `dotnet-nuget` and `asdf-nuget`.** Their `require` names, systems and
  packages changed with them (`dotnet-cs:inline-cs`, `asdf-nuget:nuget-package`;
  the `nuget` package keeps its name), and the lock file is now
  `dotnet-nuget.lock.json`. `dotcl-kestrel` is no longer bundled.
  `dotcl pack --library` now reads the sources it packs for what would tie
  their fasls to one OS or CPU, and prints a warning for what it finds; the
  same check is `(asdf:operate 'asdf-nuget:check-portability-op "my-lib")`.

### Faster

- **Functions with `ftype` declarations call each other with raw numbers.**
  A global function whose arguments and result are integers that fit 64 bits or
  `double-float`s is compiled to a typed body and called without boxing.
  Self-recursive functions without an `ftype` get the same entry when their
  argument types are declared.
- **Calls in tail position are real tail calls.** Deep mutual recursion no
  longer overflows the stack. `(debug 3)` turns this off, so backtraces keep
  their frames.
- **Integer arithmetic stays unboxed.** `(unsigned-byte 64)` variables and
  array elements, `let` variables that are assigned, loop counters, `incf` and
  `decf`, `floor` and `truncate` by a constant, and `dotimes` and `loop` bounds
  that are not known fixnums are computed as raw 64-bit values. `(unsigned-byte
  64)` arrays no longer create a bignum for values from 2^63 up.
- **Array and struct access in loops is cheaper.** Reads and writes of
  specialized arrays, including `double-float` and `single-float`, and of
  declared struct slots (read-only slots too) compile to plain element
  accesses, with the checks done once before the loop. `replace` between
  vectors of the same element type is one copy. `make-array` with a constant
  element type and `replace` with literal `:start`/`:end` keywords avoid the
  generic path.
- **Floating-point math in `double-float` code stays unboxed**, including
  `sin`, `cos`, `tan`, `atan`, `exp`, `log` and the hyperbolic functions, and
  conversions with `float` and `coerce`.
- **`inline` functions expand better.** `(setf f)` functions declared inline are
  expanded, the value range of the body is used at the call site, and
  64-bit modular helpers such as `mod64+` and `rol64` are computed as one raw
  expression. Reads and writes of 2-, 4- and 8-byte words in octet vectors
  (ironclad's `ub32ref/le`, `(setf ub64ref/be)` and the rest) are one bounds
  check and one wide access.
- **Very large functions are no longer left unoptimized by the JIT.** Functions
  with thousands of local variables, which ironclad's inlined hash and cipher
  code produces, are compiled so that .NET still optimizes them: locals whose
  lifetimes do not overlap share a slot and short-lived temporaries stay on the
  evaluation stack.
- **Compiling and loading libraries is faster.** Several steps that grew
  quadratically or cubically with expression nesting are linear or nearly so;
  tiered compilation starts counting calls sooner, so the compiler itself
  reaches optimized code earlier; generic function dispatch caches
  multi-argument methods. A quickload of generic-cl that compiles it and its
  dependencies from source takes 30.7 s instead of 39.0 s.
- **Generic function calls and closures cost less.** A call whose argument
  classes miss the small per-function cache no longer allocates, methods that
  never use `call-next-method` are called without saving the next-method
  state, and read-only struct accessors are inlined. A `(lambda ...)` written
  directly as the function argument of `mapcar`, `mapc`, `mapcan`, `some`,
  `every`, `notany` or `notevery` becomes a loop instead of a closure.
- **fasls remember struct accessors, `ftype` and `inline` declarations.** Code
  compiled in another image after loading a fasl is as fast as code compiled
  in the same image.

Measured against 0.1.32 on the same machine: ironclad's SHA-512 over 1 MB
takes 843 ms instead of 1,938 ms, scrypt (N=16384, r=8, p=1) 667 ms instead of
16,176 ms, and BLAKE2S over 16 KB 0.34 ms instead of 22.0 ms.

The compiler now does more work to get these results, and compiling has been
observed to take more time, most visibly on large functions. Loading ironclad
from source takes about as long as in 0.1.32; 3d-vectors and generic-cl still
load faster than in 0.1.32.

### Libraries as NuGet packages

- **A library package made by a different version of dotcl is now used as
  shipped.** Loading it prints one warning (condition
  `NUGET:FASL-VERSION-MISMATCH`, with the restarts `USE-SHIPPED-FASLS` and
  `COMPILE-FROM-SOURCE`). The package records the OS and CPU it was built on;
  if they differ, or the record is missing, the library is compiled from its
  sources. If loading a shipped fasl fails, it falls back to the sources.

### Fixed

- **`(floor most-negative-fixnum -1)`**, and `ceiling`, `truncate`, `mod`, `rem`
  and `/` with a divisor of -1, raised an OverflowException.
- **A macro in the body of an `inline` function could read the caller's
  variable, and a `return` in the body could leave the caller's `dolist`.**
  Names the body's macros expand to, and the `nil` block that `return` targets,
  are now checked against where the function was defined.
- **`some`, `every`, `notany` and `notevery` could return more than one
  value** when the predicate did; they now return one value, as in SBCL.
- **A `dotimes` whose count was a rebinding of a `fixnum`-declared argument
  could signal TYPE-ERROR for a large count.** This was also in 0.1.32.
- **Startup could end with a NullReferenceException.** When an assembly was
  loaded while the runtime was still initializing, the handler that refreshes
  the extension-method index ran before the index existed. Whether it happened
  depended on timing; it was seen once, in the self-host build on a CI runner.
- **A library package compiled again on every machine whose cache path ran
  through a symbolic link.** The fasls inside a package made with
  `dotcl pack --library` were placed under the link's path, where ASDF does not
  look, so the library was compiled from its sources even on the dotcl that made
  it. This happened whenever the cache was under `/var` or `/tmp` on macOS.

## v0.1.32 -- 2026-10-03

This release fixes a wrong result that 0.1.31 introduced. If you use 0.1.31,
upgrade.

- **Right shifts of large integers by 64 bits or more returned wrong values.**
  In 0.1.31, `(ash x -k)` with a constant `k` of 64 or more and an `x` that does
  not fit in 64 bits shifted by only 64, and so did `ldb` with a byte position
  of 64 or more: `(ash (expt 2 127) -120)` returned 2^63 instead of 128. No
  error was signalled. Libraries that work with 128-bit values, such as UUID
  and serialization libraries, were affected. 0.1.30 and earlier are not
  affected.

## v0.1.31 -- 2026-10-02

Real libraries now run on dotcl and pass their own test suites. Those suites
found bugs in CLOS and the MOP, macros, the compiler, the printer, streams and
numbers, and this release fixes them. Large systems also compile far faster:
a quickload that builds serapeum and its dependencies from source takes 25 s,
against 167 s with 0.1.30 (median of three runs on one Linux machine).
generic-cl, cl-environments, hu.dwim.def, spinneret and cl-who now pass their
tests; cepl, cl-pdf and ContextL load.

A few fixes make code that used to pass quietly fail. They are listed first.

### Upgrading

- **C# hosts must be rebuilt against 0.1.31.** `Symbol.Function` and
  `Symbol.SetfFunction` are properties, `LispMethod.Qualifiers` is an array and
  `LispProcess.Launch` takes different arguments; a host built against 0.1.30
  fails with MissingFieldException. `docs/upgrading.md` shows each change. Lisp
  code and fasls are not affected.
- **With `DotclHost.SetThrowingDebuggerHook()`, runtime errors also reach C# as
  `DotclConditionException`.** An error such as `(car 5)` or a failed
  `dotnet:invoke` used to arrive as `LispErrorException`; a host that catches
  that type no longer sees them. This compiles unchanged; see `docs/upgrading.md`.
- **`DotclHost.Call` reads the name as the Lisp reader does, and returns the
  primary value.** `Call("fact")` now reaches `(defun fact ...)`; a symbol whose
  name is lowercase is written `Call("|lower|")`, and `"pkg::name"` qualifies.
  The same holds for `CallMv`, `GetSpecial`, `SetSpecial` and `Register`. For a
  function that returns several values, `Call` and `EvalString` return the first
  one instead of an internal wrapper. Both compile unchanged; see
  `docs/upgrading.md`.
- **`typep` with an unknown type signals an error.** `(typep x 'no-such-type)`
  used to return NIL, so a misspelled type in `typep`, `typecase` or
  `check-type` behaved as an empty type.
- **`make-hash-table` with a test other than `eq`, `eql`, `equal` or `equalp`
  signals TYPE-ERROR** unless `:hash-function` is given (now supported, as in
  SBCL). An anonymous test function used to make an EQL table that missed keys.
- **`load` and `eval` of source no longer define anything inside an `eval-when`
  without `:execute`** (CLHS 3.8).
- **An array specialized to one integer type is no longer also of another.** A
  `fixnum` array used to satisfy `(simple-array (unsigned-byte 8) (*))`.
- **Slots of the same name from different packages are different slots**
  (CLHS 7.5.3); they used to be merged.
- **A binary input stream no longer skips a leading byte order mark.**
- **The standard readtable no longer defines `#U` and `#K`.**
- **`delete-file` no longer deletes a directory named by a file-form pathname.**
  Use the new `dotcl:delete-directory` (as SBCL's `sb-ext:delete-directory`).

### Libraries as NuGet packages (preview)

`dotcl pack --library` packs an ASDF system, its compiled fasls and optionally
ReadyToRun code into a NuGet package, and another system loads it with a
`(:nuget ...)` component, without compiling it again on the same dotcl. This is
a preview and may change; on Windows, `--r2r` stores the ReadyToRun files under
wrong names for now. See `docs/dotcl-pack.md`.

### Faster compile and load

- A fasl has far fewer methods for the JIT to compile. A quickload of generic-cl
  from ready fasls went from 10.0 s to 2.25 s on one Mac.
- 64-bit modular arithmetic that stays in range runs in machine words:
  ironclad's argon2i went from 24.9 s to 13.9 s.
- Generic function dispatch and slot accessors cache per class: cl-bench's
  clos/instantiate went from 1.26 s to 0.64 s.

### Fixes

Most fixes came from the test suites of real libraries. Among them:

- CLOS and the MOP: redefining a class with existing instances, `defmethod` on
  an aliased function, numeric and `t` method qualifiers, `make-instance` of
  structure classes and ContextL's metaclass `:around` methods work as CLHS and
  AMOP say.
- The compiler: a `&key` default can refer to the `&rest` variable, local
  `(setf name)` functions work from closures, and a circular literal no longer
  makes compilation run forever. `compile-file` reports an error during
  macroexpansion and goes on, as SBCL does.
- Printing and streams: Gray streams get `fresh-line` and `terpri` (spinneret),
  `with-output-to-string :element-type 'base-char` (cl-who), and pretty
  printing in logical blocks behaves as in SBCL.
- Numbers and hash tables: `floor`, `mod` and `rem` on floats and ratios and
  `expt` of a ratio answer as SBCL does; `sxhash` of bignums and floats depends
  on the value, and `equal` / `equalp` tables find pathname and structure keys.
- Threads from `make-thread` get the main thread's 256 MB stack on 64-bit
  systems, so code that compiles in the REPL also compiles from a SLIME worker.
- Emacs `M-x slime` starts dotcl and connects; with SLY, use `sly-connect`.
  `docs/editors.md` has the steps.

## v0.1.30 -- 2026-09-28

The REPL is the headline. It is the first thing you meet after
`dotnet tool install dotcl`, and it now behaves like an editor. A form can span
lines: Enter sends it when its brackets balance and otherwise opens an indented
line, and the up arrow brings the whole form back, in this session or the next.
A line that starts with a comma is a command, and a comma on an empty line turns
the prompt into `cmd>` with the commands in a menu. A `;` on an empty line runs
one line of shell. Restarts, TAB completions and backtrace frames are menus you
move through with the arrow keys. Prompts, values, warnings and errors have
their own colours, and the bracket you just closed shows which one it matches.
The editor also no longer asks the terminal where the cursor is, which is what
garbled input under rlwrap and over ssh.

A few fixes make code that used to pass quietly fail. They are listed first.

### Upgrading

- **A macro called with the wrong number of arguments signals PROGRAM-ERROR.**
  This covers `defmacro`, `macrolet` and `destructuring-bind`. A missing argument
  used to be NIL and an extra one was dropped. A compiler macro that does not fit
  a call now gives a WARNING, and the call is compiled as an ordinary call.
- **`y-or-n-p` and `yes-or-no-p` ask.** They used to return T without reading
  anything. Now they read `*query-io*`, and with standard input closed that is
  END-OF-FILE.
- **A REPL fed from a pipe stops at the first unhandled error.**
  `dotcl repl < file` reports the error and exits 1, like a script. It used to
  take ABORT, carry on and exit 0.
- **On macOS the init file is `~/.config/dotcl/init.lisp`**, as on Linux and as
  the documentation said. A file at the old
  `~/Library/Application Support/dotcl/init.lisp` is still loaded while there is
  none at the new place.
- **`compile-file` no longer creates the class for a top-level `defclass`.** The
  class exists once the file is loaded, as in SBCL. Wrap the `defclass` in
  `eval-when` if the same file needs the class object at compile time.
- **Adjustable, displaced and fill-pointer arrays are not simple.** Declaring one
  `simple-string`, `simple-vector` or `simple-array` signals TYPE-ERROR at safety
  1 and above.
- **`make-array` and `adjust-array` refuse a displaced array that does not fit
  in its target.** It used to be created and fail later.
- **On Windows, an argument to a `.bat` or `.cmd` file that contains a line
  break or NUL is an error.** cmd.exe cannot receive such an argument as literal
  text; see the Windows fix below.

### The REPL

**Multi-line forms.** Enter looks at the brackets, and a continuation line is
indented under the form it belongs to. A paste arrives as one form, and Ctrl+C
drops what you have typed and gives you a fresh prompt instead of a debugger.

**History.** What you accept is kept in a file beside the init file, and Ctrl+R
searches it. Alt+B and Alt+F move by Lisp token. The REPL also keeps `*`, `**`,
`+`, `/` and the rest of the standard history variables.

**Commands.** `,help` lists the comma commands, among them `,cd`,
`,in-package`, `,doc`, `,describe`, `,apropos`, `,time`, `,load` and `,ql`, and
`dotcl-repl:define-command` adds your own. A comma on an empty line switches to
`cmd>`, where the command names are a menu that narrows as you type.

**A line of shell.** A `;` on an empty line switches to `sh>`, and the line runs
in your shell, in the REPL's directory.

**Menus.** In the debugger the restarts are a menu under the prompt, and digits
still choose by number. `:frames` offers the backtrace the same way. TAB with
several candidates shows them as a menu. `:source` shows where a frame's function is defined, with the lines
around it.

**The debugger opens for runtime errors too**, such as a wrong type, an undefined
function or a .NET exception, with the frames still there for `:bt`. Before, you
got one line and the prompt.

**Colour.** Prompt, values, warnings and errors are coloured, and so are strings,
comments and keywords in the line you are typing. `--color=auto|always|never`
chooses, and `NO_COLOR` or `TERM=dumb` turn colour off. Under `TERM=dumb`, as in
Emacs `M-x shell`, the REPL reads plain lines.

**You do not need rlwrap.** `rlwrap dotcl` still works and leaves dotcl's editor
in charge.

`docs/repl.md` is new and has all of it: keys, commands, the init file, history
and the debugger.

### Scripts

`dotcl -` runs a script read from standard input, with the rest of the command
line as its arguments, and so does plain `dotcl` when standard input is not a
terminal: `echo '(print (+ 1 2))' | dotcl` prints 3. `dotcl repl` stays a REPL.

### dotcl pack and dotcl build

`dotcl pack` no longer writes a broken package and exits 0 when a dependency
cannot be found. It names the missing system, exits non-zero and writes no
package. `docs/dotcl-pack.md` now explains how to make dependencies visible to
pack: `--asd-search-path`, `CL_SOURCE_REGISTRY`, `source-registry.conf.d`, a
Quicklisp bundle or `qlot bundle`. `--version` and `--toplevel` default to the
`.asd`'s `:version` and `:entry-point`, and `dotcl build` now compiles the files
inside a `:module`. dotcl no longer writes a `dotcl.profile` file next to the
executable, which used to land in installed tools, saved applications and
packages; the JIT profile now lives in the cache directory.

### Fixes

Running the test suites of real libraries found a long list of correctness bugs
in CLOS and the MOP, macros, LOOP, streams, arrays and the pretty printer. A few
you may have hit: `sort` with a predicate such as `#'>=` could return a list that
was not sorted; `fresh-line` after `prin1` or `princ` did not start a new line;
`read` from a string stream after `file-position` did not read from the new
position; and `loop with` did not accept a nested pattern such as `(a (b c))`.

On Windows, arguments passed to a `.bat` or `.cmd` file through
`uiop:run-program` or dotcl's own process functions are no longer reinterpreted
by cmd.exe. Before, `a&b` ran `b` and `%PATH%` was expanded, so an argument
could inject a command. Also on Windows: `uiop:native-namestring` returns
backslash paths that cmd builtins such as `dir` accept, the console code page is
restored when dotcl exits, and the REPL no longer fails with "The handle is
invalid" when it runs without a console.

### Thanks

- Douglas P. Fields, Jr. -- for reporting that input was garbled under rlwrap,
  which led to the new editor, and that Ctrl+C at the prompt could leave you in
  a debugger with no restarts. Ctrl+C at the prompt now just clears the line.

## v0.1.29 -- 2026-09-19

Two things carry this release: real libraries load, and the compiler acts on
type declarations. `docs/library-status.md` now records what happens for every
Quicklisp library with three or more dependents, and 336 of those 423 load on
dotcl.

A declared local, struct slot or array element is now held in its declared
representation rather than boxed, so the code stops paying for a box on every
access.

Alongside that, there is a getting-started guide that takes you from an empty
machine to a published executable, and a C# host gets a proper error contract
and can read multiple values, special variables and Lisp output.

Three changes can break code that works today: a script that reaches the
debugger now stops with a non-zero exit instead of quietly carrying on, a THROW
with no CATCH is a CONTROL-ERROR you can handle rather than a dead process, and
a DEFSTRUCT slot with a declared type is checked on every store. The section
below has every case.

### Upgrading

Most of these were silent before, so code that looks like it works can start
erroring here.

- **Non-interactive dotcl no longer picks a restart for you.** A script run with
  `--load`, `--eval` or a closed stdin that reaches the debugger now prints the
  condition, unwinds, and exits non-zero. It used to take the innermost ABORT
  restart and carry on, so a script that hit an error still exited 0. If yours
  relied on that to get to the end, it will now stop where the error is.
- **A THROW with no outstanding CATCH signals CONTROL-ERROR at the throw site.**
  You can catch it: a `handler-case` for `control-error` around the THROW now
  sees it, where before the throw escaped as a .NET exception and killed the
  process during LOAD. Around `dotnet:await` it still works, because inside an
  `async` continuation the check waits for the awaiting side.
- **A DEFSTRUCT slot with a declared type is checked on every store.** Storing
  the wrong type signals `type-error` even under `(safety 0)`: a slot whose type
  fits in an Int64 (`fixnum`, `(unsigned-byte 32)`, ...) or is `double-float` is
  now stored unboxed, so there is nowhere to put a value of another type. Code
  that got away with `(setf (foo-count x) nil)` against a `fixnum` slot must fix
  the declaration or the store. Constructors check too. `single-float` slots
  stay boxed.
- **Redefining a DEFSTRUCT with a different slot layout now signals** from
  accessors compiled against the old layout, and from new accessors applied to
  old instances. Recompile the callers; the message names the structure, both
  layouts and that fix. Before, an accessor quietly read whatever slot sat at
  its old position. Re-evaluating an unchanged DEFSTRUCT is still a no-op.
- **`(declaim (optimize (safety 0)))` now reaches the loops in the functions
  compiled after it.** Those loops drop their interrupt safepoint, so Ctrl+C
  will not stop them -- exactly as if you had written the declaration in the
  function body. A body declaration still wins either way, and `(debug N)`
  behaves the same.
- **`(the fixnum ...)` is trusted under `(safety 0)`.** The compiler keeps the
  value unboxed and believes you, so a `the` that is not true now gives a wrong
  answer rather than a slower right one. At safety 1 and above it is checked:
  an overflow signals `type-error` instead of producing a bignum, in the
  interpreter as well.
- **`(+ a b)` on two fixnums is no longer inferred to return a fixnum.** It
  never did, and code that bound such a result and used it as a raw integer
  could fail with a cast error when the sum overflowed. Write
  `(the fixnum ...)` where you know the range.
- **`DotclHost.SetThrowingDebuggerHook()` throws `DotclConditionException`.** If
  you were catching the old `InvalidOperationException` and its report string,
  `SetThrowingDebuggerHook(false)` gives it back.
- **The build-tool half of `DotclHost` moved to `DotclBuild`** (`ResolveDeps`,
  `CompileProject`, `PackFasl`, `ReadSystemMeta`). The old names still work,
  marked obsolete for one release.
- **Four bundled contribs are renamed**: `advice`, `clrmd`, `decompiler` and
  `nuget` are now `dotcl-advice`, `dotcl-clrmd`, `dotcl-decompiler` and
  `dotcl-nuget`, like every other bundled system. `(require "nuget")` and the
  other old names signal an error naming the new system, so a `require` is the
  one line to change. The package names (`nuget:`, `advice:`, ...) do not move.

### Fixes

**Reader and FORMAT**

- After a `;` comment, a `(` returning the empty list was taken as "no value"
  and `()` vanished from the form, under any readtable built through
  named-readtables. mgl-pax loads now.
- `#.` whose form returned no values put a NIL where the standard says the
  reader should read nothing at all. metacopy loads now.
- `*read-suppress*` interned the symbols it read, so a form skipped by `#+nil`
  could leave a symbol behind in the current package and make a later IMPORT
  conflict. hu.dwim.walker loads now.
- `get-macro-character` returned a fresh wrapper on every call for a built-in
  macro character, so two lookups of the same readtable compared unequal and
  named-readtables reported a reader macro conflict. jonathan, log4cl-extras,
  40ants-logging and cl-pattern load now.
- `~[` looked for its closing `~]` without skipping prefix parameters, so `~#[`
  did not nest and a later directive was reported as unknown. 3d-vectors loads
  now.

**Compiler**

- `LET*` pushed a special binding before entering the region that pops it, so a
  non-local exit from a later init form left the binding in place for the rest
  of the thread. serapeum and pathname-utils load now.
- A declaration at the head of a function body was ignored when the body
  contained a `return-from`. In such a function `(optimize (safety 0))`,
  `(optimize (debug N))`, a `(the fixnum ...)` license and a structure slot type
  check all silently did nothing.
- A `labels` function that passed a lambda calling itself to `some`, `mapcar` or
  any other function failed at run time with an undefined function: the lambda
  never captured the local function. closure-html loads now.
- A `labels` function that captures a variable from its surroundings is compiled
  as a closure; its tail self-call is now a loop instead of a stack frame per
  iteration.
- A setf expander for a `:accessor`, and for a local `(setf f)` function,
  expanded to `((setf f) new obj)`, which is not a well-formed form. A code
  walker such as iterate refused it. cl-csv and lisp-unit2 load now.
- `defconstant` did not take effect while the file that defines it was still
  being compiled, so a macro later in the same file could not read it.
- An array index beyond the range of a 32-bit integer was truncated and read a
  different element instead of signalling.
- `dotcl-cltl2:compiler-let` expanded to a plain `LET`, which is wrong at both
  ends: the bindings were not in place while the body was being expanded, and
  they were in place at run time. It now binds while it expands the body and
  binds nothing afterwards, which is what CLtL1 asks for.

**Classes and types**

- `defclass` rejected a class option it did not recognize. Such an option is an
  initialization argument for the metaclass, and is now passed on as AMOP
  specifies. contextl loads now.
- Two built-in classes listed the same pair of superclasses in opposite orders,
  so a class inheriting both from a generic function class and from a funcallable
  mixin had no possible class precedence list at all. vellum loads now.
- `typep` read the element type of `(simple-array X (*))` literally instead of
  upgrading it, so an ordinary vector failed a test against a `simple-array` of
  some structure or class. docs-builder loads now.
- `documentation` answered NIL when given a class object, where the same query
  through the class name answered.

**Errors and tools**

- Redefining a constant to a value that is not EQL still signals, but the error
  now carries a CONTINUE restart that installs the new value, as SBCL's does.
  There used to be no way past it short of `unintern`.
- An error about conflicting package names reported `Package error on NIL.` and
  dropped its own message, which is the message that says which symbol and which
  package.
- `dotcl pack` exited with `unknown option` whatever options it was given. It
  packs again.
- The dist ships trivial-cltl2 with the one line trivia needs, so the trivia
  cluster and thirteen more libraries in the status table load now.

### Declared code

A declaration now decides how a value is stored, not only what the compiler may
assume. Against the same kernel written in C#:

- A scan over a declared `(simple-array fixnum (*))` went from 8.6 times the C#
  time to 0.83, and a plain declared fixnum loop from 1.6 to 1.0. `aref` reads
  the element directly, the element buffer is taken out once when the variable
  is bound, and `(length x)` is known to be a fixnum so the loop bound is not
  unboxed every iteration.
- A structure of declared integer slots went from 15.6 to 5.6. A slot declared
  `fixnum`, any integer type that fits in an Int64, or `double-float` holds the
  raw value: reading it allocates nothing and there is no cast on either side.
- Scanning a megabyte with `(char-code (schar s i))` went from 103 times to 5.9
  and now allocates nothing, where it used to allocate 23 MB. Character
  comparisons compare codes as integers, and a `let` variable declared
  `character` bound to a literal or to `(schar s i)` lives in a raw slot.
- A double loop went from 6.6 to 1.0: a literal in declared float arithmetic is
  an IL immediate instead of a constant-pool lookup on every use.
- A parameter declared FIXNUM lives in an Int64 slot and feeds native arithmetic
  directly. Declaring an FTYPE used to cost a little rather than pay: `fib` took
  81 ms with the declaration against 77 ms without, in the same process. It now
  takes 65 ms against 78 ms.
- A DO loop whose step variables are declared runs at 1.4 times DOTIMES, from 25
  times. The step temporaries that DO introduces carry the declaration you wrote
  for the variables.
- `(the double-float (sqrt x))` compiles to the native square root when `x` is
  known to be a double. At safety 1 and above a negative argument signals
  `type-error`, as it does in SBCL; under `(safety 0)` the result is unspecified.
- A type declared for a `let*` variable now reaches the init forms of the
  variables bound after it, as CLHS 3.3.4 requires. Declared float bindings used
  to fall back to generic arithmetic in a sibling init.

  two sides instruction by instruction and fails when dotcl emits more than it
  did before.

### Attributes

- `dotnet:define-class` and `dotnet:library` can set named properties and fields
  on an attribute, not only its constructor arguments:

      (:attributes ("Android.App.ActivityAttribute"
                    :main-launcher t :label "Lisp Activity" :exported t))

  The first keyword ends the positional arguments. Names match without regard to
  case or hyphens, so `:main-launcher` finds `MainLauncher`. Attributes whose
  constructor takes nothing and whose settings are all properties were
  unreachable before, which is most of the Android ones.

### Embedding

- `DotclHost.CallMv` and `EvalStringMv` return all values. `GetSpecial` and
  `SetSpecial` read and write any special variable. `SetStandardOutput` and
  `SetErrorOutput` redirect Lisp output to a `TextWriter`.
- `LoadCore` no longer reports the core as loaded when loading threw, and
  `Initialize` is safe to call from several threads at once.
- The embedding notes say what stack size a host thread needs and why.

### Documentation

- `docs/getting-started.md`: install, `dotnet new dotcl-app`, add a library,
  publish a self-contained executable. Every command in it was run; the output
  shown is real.
- `docs/library-status.md`: the 423 Quicklisp libraries with three or more
  dependents, each loaded on dotcl, with the reason for every failure. 336 of
  them load. swank loads from the slime the dotcl dist ships, which carries the
  dotcl backend; the slime pinned in the Quicklisp dist does not.
- `docs/sdk.md` (the MSBuild properties, including which ones the build computes
  for you), `docs/readytorun.md`, `docs/deviations.md` (where dotcl knowingly
  differs from CLHS or SBCL, and why), a NuGet section in `docs/libraries.md`
  covering the three ways to declare a package, `dotcl:function-lambda-list` for
  editors, an index for `samples/` that reaches all eight of them, and a README
  in every bundled contrib.

### Thanks

- Douglas P. Fields, Jr. -- for the report on getting conditions and restarts
  out of a C#-driven program, which is what the new host error contract answers,
  and for the documentation plan the getting-started guide follows.

## v0.1.28 -- 2026-09-13

A maintenance release: conformance fixes and allocation work, with one thing to
read before upgrading. FORMAT, the package system and a couple of sequence
functions now signal where they used to carry on silently, so code that appears
to work can start erroring. The Upgrading section below lists every case.

The rest is quieter. Compiled code loads faster and FASLs are smaller -- loading
Coalton, the largest system regularly built on dotcl, went from 33 seconds to 10
and its FASLs are 37 percent smaller. An ASDF system can declare the NuGet
packages it needs. An editor can ask a running image about the name under the
cursor.

### Upgrading

Several places that accepted broken code now signal. Every one of them was
silent before, so code that looks like it works can start erroring here.

- **FORMAT checks its arguments.** A directive that runs out of arguments
  signals, and so does an unknown directive. Directives that take parameters
  check the ones they are given.
- **`:import-from` naming a package that does not exist signals.** It used to be
  accepted and import nothing.
- **`defpackage` rejects a clause that refers to the package being defined by one
  of its own local nicknames.**
- **`MISMATCH` checks its bounding indices.** `:start` and `:end` outside the
  sequence signal instead of being taken as given.
- **`#n#` with no matching `#n=` signals a reader error.** It used to return an
  internal placeholder object, which then turned up somewhere far from the read.
- **`UPGRADED-ARRAY-ELEMENT-TYPE` answers with the element type dotcl actually
  uses** for such an array. The two disagreed; code that branches on the answer
  may now take a different branch.

One change goes the other way: `~^` outside an enclosing construct ends FORMAT,
as the standard says, where it used to signal an error.

### Loading compiled code

A FASL used to build its literals by running emitted IL. Structures, uninterned
symbols and shared or circular structure now travel as text that the reader
rebuilds on load, which is cheaper to produce, smaller to ship and faster to
load. On Coalton's 293 files the load went from 91 to 52 seconds on this change
alone, with the FASLs down from 128 MB to 81 MB.

On top of that, dotcl now loads an ahead-of-time compiled (ReadyToRun) sibling
of a FASL when it finds one next to it, which takes that load to 10 seconds.
The siblings for the runtime core, ASDF and the bundled contribs ship for every
supported platform. `(dotcl:r2r-stats)` reports how many loads took the
ahead-of-time path, so "it is there but unused" is visible rather than silent.
ASDF can write a sibling for the systems it compiles too; that is off by default
and switched on with `dotcl:*compile-r2r*`.

### NuGet dependencies in a system definition

A system can name the NuGet packages it needs, and building it resolves them:

    (defsystem "my-app"
      :defsystem-depends-on ("dotcl-nuget-asdf")
      :serial t
      :components ((:nuget "Newtonsoft.Json" :nuget-version "13.*")
                   (:file "app")))

The version goes in `:nuget-version`, not `:version` -- ASDF takes `:version`
for itself and quietly drops a floating version like `13.*`, so `:version` on a
`:nuget` component is an error that says which keyword to use. Packaged
applications also carry the layout for every platform they ship to, not only the
one that packed them.

### Editors

Editors can query a live image through one entry point: what the name under the
cursor is, its reference URL, and completions that know the file's package. .NET
completion covers type and member names, including types from assemblies that
are not loaded yet, and shows the documentation text .NET carries for them. The
bundled REPL completes on TAB, which previously did nothing.

### Smaller and quieter

Ordinary calls allocate less: entering `handler-case` (136 bytes down to 80),
`APPLY` (120 to 300 bytes), `&rest` functions called with nothing to collect,
generic functions that check keyword arguments (a hash set per call), slot
accessors, `FIND-SYMBOL`, `/=`, and calls that return two values. `FORMAT`,
`MISMATCH`, `SUBSTITUTE`, `READ` and string comparison each stopped building
something they did not need.

Fixes worth calling out: `FILE-POSITION` on a character file reflects what was
read, and no longer points one character ahead after `UNREAD-CHAR`; an image
started from a core keeps its lambda lists, so argument lists are available
again; `make-method-lambda` answers in the shape AMOP specifies;
`allocate-instance` on a method class returns a method; a `progn` that returns
zero values in the middle no longer swallows the last value; a .NET method
returning void no longer produces a value; type and member names work when
given as non-simple strings; and a condition signalled with `:format-control`
reports with that message.

## v0.1.27 -- 2026-08-31

The metaobject protocol is the headline. A probe covering 94 of the 95 AMOP
behaviours closer-mop's `features.lisp` tracks now reports 94 conforms, 0
deviates, 0 errors on dotcl, matching what SBCL scores through the same probe.
It read 46 conforms, 32 deviates, 16 errors when this cycle started, so code
that builds on the metaobject protocol has a lot more ground to stand on.

Alongside that: the command line has a contract, so a mistyped flag is an error
instead of a silent REPL; scripts can read their own arguments; NuGet
dependencies resolve once and keep working on a machine with no SDK; and the
sequence functions and generic function dispatch allocate a great deal less,
with `(map 'list #'1+ l)` over a five element list down from 1816 to 320 bytes
a call.

### Upgrading

**dotcl no longer starts a REPL by accident.** An unrecognized flag used to be
dropped without a word, and with nothing left to do dotcl started a REPL and
exited 0. A calling script could not tell that from success:

    $ dotcl --evla '(princ 1)'
    dotcl REPL. Ctrl+D to exit.

What changes:

- `dotcl` with nothing to do prints usage and exits 2.
- An unknown option starting with `-` exits 2 with `unknown option '...'`.
- `--load` or `--eval` with no value exits 2 with `requires an argument`.
- `--load file.lisp` loads the file and exits. It used to continue into a REPL.
- The REPL starts only when asked: `dotcl repl`, `dotcl repl script.lisp`, or
  `dotcl --load app.lisp repl`.

If a script or CI job relied on `dotcl --load setup.lisp` dropping into a REPL,
or on a stray flag being ignored, it changes here.

**Arguments after a script name belong to the script.** `dotcl app.lisp repl`
passes `"repl"` to the script and does not start a REPL. Nothing after the
script name is taken by the launcher, so a program calling your script can pass
any word it likes. Subcommands are read in the position a subcommand can
occupy: after the global options, before the script.

**Method functions follow AMOP's calling convention.** A method function is now
called with two arguments, the argument list and the list of next methods, as
AMOP specifies and SBCL does. dotcl used to spread the arguments:

    (funcall (method-function m) (list 2) '())     ; AMOP, and now dotcl
    (funcall (method-function m) 2)                ; what dotcl used to want

Code that passes `:function` to `(make-instance 'standard-method ...)` with a
spread lambda has to change shape. This does not fail silently: the argument
count no longer matches and it signals at the call.

### The metaobject protocol

Enough of AMOP is in place to port code that specializes it rather than merely
uses CLOS:

- **Funcallable instances.** `funcallable-standard-class`, and
  `set-funcallable-instance-function` to say what calling one does.
- **Custom metaclasses.** A metaclass can define its own `:allocation`, and the
  order `compute-slots` returns is the order the slots get. Slot
  `:documentation` reaches the slot definition, and default initargs come back
  in AMOP's canonical form.
- **Dispatch you can replace.** `compute-discriminating-function` is wired into
  the call path, as are `compute-applicable-methods-using-classes`,
  `compute-applicable-methods` and `compute-effective-method`.
- **Method construction.** `defmethod` asks the generic function for its
  `generic-function-method-class` and passes the method lambda through
  `make-method-lambda`; `defgeneric` asks for the method combination.
  `find-method-combination` exists, and long-form method combinations reach
  `call-next-method`.
- **EQL specializers are metaobjects**, interned, with `eql-specializer-object`.
- **Undefined superclasses** become a `forward-referenced-class` instead of an
  error, so classes can be defined in either order.
- **The dependent protocol** does something: `add-dependent`,
  `remove-dependent`, `map-dependents`, `update-dependent`.
- Generic function classes can add slots that instances actually carry;
  `(setf generic-function-name)` and reinitialization work; `class-of` and
  `type-of` answer with the metaobject classes.
- A user-defined method class can add slots, and they are readable through
  `slot-value` and an accessor like any other.

One known gap: the lambda handed to `make-method-lambda` is dotcl's spread form
rather than AMOP's two-argument form, so a `make-method-lambda` method that
takes that shape apart will not see what AMOP describes. Rebuilding it and
passing it on, which is what most of them do, works.

### Scripts

`dotcl:script-arguments` returns the list of strings passed to the script, with
neither the program name nor dotcl's own flags in it, and `nil` outside a
script. The uiop-compatible `dotcl:command-line-arguments` is still there, but
it is the shape that made people write
`(second (member "--" ... :test #'string=))` to get at an argument.

`docs/scripting.md` is new: arguments, exit codes, shebang lines, how `--load`
differs from running a script, and startup cost.

### NuGet dependencies

`nuget:require` resolves a package once and keeps the result:

- Resolution lands in a stable path under the same cache root the fasl cache
  uses, so a second process reuses it. Measured on a warm NuGet cache, 1.53 s
  falls to 0.01 s, because the cost was starting MSBuild rather than
  downloading anything.
- Only exact versions are reused. A floating request like `"13.*"` asks for
  whatever is newest, and answering that from a directory laid down days ago
  would quietly pin what the caller deliberately left open.
- An application shipped with `dotcl pack --bundle DIR` looks next to its own
  executable first, so it runs on a machine with no .NET SDK and no network.
  A bundled layout is used even for a floating request: the answer was decided
  at build time, and an installed program should not go re-check it.

### Calling .NET

- Members of an **explicit interface implementation** are reachable, through
  `invoke-generic` as well.
- A method with **optional parameters** can be called without them instead of
  reporting no such method.
- **Implicit conversion operators** are applied, including on the write path.
- **Extension methods from an assembly loaded after startup** are visible.
  They used to be invisible forever.
- `dotnet:to-stream` wraps a one-way .NET stream.
- An internal guess no longer runs a user's handler and swallows its non-local
  exit.

`docs/dotnet-package.md` now says up front that `dotnet:ref` and `dotnet:using`
need `(require "dotnet-class")`. The note existed, but it sat after the examples
that fail without it.

### Serving HTTP with Kestrel

`contrib/dotcl-kestrel` runs a Lack application on ASP.NET Core's Kestrel:

    (require "dotcl-kestrel")
    (dotcl-kestrel:run
      (lambda (env)
        (declare (ignore env))
        (list 200 (list :content-type "text/plain") (list "hello")))
      :port 5000)

The request body is read before the Lisp handler runs and the response is
written after it returns, both asynchronously, so `AllowSynchronousIO` stays
off. A Lack application returns its body as a value, which fits that shape
exactly.

### Allocation

The work this cycle targeted allocation that only shows up in real libraries,
which is why `cl-bench` never saw it. The largest single cause was that a
closure with no captured variables, sitting inside a fasl, was rebuilt on every
call, so it cost nothing when a file was loaded from source and 376 bytes a call
once the same file had been compiled.

Bytes allocated per call, from one harness run in a v0.1.26 worktree and at
v0.1.27, Release, 200,000 iterations, the two alternated. Every figure includes
the 16 B the measuring loop itself costs, so a row reading 16 allocates nothing:

| | v0.1.26 | v0.1.27 |
| --- | --- | --- |
| `(map 'list #'1+ l)`, l of length 5 | 1816 B | **320 B** |
| `(remove-duplicates l)`, l of length 5 | 656 B | **240 B** |
| `(call-next-method)` | 72 B | **16 B** |
| generic function, 2 applicable methods | 48 B | **16 B** |
| rational add, coprime denominators | 400 B | **288 B** |
| rational multiply, bignum terms | 272 B | **168 B** |

Behind those: direct entry points for `SEARCH`, `COUNT`, `COUNT-IF`,
`POSITION-IF`, `REDUCE`, `RASSOC` and `GETF`; `REMOVE`, `SUBSTITUTE`, `DELETE`,
`SORT`, `COERCE`, `CONCATENATE`, `MISMATCH`, `MAP` and the set operations no
longer materializing a sequence before answering; `LIST` and `LIST*` no longer
building an argument array beside the conses they return; local functions that
are only called losing their closure; typed entry points for calls to a `&key`
function that pass no keywords, or one pair; `shared-initialize` no longer
building a hash set to initialize one initarg; and rational arithmetic
rewritten to Knuth 4.5.1 rather than the ad-hoc special cases it had grown.

### Fixes

- A `make-load-form` literal in a fasl could quietly become `NIL` under GC.
- `NCONC` could rewrite the tail of a folded constant template, so a function
  returned something different the second time it was called.
- A fasl literal depended on how the compiling image happened to see it.
- `(type-of <a class object>)` always answered `T`.
- `:from-end` with `:count` called the test function more often than the
  sequence functions are allowed to.
- `dotcl clean` works after global options instead of only as the first
  argument.
- contrib `.asd` files are `require-system` stubs now, so loading a contrib
  through ASDF and through `require` take the same path.

## v0.1.26 -- 2026-08-23

This release tightens what dotcl accepts, so code that was silently wrong can
start erroring, and float printing moved onto the standard's rules. Both are
under Upgrading below. Beyond that: lambda lists are readable from outside so
SLIME and SLY can show argument hints, C variadic calls pass floats correctly, a
GUI can start on the process main thread as macOS requires, and calls, closures,
structures and multiple values got a lot cheaper.

### Upgrading

**Constants can no longer be assigned or bound.** `(setq +c+ 99)` on a
`defconstant` used to be accepted and really did change the value; so did
`(setq nil 1)` and `(setq t 1)`. Binding was the same: `(let ((+c+ 5)) ...)`,
`(lambda (t) ...)`, `(dolist (nil '(1)) ...)`, `(multiple-value-bind (nil b) ...)`,
a `handler-case` clause variable named `nil`. All signal now, as in SBCL. The one
that bites working code is a variable named `nil` or `t`, easiest to write in a
`multiple-value-bind` where you meant to ignore a value: give it a name and
`(declare (ignore ...))` it.

**Values that used to pass silently now signal:**

- Bit arrays reject values outside their element type: `:initial-element 5`,
  `:initial-contents '(0 5 1)`, `(setf (aref b 0) 7)`.
- `nth` and `last` on a non-list, instead of returning `nil` or the argument.
- `*package*` holding a non-package, with a `type-error` that names it rather
  than a raw .NET cast message.
- `dotcl:compare-and-swap` compares with `eql`, not `eq`. A CAS on a fixnum
  outside the cached range used to fail silently forever.
- A `defstruct` accessor colliding with the predicate name wins over it (as in
  SBCL) and warns. `(:predicate ...)` removes the ambiguity.
- `(/ 1.0d0 0.0d0)` gives the same answer compiled inline as through `funcall`;
  the two used to disagree about `division-by-zero`.
- FFI `:uint64` round-trips at or above 2^63 instead of failing or wrapping.

**Float and format output follows the standard:**

- `~F` and `~G` print from the shortest representation that reads back as the
  same float, including with an explicit digit count, so
  `(format nil "~,2f" 1.005)` is now `"1.01"`.
- `~G` takes its digit count from the value, not the float type.
- `~D` and `~R` fall back to `princ` for a non-integer; `~A` binds
  `*print-readably*` to `nil`, like `princ`.
- Exponent markers follow the float's type against `*read-default-float-format*`
  and are lowercase: `1.0e10`, and `(format nil "~e" 1234.5d0)` is `"1.2345d+3"`.
- `with-standard-io-syntax` binds `*print-readably*` to `t`, per CLHS.
- With `*print-readably*` true the printer signals rather than abbreviating deep
  structure to `(...)`.

### Argument hints in SLIME and SLY

`dotcl:function-lambda-list` returns a lambda list and a second value saying
whether one was found, for a compiled `defun`, a macro, a generic function and
an interpreted closure:

```lisp
(defun f (a &optional b &key c) (list a b c))
(dotcl:function-lambda-list #'f)   ; => (A &OPTIONAL B &KEY C), T
```

Functions registered at run time and functions loaded from a `.fasl` answer
`nil`. Built-ins are the rough edge: most answer `nil`, but some answer a
placeholder with generated names -- `car` gives `(#:x)` with a second value of
`t`, which tells you the arity and nothing more.

### Variadic C calls

`:varargs` marks where the variadic part of a call begins, the way libffi's
`ffi_prep_cif_var` does:

```lisp
(dotnet:ffi "msvcrt" "sprintf"
            :args '(:pointer :string :varargs :double) :ret :int
            buf "d=%.0f" 314.0d0)
```

Without it every argument goes under the fixed-argument convention, which on
ARM64 is a different place than the callee reads: a variadic double travels in
an integer register or on the stack, never in a vector register. Integer-only
variadic calls were unaffected, which is why this hid for so long. The cffi
backend inserts the marker itself, so `foreign-funcall-varargs` and a `&rest`
`defcfun` pass floats correctly now.

### A GUI starts on the process main thread

Lisp runs on a thread with a 256 MB stack, because deeply nested macro expansion
needs one, and macOS AppKit accepts UI work on the process main thread only --
so the README's Avalonia sample died there with "IDispatcherImpl belongs to a
different thread". `dotcl:call-on-main-thread` hands a function to that thread
and waits for it, which gives a toolkit's event loop the thread it wants:

```lisp
(dotcl:call-on-main-thread (lambda () (start-the-application)))
```

Windows and X11 do not care, and the wrapper costs nothing there.

### dotcl clean

ASDF writes compiled systems into a shared cache under your cache home, outside
any project, where `dotnet clean` never reached. `dotcl clean` empties it;
`--dry-run`, `--verbose` and `--keep-current` are there.

### Faster and leaner

0.1.25 against this release, same machine, same script, Release build.
Allocation per operation over a 200,000-iteration loop whose own 16 B per
iteration is included, so 16 B means the operation allocates nothing:

| | 0.1.25 | 0.1.26 |
|---|---|---|
| generic-function call, 1 / 2 / 3 / 4 arguments | 104 / 112 / 120 / 128 B | 16 B |
| the same with five arguments (still builds an array) | 136 B | 80 B |
| the same call with one `:after` method | 104 B | 16 B |
| `make-instance` with an `:after (&key a b)` | 560 B | 376 B |
| closure capturing one variable (`lambda` or `labels`) | 464 B | 264 B |
| two values, `(floor 7 2)`, `(gethash :k h)` | 144 B | 56 B |
| `defstruct` keyword constructor, 2 slots | 224 B | 88 B |
| `find` / `position` over a list | 56 B | 16 B |
| `(make-array 1000000 :element-type '(integer 0 1000))` | 9.5 MB | 1.9 MB |

Whole workloads, best of three alternating runs:

- A `.fasl` that is mostly literals (4,000 quoted tuples): 689 KB and 227 ms to
  load, now 109 KB and 14 ms. Literals are data in the assembly now instead of
  code that rebuilds them, and that code was what the load was spending on.
- cl-bench `strings/adjustable`: 23.8 s, now 2.2 s. A character vector holds
  characters rather than references to them.

### Also

- `(optimize (debug 0))` drops the debugger's per-call frame bookkeeping. Those
  frames are what `sldb` shows, so it is a trade you opt into.
- `dotnet:define-class` can declare `ref` and `out` parameters, its emitted
  methods carry parameter names, and a malformed spec signals a `program-error`
  instead of failing later inside the emitter.
- Type aliases in `dotnet::*type-aliases*` are consulted by every
  type-resolution path, `dotnet:invoke-generic` included.
- ASDF bundle operations work: a bundle is a container of fasls rather than a
  concatenation, which a .NET assembly cannot be.
- Ctrl-C at the REPL prompt has restarts again, including one back to the prompt.
- The `advice` contrib is pure Lisp, with no C# bridge behind it.
- Interop shorthand that existed but was undocumented is written down: `ref`,
  `using`, `deref`.

### Thanks

- Douglas P. Fields, Jr. -- for the reports behind `dotcl clean`, the type-alias
  fix, and the Ctrl-C restarts, and for keeping at them across releases.
- Satoshi Imai -- for finding that the README's GUI sample could not run on
  macOS.

## v0.1.25 -- 2026-08-18

Where 0.1.24 made the interpreter *correct*, this release makes it usable: deep
recursion no longer takes the process down, `eval` on a build without a code
generator is roughly twice as fast and does proper tail calls, and ASDF works
there. Alongside that, a long list of operations that used to fail with a raw
.NET exception now signal the Common Lisp condition the standard asks for.

### Deep recursion no longer kills the process

Several shapes of deep recursion terminated the whole process instead of
signalling. All of them now unwind and signal a `storage-condition` you can
handle:

- `invoke-restart` crossing deeply nested `restart-case`,
- `go` / `return-from` crossing deeply nested `tagbody` / `block`,
- `throw` leaving a deep interpreted recursion,
- a `handler-case` at every level of a deep recursion,
- a deep recursion with a .NET interop callback in the middle,
- `append` on a long list, which recursed per element.

The `netstandard2.0` runtime also got a real stack-space probe; it previously
answered "yes, there is room" unconditionally.

### Errors say what they are

Operations that used to surface a raw .NET exception, or a bare `simple-error`,
now signal the condition the standard specifies, so `handler-case` clauses for
`type-error`, `end-of-file` and friends actually fire:

- array index and dimension arguments, `(setf (aref ...))` bounds, `char`,
  `row-major-aref`, `(setf fill-pointer)`,
- `make-hash-table` with an invalid `:test` or `:weakness`,
- a print base outside 2-36,
- the real-only arithmetic functions and the readtable API,
- `compile-file` on a build with no code generator,
- loading a foreign `.fasl` (an SBCL fasl, say),
- end of file in the middle of a form, which now signals `end-of-file`,
- `logical-pathname` and `logical-pathname-translations` on an undefined host.

### Printing and reading round-trip

- Infinity and NaN print in a form the reader accepts.
- `nil` and `t` print with their package prefix where the current package does
  not inherit them.
- `read-delimited-list` reads recursively, so reader macros inside the list work.
- `read` and `read-preserving-whitespace` echo to an echo stream.

### Running without run-time code generation

The tree-walk interpreter, which is the only evaluator on AOT / IL2CPP / WebGL
builds:

- **Self tail calls are now proper tail calls.** A tail-recursive interpreted
  function runs in constant stack.
- **About twice as fast.** An empty `dotimes` iteration went from 11.4 us to
  5.2 us; `tak` from 1118 ms to 871 ms, and its allocation from 415 MB to 189 MB.
  `go` no longer throws a .NET exception per jump.
- **ASDF loads there.** Previously `require`-ing it on a build without a compiler
  failed outright.
- An interpreted closure keeps its required-argument count, so .NET generics that
  inspect it, LINQ's `Select`, for instance, resolve.
- `(defclass ... (:metaclass ...))` no longer calls an undefined function.

### Quicklisp on a fresh machine

`(ql:quickload ...)` on a Quicklisp home with no dist installs one first, instead
of reporting the system as not found. `(require "quicklisp")` still touches no
network; the fetch happens when you ask for a library. `(ql:setup)` still works if
you would rather do it up front.

### CLOS and the MOP answer truthfully

A group of MOP accessors returned a plausible-looking constant rather than the
real value. `class-direct-subclasses` (always `nil`), the `slot-definition`
readers / writers / type, `method-generic-function` and `method-lambda-list` now
report what the metaobject actually holds, which is what an inspector or a
portable MOP library reads.

`defclass` also validates its slot options instead of accepting a malformed one
silently.

### Also

- `get-internal-real-time` resolves microseconds. The clock underneath it ticked
  in 15.6 ms steps, so nothing shorter than that was measurable;
  `internal-time-units-per-second` is 1,000,000 now rather than 1,000, which is
  why the standard has you read the unit from the constant.
- A function that shadows a Common Lisp name is now callable unqualified from
  inside its own package.
- Generic extension methods resolve through an explicit delegate and through
  `dotnet:static`.
- `print-object` on a `(:include ...)` struct uses the parent's method.
- Macros compile to less code. A backquote template used to build its result one
  element at a time and glue the pieces with `append`; a run of elements is now a
  single `list` (or `list*` before a dotted tail), and a template with no unquotes
  is a literal, which is what it should have been, and what it is elsewhere.
  A string literal in a `.fasl` is likewise built once rather than on every
  evaluation.

## v0.1.24 -- 2026-08-11

Where dotcl cannot generate code at run time -- in the browser, under NativeAOT,
under Unity's IL2CPP -- `eval` goes through a tree-walk interpreter instead of the
compiler. This release closes a long list of differences between the two, and
the regression suite now runs through the interpreter on every push, so they
cannot drift apart unnoticed again.

### Upgrading

- A .NET `Single` now arrives as a `single-float` rather than a `double-float`.
  The value is unchanged -- binary32 widened to binary64 exactly -- but the Lisp
  type is now the right one, so **later arithmetic runs in single precision where
  it used to run in double**. Results can differ. Where you want the wider type,
  say so: `(* x 2.0d0)`.
- The `was compiled by a different dotcl core` warning that 0.1.23 printed on
  every start was wrong. Nothing was stale; it is gone.

### Running without run-time code generation

These builds evaluate through the interpreter. What was broken and now works:

- `load` on a `.lisp` file: previously it could not read source at all.
- Backtraces show your frames instead of the interpreter's internals.
- `handler-case` and `handler-bind` catch exceptions thrown by .NET, not only
  conditions signalled from Lisp.
- An uncaught `throw` signals a condition instead of terminating the process.
- `eval` from more than one thread no longer deadlocks.
- Lambda lists are checked: wrong argument counts signal a `program-error`
  instead of being accepted or crashing.

Beyond that, a long tail of semantic differences from the compiler is corrected:
`block` scope was dynamic, `macrolet` leaked into the global macro table, the
function and variable namespaces were shared, `symbol-macrolet` did not reach
`&environment`, `restart-case` did not associate its restarts with the condition,
`handler-case`'s `:no-error` clause ran inside its own handler.

New `:dotcl-emit` feature so code can ask which kind of build it is on.

### Bundled applications answer for themselves

Libraries commonly read their own version at load time with
`(asdf:component-version (asdf:find-system :self))`. A bundle has no `.asd`
files, so that form used to signal and the whole image refused to load;
dexador and cl-str both do this. `save-application` now records the systems it
bundled, with the versions read at build time, so those forms answer correctly
in the deployed image.

### Numbers across the .NET boundary

The rules, which .NET numeric types arrive as which Lisp types, when an integer
argument is rejected, and how `System.Decimal` works, are now written down in
`docs/numbers.md`, with every example run against dotcl.

## v0.1.23 -- 2026-08-06

SBCL's `make-host-2` cross-build stage now runs on dotcl without the workaround
harness it used to need.
Threads can be interrupted while they are computing, not only while they wait.
`save-application` follows a real dependency graph. And .NET's wider numeric
types -- `BigInteger`, `Int128`, `UInt128`, `Half` -- arrive as ordinary Lisp
numbers.

### SBCL's cross-build, unmodified

- dotcl runs SBCL's stock `make-host-2.sh` (which chains `make-genesis-2.sh`)
  with no patches to SBCL's sources and no Lisp-level workarounds on our side.
  What remains on ours is two environment lines in the cross-compilation host
  wrapper; the harness that used to stand in for missing pieces is gone. SBCL's
  own two-pass consistency check passes: "header files match between first and
  second GENESIS".
- The earlier `make-host-1` stage still runs with scaffolding. That is the next
  piece of work, not something this release finishes.
- Getting this far drove most of the correctness fixes below. Compiling a
  large, demanding body of portable Common Lisp remains the most productive way
  we have found to surface real bugs.

### Interrupting threads that are working

- `interrupt-thread` and `destroy-thread` now reach a thread that is busy
  computing, not just one blocked in a lock, sleep, or join: compiled loops
  carry an interrupt safepoint at the back edge.
- On Unix, Ctrl+C at the REPL interrupts the running form instead of killing
  the process.
- Running out of stack or heap signals a `storage-condition` you can handle,
  rather than taking the process down. Deep `apply` chains no longer die
  during the signalling itself.

### save-application

- The image is built by compiling as it loads, so definitions that a later
  file's macro needs are present when it expands.
- Component collection walks the dependency graph itself. ASDF's
  `required-components` is not transitively closed, which could silently drop
  whole systems from a saved image.
- New `:prelude` accepts source that must run before the closure is computed --
  the escape hatch for systems whose load-time forms need a build environment.

### .NET numeric types

- `System.Numerics.BigInteger`, `Int128`, `UInt128`, and `System.Half` now
  marshal in both directions as ordinary Lisp numbers. A `BigInteger` or
  `Int128` result is a CL integer; a `Half` is a `single-float`, which holds
  every `Half` value exactly. No new Lisp types were introduced.
- Passing a CL integer to a fixed-width .NET parameter is now checked: a value
  that does not fit the target's width signals a `type-error` instead of
  silently wrapping. **This can turn code that appeared to work into an error**
  -- an unchecked `(byte)300` used to store 44. Bit patterns still work:
  a signed target accepts the unsigned N-bit form, so `#xFF800000` reaches an
  `int` parameter and reinterprets as expected.
- These types can also appear in signatures dotcl emits, via
  `dotnet:define-class`.
- New `dotcl-float` contrib: IEEE float bit/value primitives, which is what
  Shinmera's float-features needs from an implementation.

### Interop and I/O

- Constructor exceptions from `dotnet:new` are unwrapped with the inner
  exception preserved, and `dotnet:exception-object` reaches the exception
  instance itself.
- `dotnet:call-out` treats `ref` parameters as in-out.
- `launch-process` accepts `:environment`; `open` accepts `:external-format`.
- Stream I/O failures signal `stream-error`, `file-position` on a closed stream
  signals rather than returning nonsense, and a `nil` pathname designator is a
  `type-error` instead of a confusing downstream failure.
- Gray streams: `force-output`/`clear-input` work on binary streams,
  `unread-char` dispatches to `stream-unread-char`, and `format ~T` asks the
  stream for its column.

### Tooling

- `dotcl:who-calls` reports callers of a function.
- New `dotcl-cltl2:macroexpand-all`, a real code walker that handles local
  `macrolet`. Tools that expand a whole form -- and the portability shims that
  look for an implementation's spelling of it -- now have one to find.
- Compiled `.fasl` files carry the generation of the compiler that produced
  them and warn on load when it does not match the running core -- the usual
  cause of "I fixed it but nothing changed".
- The `clrmd` contrib can aggregate a heap: type histogram, symbols per
  package, list structure.
- `samples/HotReloadDemo` shows a running C# host swapping in a changed
  `.lisp` file.

### Browser (WASM) groundwork

Not a supported target yet, but the pieces are in place: the build produces a
`browser-wasm` runtime, the core can be loaded from a byte array rather than a
file, and it survives IL trimming. Measurements of what actually works in a
browser -- filesystem, speed, JS interop -- are in the docs.

### Thanks

- Bohong Huang -- for the `dotcl-float` contrib and for finding that a
  compile-time `(require ...)` left the module registered but its definitions
  stripped, so the load-time `require` did nothing. The contrib also turned up
  an over-strict range check in our integer marshalling.

## v0.1.22 -- 2026-08-01

Quicklisp works out of the box, .NET interop reads the way you would write it
by hand, the debugger shows locals in every frame, and the function-call path
got roughly twice as fast. Also: CPU profiles and line coverage of Lisp code
now come from the standard .NET tools, unmodified.

### Quicklisp out of the box

- `(require "quicklisp")` loads a bundled client; `(ql:setup)` fetches over
  HTTPS and installs the dotcl overlay dist automatically, so
  `(ql:quickload :alexandria)` works on a fresh install with no manual
  bootstrap.

### Calling .NET (and .NET calling back)

- New call-chain syntax: `(dotcl:-> obj (Method a) Property ...)` reads in
  call order, and `doto` threads an object through several member calls.
  Lisp scalars work directly as receivers. The full surface is documented in
  `docs/dotnet-package.md`.
- CLOS now dispatches over .NET types: `defmethod` accepts .NET type
  specializers, interfaces participate in dispatch with a consistent
  precedence order, and generic variance is honored. Generic .NET types can
  be composed from Lisp.
- Callbacks passed to .NET propagate Lisp non-local exits correctly, and
  callback errors can be re-raised on the calling side.
- Class libraries: `dotnet new dotcl-classlib` scaffolds a Lisp library that
  a C# project can reference; a host API accepts .NET collections where Lisp
  sequences are expected.

### Debugging: locals in every frame

- The built-in debugger walks frames and shows their locals: including
  variables in boxed cells, natively-stored (unboxed) locals, and dynamic
  (special) variables. The same view is wired into SLIME's debugger, with
  eval-in-frame.

### Faster calls, smaller loads

- Function calls resolve their callee through a per-call-site cache
  (compiled and loaded code alike), and `(declaim (inline f))` now actually
  inline-expands small functions at call sites. The fixed cost of a simple
  call dropped from ~171ns to ~57ns; call-heavy benchmarks run up to 2x
  faster.
- Declared `decimal` locals and integer locals with statically proven ranges
  use raw native slots, extending the unboxed-arithmetic paths.
- The precompiled core loads in file-sized segments: peak memory while
  loading dropped by about 40%, and warm startup improved measurably.

### Profiling and coverage with stock .NET tools

- dotcl compiles Lisp functions to real .NET methods under their Lisp names,
  so `dotnet-trace` CPU profiles show your functions directly; no dotcl-side
  setup. See `docs/profiling.md`.
- Line coverage of `.lisp` sources works with the standard .NET coverage
  tools via the emitted PDBs. See `docs/coverage.md`.

### Correctness

- Sequence and string functions validate `:start`/`:end` bounding indexes.
- `stable-sort` is now actually stable; `format ~E` no longer double-rounds.
- Compiled files no longer resolve a call to an undefined global against a
  same-named function in another package.
- Native-representation locals shadowed by a same-named inner binding no
  longer corrupt the outer slot.
- `bordeaux-threads:interrupt-thread` gained a first tier: threads blocked in
  waits (locks, sleeps, joins) can be interrupted; `destroy-thread` ends the
  thread quietly.
- `file-position` now works through Gray stream bridges: thanks to
  Bohong Huang for the fix.

## v0.1.21 -- 2026-07-25

Compile Common Lisp definitions into a .NET assembly that C# can reference at
compile time (experimental), and run more of UIOP/ASDF unmodified: environment
writes, working-directory changes, hostname, and merged process output. Also
cuts the memory needed to load very large compiled files.

### Compiling Lisp into a C#-referenceable library (experimental)

- A new emit path turns dotcl definitions into a .NET DLL that a C# project can
  reference at compile time. Enums, structs, constants, delegates, interfaces,
  and exception types are exported as their C# equivalents; `defun`s become
  public static methods; several types can be collected into a single assembly;
  and docstrings are carried through as XML doc comments. This is experimental --
  the surface and conventions may still change.

### UIOP / ASDF portability

- Environment variables can now be written: `(setf (uiop:getenv "X") "...")`,
  and removed by setting the value to `nil`.
- `uiop:chdir` / `uiop:with-current-directory`, `uiop:hostname`, and
  `uiop:delete-empty-directory` are implemented.
- `run-program` accepts `:error-output :output`, sending a child's stderr to the
  same destination as its stdout.

### Loading large compiled files

- Long list and vector literals, and deeply nested literals, are split across
  several methods, so very large compiled files load with far less memory --
  files that previously needed multiple gigabytes now load in a fraction of that.

### Packaging

- `dotcl pack` copies `.asd` metadata (author, license, description) into the
  generated NuGet nuspec.
- Distributed packages no longer ship `.pdb` files, and stop packing the same
  content more than once.

### Correctness

- `loop` runs `:initially` clauses before `for x = form` variable
  initialization, matching SBCL's order.
- Fixed a compiler internal-table corruption that could occur when compiling in
  parallel.

## v0.1.20 -- 2026-07-24

Makes Common Lisp a first-class Visual Studio project: scaffold with
`dotnet new dotcl-app`, build through an MSBuild SDK, and F5-debug the `.lisp`
source. Also hardens cross-package symbol resolution and guards `dotcl pack`
against a silent misconfiguration.

### Visual Studio debugging

- `dotnet new dotcl-app` scaffolds a Common Lisp console app as an ordinary
  MSBuild project that references the `DotCL.Runtime` package and compiles the
  Lisp into the build output. You can run it and, in Visual Studio, debug it with
  F5. A `DotCL.Sdk` MSBuild SDK is also published as a more concise way to write
  the same project (`<Project Sdk="DotCL.Sdk">`).
- A Debug build emits Portable PDBs beside the compiled Lisp, so you can set
  breakpoints in `.lisp`, step through it expression by expression, and inspect
  variables in the Locals window -- parameters, `let` / `let*` bindings, and
  variables a lambda closes over, each shown by name with its printed value.
  Several `.lisp` files in one project each debug against their own source.

### Cross-package symbol resolution

- An unqualified call to a function whose printed name is also interned in another
  package (for example COMMON-LISP's backquote markers) no longer resolves to the
  wrong symbol: a package's own `fbound` function wins over a same-named symbol
  that merely exists elsewhere. This unblocks loading libraries such as ironclad.
  Thanks to Bohong Huang for the reports and fixes.

### `dotcl pack`

- `dotcl pack --from <dir>` now fails loudly when the payload runtime is too old
  to load a loose user FASL, instead of silently building a tool that drops into a
  REPL rather than running your program.

### Build

- Release builds pick the crossgen2 and runtime-reference packages by highest
  installed version rather than lexicographic order, so a machine with several
  .NET bands installed always uses the newest.

## v0.1.19 -- 2026-07-20

Adds `dotcl pack` for shipping a Lisp system as a .NET tool, broadens Gray
stream interop, lays the groundwork for source-aware debugging, and fixes a
compiler variable-scoping bug across packages.

### `dotcl pack` -- ship a Lisp system as a .NET tool

- `dotcl pack` turns an ASDF system (`.asd`) into a `dotnet tool` NuGet package:
  the system is compiled to a FASL, bundled with the runtime, and stamped into a
  self-contained CLI tool that `dotnet tool install -g` can pull. An executable
  carrying a user FASL runs that program directly instead of dropping into
  dotcl's own REPL. See `docs/dotcl-pack.md` for usage.

### Gray stream interop

- `make-two-way-stream`, `make-echo-stream`, and `make-concatenated-stream` now
  accept Gray streams, and `clear-input`, `stream-element-type`, and
  `stream-external-format` dispatch to Gray stream methods. Portable code layered
  on trivial-gray-streams composes with the built-in stream constructors.

### Threads

- `make-thread` no longer inherits the parent thread's dynamic bindings, matching
  bordeaux-threads' contract (a fresh thread starts from the global values).

### Source-aware debugging (foundation)

- Loading or compiling a file now records where each top-level definition was
  written, and `dotcl:function-source-location` reports it. This backs a debugger
  backend's "jump to definition" / "jump to the erroring frame" so a SLIME-style
  debugger can open the source at the right place.

### Compiler correctness

- Fixed a multi-package lexical variable collision: when two packages interned a
  symbol with the same printed name and both were used as lexical variables, a
  reference to one could resolve to the other's binding, reading the wrong
  variable at runtime. Variable lookup is now package-aware. Thanks to Bohong
  Huang for the report and fix.
- `dotnet:define-class` now binds the method receiver `self` as a symbol in the
  caller's package, so a bare `self` in a method body resolves regardless of
  which package the class is defined in (previously it could fail with an unbound
  `self`, including when loaded from a prebuilt FASL). Thanks to Douglas P.
  Fields, Jr. for the detailed report.

### Performance

- Many sequence and list operations -- `find`, `find-if`, `remove`, `remove-if`,
  `remove-if-not`, `delete`, `member`, `assoc`, `macro-function` -- take a faster
  direct call path that avoids per-call argument-array allocation.

### CLOS and interop

- Generic-function dispatch and class metadata are hardened against concurrent
  evaluation, removing intermittent failures under parallel compilation.
- Method specializers on .NET types no longer depend on class load order -- a
  specializer registered before its argument type is first seen still dispatches.
- In-process project compilation resolves the consuming project's referenced
  assemblies at compile time.

## v0.1.18 -- 2026-07-13

Adds a first-class .NET `decimal` type, tightens a couple of interop and
concurrency contracts, and fixes `dotnet tool install` so it pulls the fast
native build.

### System.Decimal as a first-class number

- `System.Decimal` values are now a first-class CL number instead of an opaque
  object. A decimal is a distinct exactness category -- `numberp` and `realp` are
  true, `rationalp` and `floatp` are false -- so its base-10 scale (the trailing
  zeros in `1.50`) survives, which a CL ratio would normalize away.
- Read and print decimals with `#m`: `#m1.50` and `#m"1.50"` read a decimal
  preserving scale, and it prints back the same way.
- `dotcl:decimalp` tests for one and `(typep x 'dotcl:decimal)` works. `(rational
  d)` gives the exact ratio and `(float d)` a float; `=` / `<` / `>` compare by
  value (`(= #m1.0 1)` is true) while `eql` is representation-sensitive.
- .NET APIs that take or return `decimal` marshal naturally: a returned decimal
  keeps its scale, and a CL integer or exactly-representable ratio passed to a
  decimal parameter converts exactly (a non-representable ratio like 1/3 signals
  an error rather than rounding silently).
- Standard arithmetic stays conservative -- `(+ #m1.5 1)` yields a rational,
  never a decimal, so code that never mentions decimals never meets one. Inside a
  `(declare (type dotcl:decimal x y))` scope, `+ - * /` instead compile to native
  `System.Decimal` operations and preserve scale (`1.50m + 2.25m` stays `3.75m`).
  Mixing a declared decimal with a float in one operation is rejected -- coerce
  explicitly -- since .NET itself forbids implicit decimal/double conversion.

### Generic-function dispatch

- Polymorphic call sites are much faster. The dispatch cache is now N-way, so a
  generic function called on several classes in rotation stays warm instead of
  recomputing the applicable methods every call. Standard slot accessors read and
  write the slot directly, and a reader accessor called at a monomorphic site is
  inlined to a direct slot read.

### Concurrency

- `dotcl:compare-and-swap` returns the prior value of the place (matching SBCL,
  CCL, and `Interlocked.CompareExchange`) instead of a boolean. Success is `(eq
  old result)`; a failed swap hands back the current value to reuse as the next
  `old` in a retry loop, with no separate racy re-read.

### Fixes

- `(setf (readtable-case rt) mode)` on a non-CL `readtable-case` -- a package that
  shadows the CL symbol with its own CLOS protocol, such as Eclector's -- reaches
  the user's own writer instead of being hijacked by the built-in.
- `dotnet tool install -g dotcl` installs the host's Ready-to-Run build again.
  The tool's package pointer had listed only the framework-dependent `any` build,
  so installs fell back to the slower non-R2R runtime; it now enumerates every
  per-RID package.

### Thanks

- Bohong Huang -- for the FILE-POSITION string-stream / Gray-stream fix (a pull
  request) and for reporting the `return-from`-in-an-external-macro block-resolution
  bug, both fixed this release.

## v0.1.17 -- 2026-07-10

A performance, interop, and concurrency release, with the usual long tail of
conformance fixes surfaced by getting real libraries (an APL interpreter,
cl-ppcre, serapeum, lparallel) to run on dotcl.

### Performance

- Function-call overhead is cut sharply. Named functions and common-arity
  built-ins now dispatch through per-arity direct delegates instead of packing
  and unpacking an argument array on every call -- the dominant cost in the
  previous call convention.
- Numeric float work stays unboxed. Type inference keeps `(array single-float)`
  / `(array double-float)` in raw `float[]` / `double[]` storage and float
  locals in unboxed slots, so tight numeric kernels no longer box each element or
  each assignment.

### .NET interop

- `dotnet:resolve-type` now finds `PackageReference` types on its own. On a miss
  it loads the managed assemblies sitting in the application base directory and
  retries -- lazily, memoized, and auto-invalidated when a new assembly loads.
  Deployed apps no longer need a manual `load-assembly` or a `typeof(...)`
  force-load to make a referenced type resolvable.
- New `dotnet:class-for-type` returns the CLOS class dotcl uses for a .NET type
  (given a `System.Type` or a type-name string, registering it lazily on first
  call), so you can specialize a method on a .NET type -- including a closed
  generic -- without hand-spelling its long, assembly-qualified class symbol.
- Closed generic types now get distinct, readable class names -- `List<Int32>`,
  `Dictionary<String,Int32>` -- instead of every instantiation colliding on the
  bare ``List`1``, where the friendly name went to whichever instantiation
  happened to be reflected over first. Dispatching on a specific instantiation is now
  predictable, and a one-time warning is emitted if two types still collide on a
  name.
- `defmethod` accepts a class object as a specializer via read-time `#.`, the
  way SBCL and CCL do; libraries such as serapeum rely on it.

### Concurrency

- Opt-in parallel `eval` (`dotcl:set-parallel-eval`), with the internal macro
  table made thread-safe.
- Generic atomic compare-and-swap / increment / decrement over any Common Lisp
  place, plus an `atomic-long` primitive built on `Interlocked`.
- Worker threads now establish a top-level `abort` restart, so an error raised
  in a spawned thread is recoverable rather than fatal to the process (lparallel
  and friends depend on this).

### New tooling

- `decompiler` contrib -- decompile a loaded .NET assembly back to C#.
- `clrmd` contrib -- walk a running process's heap and enumerate live instances.
- The live-method-advice contrib is renamed from `harmony` to `advice`, to avoid
  clashing with the unrelated Quicklisp `harmony` (a sound system). The API is
  unchanged apart from the package name: `advice:watch` / `advice:patch` /
  `advice:trace`, loaded with `(require "advice")`.

### Reader, compiler, and conformance

- Backquote expands `unquote` / `unquote-splicing` inside `#(...)` vector
  literals.
- `rationalize` returns the simplest fraction in the rounding interval;
  `integer-decode-float` decodes single-floats at their true 24-bit precision.
- A long tail of compiler corrections surfaced by that library work:
  `make-instance` initarg values containing a `tagbody` (`loop` / `dolist`), a
  `macrolet`-expanded `return-from` resolving a `defun`'s implicit block,
  `symbol-macrolet` scope shared across both `if` arms, a `handler-case` clause
  variable shadowing an enclosing boxed variable, `setf` of `car` / `cdr`
  evaluating the place after the value, and `#'(setf name)` resolving a local
  `flet` / `labels` `(setf name)`.
- An oversized single form that exceeds the CIL per-method limit now raises a
  clear, catchable error instead of crashing, and a non-top-level `defun`
  registers at run time.

### Distribution

- Per-RID Ready-to-Run tool packages (`dotcl.<rid>`) are packed again in CI, and
  an R2R cold-start regression was fixed.

### Thanks

- Douglas P. Fields, Jr. for the detailed write-up of generic-type dispatch on
  .NET, which drove much of this cycle's interop work.

## v0.1.16 -- 2026-07-03

This cycle adds two pieces of interop tooling -- one-line NuGet resolution and
live method advice -- alongside continued performance work and the usual long
tail of conformance fixes from real-library bring-up.

### NuGet from Lisp

- New `nuget` contrib. `(require "nuget")` then `(nuget:require "SkiaSharp")`
  resolves a NuGet package and its full transitive dependency graph -- version-
  unified managed assemblies plus the RID-specific native libraries -- and
  registers them with the runtime's assembly resolver, from one call. `:version`,
  `:source`, `:prerelease`, `:rid` and `:tfm` are keyword arguments. This folds
  the old manual "download + AssemblyResolve + path index" work into a single
  form, so any NuGet library (Avalonia, SkiaSharp, ...) is reachable from a bare
  `dotcl`.

### Live method advice

- New `harmony` contrib. Attach CLOS-style advice to *any* .NET method at run
  time, with no restart: `(harmony:watch "Type" "Method" fn)` observes a call's
  arguments and result, `harmony:patch` rewrites its return value in place, and
  `harmony:trace` times each call. Built on HarmonyX. Handy for inspecting or
  hot-fixing a running application, or scripting over managed code.

### A GUI in five minutes

- The README now walks through building a cross-platform Avalonia window from a
  single Lisp file (`examples/hello-gui.lisp`), using the `nuget` contrib to
  pull Avalonia at run time.

### .NET interop

- `dotnet:` marshalling round-trips the full set of small integer types
  (byte / sbyte / short / ushort / uint / ulong) in both directions.
- `dotnet:make-ffi-callback` exposes a Lisp function as a native function
  pointer callable from C, for callback-based native APIs.
- New atomic primitives (an `atomic-long` with compare-and-swap / increment /
  decrement) built on .NET's `Interlocked`.

### Performance

- CLOS dispatch is substantially faster in common cases: a dispatch cache for
  EQL-specialized generic functions, lazily-built `call-next-method` closures
  (no per-dispatch allocation), and memoized built-in specializer classes.
- Numeric arrays declared with a bounded integer or float element type now use
  unboxed backing storage, and `aref` / `(setf aref)` take an unboxed integer
  index -- removing per-access boxing in tight loops.

### Gray streams and I/O

- `read-char`, `peek-char`, `read-sequence` and `write-sequence` dispatch to
  user-defined Gray stream methods, and bivalent (binary/character) streams
  route correctly. This is enough to run the flexi-streams library unmodified.

### Reader, printer, and conformance

- Character (`#\`) reading, concatenated streams, and `#n=` / `#n#` shared
  structure across `compile-file` were corrected in several edge cases.
- The pretty printer, `print-object` nesting, and `defstruct` custom printers
  moved closer to the standard.
- A long tail of compiler fixes around multiple-value propagation, symbol-macro
  shadowing, `setf` of `macro-function` in non-CL packages, and `labels` tail-
  call scoping -- mostly invisible until you hit the case they fix.

## v0.1.15 -- 2026-06-29

A conformance-and-robustness release. The bulk of this cycle was driven by
bringing up real libraries (notably the Esrap parser generator) on dotcl, which
surfaced a long tail of edge cases in numerics, the condition system, the
printer, and the compiler. Most changes are invisible until you hit the case
they fix -- but together they move dotcl meaningfully closer to behaving like an
established Common Lisp.

### Numerics

- `decode-float` / `integer-decode-float` now signal on NaN and infinities and
  preserve the sign of negative zero.
- `eql` compares floats bit-for-bit, so `+/-0.0` and distinct NaNs behave per the
  standard.
- Integer division by zero signals `division-by-zero` (catchable by handlers)
  instead of escaping as a host error.
- Complex `abs` and division use scaled `hypot` / Smith's method, removing
  spurious overflow and underflow. Comparisons and ordering involving floating
  infinities, NaNs, and rationals were corrected.
- `expt` / `exp` flush floating underflow to `0.0` rather than erroring;
  `(expt +/-1 huge-exponent)` stays an integer; `asin` / `acos` / `acosh` /
  `atanh` branch into the complex plane exactly where CLHS requires.

### CLOS and the metaobject protocol

- A batch of AMOP introspection and protocol functions landed:
  `compute-applicable-methods-using-classes`,
  `compute-discriminating-function`, `compute-effective-method` (standard method
  combination), `ensure-class-using-class`,
  `ensure-generic-function-using-class`, accessor-method slot definitions, and
  the surrounding introspection accessors.
- `allocate-instance` works on `structure-class`, and `class-of` / MOP slot
  access behave correctly on signalled host conditions.

### Condition system

- `handler-bind`, `handler-case`, `restart-bind`, and `restart-case` are fully
  macroexpandable, so code walkers and `macroexpand-1` see through them.
- Compound handler/condition types such as `(or ...)` and `(and ...)` match,
  and a `define-condition` `:report` is honoured by `princ` and `~A`.

### Printer and FORMAT

- `*print-pretty*` now defaults to true, enabling mandatory newlines inside
  logical blocks.
- Pretty-printing places `~/function/` output in the correct order inside
  conditionals and iteration, and resolves nested `~[...~]` inside `~<...~>`.
- Assorted `~[...~]` / `~<...~>` directive fixes.

### Reader and compiler

- Circular and shared literal constants (`#n=` / `#n#`) work inside `defun` and
  survive `compile-file`, fixing an out-of-memory failure on large
  self-referential literals.
- A literal unknown keyword argument passed to a fixed-`&key` lambda is now
  reported at compile time.
- `(compile name lambda)` installs the function definition, and symbol-macros
  that expand to `NIL` expand correctly.

### Interop and I/O

- Bivalent socket streams carry both character and byte I/O on one stream.
- `dotnet:to-stream` emits BOM-less UTF-8 for text streams.

### Build tooling

- A project build now keeps its compiled dependency FASLs under the project's
  intermediate output directory, so `dotnet clean` removes them along with the
  rest of the build (dotcl/dotcl#47).
- Compile errors during a project build are reported with the original source
  file and line in MSBuild's `file(line): error` form, so IDEs surface them in
  the Error List with click-to-navigate (dotcl/dotcl#48).

### Memory

- Compiled closures and their dynamic methods are now collectible, reducing the
  resident set of long-running compile sessions.

## v0.1.14 -- 2026-06-26

### Async / await

dotcl now speaks .NET's `Task` world. `dotnet:await` blocks for a `Task` /
`ValueTask` result, while `dotcl:async` / `dotcl:await` give non-blocking,
continuation-passing async that yields the thread instead of holding it. The
control-flow operators you expect keep working across an `await` boundary:
special-variable bindings, `handler-bind`, `handler-case` (including its
`:no-error` clause), `unwind-protect`, and `restart-case` all survive a
suspension and resume correctly. The `samples/AspNetLispDemo` sample wires a
non-blocking Lisp endpoint into ASP.NET, producing its `Task` on the ASP.NET
side.

### .NET interop expansion

Interop gained a lot of reach:

- `dotnet:invoke` resolves **extension methods**, so LINQ (`Where`, `Select`,
  `OrderBy`, ...) is callable directly on a receiver.
- `dotnet:make-array` builds sized and multi-dimensional typed .NET arrays, and
  `aref` / `(setf aref)` index a wrapped .NET array transparently -- no unwrap
  step.
- `dotnet:make-generic-type` constructs a closed generic type, and `dotnet:new`
  accepts a `System.Type` (so you can instantiate the type you just built).
- `dotnet:is-instance-of` and `dotnet:cast` for run-time type tests and
  reference conversions; `dotnet:enum-or` combines `[Flags]` enum members;
  `dotnet:call-out-generic` calls generic methods that have `out` / `ref`
  parameters.
- `dotnet:new` admits constructors with an optional tail, fixing a
  struct->primitive overload selection case.
- `handler-bind` / `handler-case` can catch a **specific** .NET exception type:
  the wrapped condition answers `typep` against the CLR exception type, so you
  can handle, say, only `System.IO.FileNotFoundException`.

### CLOS

The class-precedence list now follows the CLHS class linearization, including
non-monotonic hierarchies. A batch of conformance fixes landed: `change-class`
no longer overwrites a target's `:allocation :class` slot; `slot-boundp` and
`slot-value` return a single value; generic-function keyword validation handles
odd / non-symbol keyword plists and `:allow-other-keys` on both the cache-miss
and cache-hit dispatch paths; an invalid method qualifier is signaled by the
operator method-combination; class-redefinition identity no longer reuses a
class whose proper name was cleared; `ensure-generic-function` applies a new
lambda-list / argument-precedence-order in place; and a `make-load-form` creation
form is evaluated at load time.

### Places and `setf`

`setf` of multiple values now distributes correctly --
`(setf (values q r) (floor 17 5))` sets `q` to 3 and `r` to 2 -- and `psetf`
evaluates its value forms before assigning. Assigning to a function-call place,
`(setf (foo x) v)`, returns whatever the underlying `(setf foo)` call returns, as
the standard requires.

### Weak references, finalizers, and weak hash tables

Real GC-backed weak pointers (over `System.WeakReference`),
`dotcl:finalize` / `cancel-finalization` / `run-finalizers`, and hash tables that
support every weakness mode -- including true key-weakness -- are now available.

### Binary Gray streams

`read-byte` / `write-byte` and `read-sequence` / `write-sequence` dispatch to
Gray binary streams, so a custom byte stream behaves like a built-in one.
`princ` / `~A` no longer prints a keyword's package prefix.

### `require`, ASDF, and builds

`cl:require` is wired to ASDF through the module-provider protocol, so
`(require "system")` loads an ASDF system. `dotcl:chdir` backs
`uiop:chdir` / `uiop:with-current-directory`. Project builds gained a
`<DotclAsdSearchPath>` item to register external ASDF system directories
declaratively, and a project-core build loads each `:depends-on` fasl before
compiling the root system.

### Pathnames and I/O

A `:relative-directory` pathname merges against `*default-pathname-defaults*`;
`compile-file-pathname` of a logical pathname stays logical; `delete-file` on a
directory pathname removes the empty directory; `rename-file` overwrites an
existing target (which unblocks ASDF's atomic write-then-rename idiom); and a
literal pathname embedded in compiled code keeps its version component.

### Library compatibility

`remove` / `delete` (and the `-if` / `-if-not` forms) return the **original**
list when nothing is removed, matching the de-facto convention that real
libraries rely on -- for example Maxima's info-list bookkeeping, which mutates the
list in place after a no-op `delete`. Special variables are handled through a
dynamic-binding stack rather than boxing, `coerce` handles compound float type
specifiers, and several previously bundled `trivial-*` shims (gray-streams,
garbage, features, sockets, package-local-nicknames) now defer to
upstream-tracked forks. `dotcl:package-locally-nicknamed-by-list` is provided for
package-local-nickname introspection.

### Platform

dotcl runs on `net10.0-android` as a `PackageReference`-only embedding, and the
emit-free `netstandard2.0` runtime build is fixed so the package packs cleanly
for every target framework. A new `dotcl-cltl2` package provides minimal CLtL2
environment access (`variable-information`, `function-information`,
`declaration-information`, `augment-environment`).

### Other fixes

`.NET` stack traces attached to wrapped conditions are gated behind
`dotcl:*debug-stacktrace*` (off by default); `maphash` tolerates mid-iteration
modification; `function-lambda-expression` reports closure-p as its second value;
`remove-if` returns a single value; and several compiler-correctness fixes for
`eval-when` in compiled files, symbol-macro capture, multi-list `mapcar`, and
tail-call handling in `and` / `or` / `cond`.

## v0.1.13 -- 2026-06-21

### Run precompiled Lisp where runtime code generation is forbidden (NativeAOT / IL2CPP)

dotcl now runs on platforms that ban `Reflection.Emit` entirely. The
`netstandard2.0` runtime build contains no emitter; a tree-walk interpreter
evaluates `eval` / `defun` / `defmacro` / CLOS at run time with no code
generation, while precompiled `.fasl` images run as ordinary linked assemblies.
The new `samples/PrecompiledLispDemoAot` ships precompiled Lisp inside a single
**NativeAOT** native binary -- `IsDynamicCodeSupported` is `False`, no JIT, no
`Assembly.LoadFrom` -- and still evaluates new `defun` / `defmacro` / CLOS at run
time. The same path runs under Unity's **IL2CPP** backend, including WebGL in the
browser -- `samples/PrecompiledLispDemoWebGL` draws a curve whose every point is
computed by precompiled Lisp each frame, and reshapes it live from Lisp typed
into the page.

### Build-task package fixed

The `DotCL.Runtime` 0.1.12 package shipped without its in-process MSBuild task, so
referencing it as a build task failed with `MSB4036`. 0.1.13 includes the task,
and the package build now fails loudly if the task assembly is ever missing rather
than shipping a broken package.

### Declaring build-time dependencies

A project-core build no longer scans your `~/quicklisp` (or Roswell) directories --
a build, and a shipped binary, shouldn't silently depend on whatever happens to be
installed on the build machine. To make external ASDF systems discoverable for a
build, add a `<DotclBuildInit>` item pointing at a Lisp script the build loads
before resolving dependencies:

```xml
<ItemGroup>
  <DotclBuildInit Include="build-setup.lisp" />
</ItemGroup>
```

The script can `(pushnew ... asdf:*central-registry*)`, boot quicklisp, or do
whatever your project needs -- build-time only, so the shipped binary never reaches
into your home directory. (Because `.asd` files are Lisp, you can equivalently put
that setup at the top of your `.asd`.)

### Quicklisp

Fixed a compiler bug -- incorrect shadowing across the function/value namespaces --
that blocked loading quicklisp. The quicklisp-client portability patch is
submitted upstream.

### Gray streams

`format`, `princ` / `prin1` / `print` / `write`, `open-stream-p`, and
`interactive-stream-p` now funnel through the Gray stream protocol instead of
leaking to the console or signaling "not a stream", and Gray stream detection is
robust to a same-named class loaded from another package (for example after
loading `trivial-gray-streams`).

### .NET interop

Typed `dotnet:invoke` infers the receiver type from `let`-bound variables and
propagates it through method chains for direct, boxing-free calls; new
`dotnet:hint-type` / `dotnet:object-type` accessors; `dotnet:box` marshals a
primitive to an implemented interface type; and an unhandled condition crossing a
C# -> Lisp callback boundary is caught instead of crashing the host.

### Other fixes

`get-setf-expansion` returns multiple store variables for the `defsetf` long form;
`#'aref` works through `funcall` / `apply` at any rank; a `call-next-method`
concurrency race is fixed and explicit arguments are honored from `:around`
methods; and `dotcl:backtrace-with-args` adds argument values to backtraces.
Windows UNC paths (`\\server\share\...`) now work with `directory`, `probe-file`,
and related operations -- the server is kept as the pathname host instead of being
mis-parsed as a local directory.

## v0.1.12 -- 2026-06-18

### Precompile your Lisp from a plain PackageReference

A project that references `DotCL.Runtime` can now precompile an ASDF system to a
fasl at build time with a single property -- no repo checkout and no global tool
install. Point `DotclProjectAsd` at your `.asd`:

```xml
<PropertyGroup>
  <DotclProjectAsd>$(MSBuildProjectDirectory)/MyApp.asd</DotclProjectAsd>
</PropertyGroup>
<ItemGroup>
  <PackageReference Include="DotCL.Runtime" Version="0.1.12" />
</ItemGroup>
```

The build walks the system's `:depends-on` graph, compiles each component, and
writes a deployment manifest next to your output. At run time, load it in one
call:

```csharp
DotclHost.Initialize();
DotclHost.LoadFromManifest(
    Path.Combine(AppContext.BaseDirectory, "dotcl-fasl", "dotcl-deps.txt"));
```

Compilation runs in-process inside MSBuild (no subprocess), reusing the runtime
the package already ships, so the feature adds only a few KB to the package. It
requires building with the .NET 10 SDK. A Lisp error during the build surfaces as
an ordinary MSBuild error. The `.asd` file name must match the system name
(`MyApp.asd` <-> `(defsystem "MyApp" ...)`).

GUI and heavy-dependency apps work too. The build does **not** need the .NET
types your Lisp references to be loaded -- a `dotnet:define-class` that inherits,
say, `Avalonia.Application` compiles fine without Avalonia in the build process;
the base type is resolved when the fasl is loaded. For that to succeed, force the
relevant assemblies to load before `LoadFromManifest`:

```csharp
DotclHost.Initialize();
_ = typeof(Avalonia.Application).Assembly;   // referencing one type pulls it in
DotclHost.LoadFromManifest(manifest);
```

### Script arguments

`dotcl file.lisp arg1 arg2` runs `file.lisp` as a script and passes the trailing
arguments through to `uiop:command-line-arguments`. Arguments after the script
file are treated as the program's argv (the Unix convention), so passing a data
path -- `dotcl viewer.lisp image.png` -- no longer tries to load `image.png` as
Lisp source.

### `dotcl build` and a tidier CLI

ASDF system compilation is now a subcommand:

```
dotcl build MyApp.asd --output obj/MyApp.fasl
```

`dotcl --help` lists only user-facing options; build-tooling flags are internal.
New `--no-init` skips the user init file, and `--readline` / `--no-readline`
force the line-editing REPL on or off (it is on by default for an interactive
console, off when input is piped).

### Gray Streams predicates

`open-stream-p`, `force-output`, `finish-output`, and `clear-output` now accept
Gray Streams instances (any object for which `streamp` returns true), matching
the behavior of `input-stream-p` / `output-stream-p`. Output flush operations
trampoline to the corresponding `stream-force-output` / `stream-finish-output` /
`stream-clear-output` generic functions.

## v0.1.11 -- 2026-06-17

### Type-declared .NET calls compile to a direct call

When the receiver and arguments of `dotnet:invoke` carry a static .NET type via
`(the (dotnet "Type.FullName") x)`, the call now compiles to a direct `callvirt`
to the resolved overload instead of a runtime member lookup -- about 3.5x faster
than the (already cached) dynamic path. Untyped calls are unchanged, so this is
opt-in:

```lisp
(dotnet:invoke (the (dotnet "System.Text.StringBuilder") sb) "get_Length")
```

### uiop:run-program redirection and :directory

`dotcl:launch-process` now takes per-stream redirection specs (`:stream`, a file
pathname, `nil`, or inherit) and a working directory, so `uiop:run-program` /
`uiop:launch-program` correctly handle file and null output/input redirection and
the `:directory` argument.

### Custom metaclasses

`ensure-class` and `defclass`'s `(:metaclass ...)` option now honor a custom
metaclass: the resulting class is an instance of that metaclass (so `class-of`
and `typep` agree on the class metaobject), slots the metaclass adds beyond
`standard-class` are stored on the class metaobject (readable/writable with
`slot-value`), and the metaclass's inherited `initialize-instance` /
`shared-initialize` methods run when the class is created -- so `:after`-computed
metaclass slots are initialized too.

### dotnet:new with optional-only constructors

`(dotnet:new "Type")` now works for a type whose only constructor has
all-optional parameters (e.g. `FluentTheme(Uri? baseUri = null)`), supplying the
defaults like C#'s `new T()`.

### Windows desktop assemblies

WinForms and WPF assemblies load by simple name --
`(dotnet:load-assembly "PresentationFramework")` -- with transitive
shared-framework references resolved automatically. WinForms runs from the plain
runtime; full WPF should be hosted in a WindowsDesktop (`UseWPF`) app. See
`docs/windows.md` for the recipe, including the STA thread + message-pump setup.

### Embedding (DotCL.Runtime)

The `DotCL.Runtime` package now copies `dotcl.core` and the `contrib` tree to a
referencing project's build output, so `DotclHost.FindCore()` and
`(require :dotnet-class)` (i.e. `dotnet:define-class`) work from a plain
`PackageReference` with no manual asset wiring.

## v0.1.10 -- 2026-06-16

### Faster .NET interop calls

`dotnet:invoke` and `dotnet:static` now cache the resolved method per call shape
(receiver type, member name, argument types), so a hot interop loop pays member
lookup and overload resolution only once -- roughly 4.6x faster on repeated calls.
COM/IDispatch targets, `params` / by-ref methods, and calls with `nil` arguments
keep the previous dynamic dispatch, so behavior is unchanged.

### External processes via uiop:run-program

A new `dotcl:launch-process` primitive exposes a streaming child-process handle
(stdin/stdout/stderr, wait, exit code), and `uiop:run-program` /
`uiop:launch-program` are implemented on top of it.

### Compiler macros are applied during compilation

Compiler macros defined with `define-compiler-macro` (or via
`(setf (compiler-macro-function ...) ...)`) are now expanded while compiling call
forms, per CLHS 3.2.2.1 -- previously they were registered but never consulted. A
macro that declines (returns the original form) or a locally shadowed operator
leaves the call untouched.

### Correct class identity for same-named .NET types

Two .NET types that share a simple name in different namespaces (e.g.
`System.Collections.ArrayList` vs. another `ArrayList`) now map to distinct Lisp
classes, so `class-of`, `typep`, and method dispatch no longer conflate them.

### Embedding (DotCL.Runtime)

The embeddable runtime library gains `DotclHost.ToClr` (convert a Lisp value to a
.NET object), `DotclHost.Register` (expose a host function to Lisp), and a
precompiled-only mode that forbids runtime code generation -- for hosts where
dynamic code is unavailable (AOT / IL2CPP-style targets). `DotCL.Runtime` now
multi-targets `net8.0` in addition to `net10.0`.

## v0.1.9 -- 2026-06-13

### Performance: native int64 fixnum arithmetic

Fixnum-declared numeric code now compiles to native `int64` operations instead
of boxing every intermediate value. This covers `(the fixnum ...)` expressions,
`(signed-byte N)` / `(unsigned-byte N)` / `bit` declared locals, and locals whose
value range is inferred from their initializer. A new SIL peephole pass removes
redundant load/store and dead stack traffic. `+` / `-` / `*` / `ash` still promote
to bignum on int64 overflow (a value-range proof gates the unboxed path), so the
optimization is transparent to correctness.

Self-recursive calls no longer re-resolve the function from its symbol on every
entry (the function is threaded through as a hidden argument). Combined with the
above, tight recursive/numeric benchmarks improve substantially (e.g. `tak` and
`trtak` are several times faster; `ackermann` ~25% faster). `double-float` and
`single-float` literals and unary negation now use native r8/r4 arithmetic.

### Thread-safe generic-function dispatch

Calling a generic function from multiple threads while another thread defines
methods on it no longer corrupts dispatch. Previously a concurrent `defmethod`
during dispatch could surface as a spurious `CALL-NEXT-METHOD: no next method`
error or a hang/crash (notably when driving a GUI from a separate thread). The
method list is now copy-on-write.

### CLOS / MOP

- Method dispatch honors `:argument-precedence-order` from `defgeneric`.
- Standard generic functions preserve their lambda list, and the MOP readers
  (`generic-function-lambda-list`, etc.) return the real names.
- `slot-definition` metaobjects are dispatchable; `slot-definition-class`,
  `standard-instance-access`, integer `slot-definition-location`, and
  `slot-boundp`/`slot-makunbound-using-class` are wired up -- enough MOP for
  custom-metaclass dynamic slots.
- `defmethod` specializers work on `dotnet:define-class` instances and on raw
  CLR types (dispatch on a .NET object's class).

### .NET interop

- `dotnet:resolve-type` is now public -- turn a type-name string into a
  `System.Type` (#17).
- `dotnet:invoke-generic` -- call generic instance methods (#23).
- `dotnet:invoke` / `dotnet:static` may omit trailing parameters that have C#
  default values (#24).
- `dotnet:define-class` supports method/constructor overloading.
- `type-of` / `class-of` on a wrapped CLR object now report the CLR type instead
  of `T`, and `typep` against it works (#31).
- Lisp strings backed by a character vector now marshal to a .NET `String` when
  passed to `dotnet:` calls (previously they could reach .NET as the raw vector).
- `dotcl:thread-object` returns the underlying `System.Thread` of a dotcl thread
  (#26).
- Built-in `dotnet:` functions carry docstrings, surfaced through `documentation`
  (and `(setf documentation)` is now a callable function) (#25).

### Debugging

- `dotcl:backtrace` and `dotcl:print-backtrace` -- Lisp-callable backtraces; the
  printed form now includes call arguments.
- `dotcl:jit-disassemble` (contrib) -- view the JIT-generated native code of a
  compiled function.
- REPL: readline is interruptible, and UP/DOWN history direction is fixed.

### Fixes

- A leading `~` in a file name string passed to `load` / `open` / `probe-file`
  now expands to the user's home directory, not just `(pathname "~/...")` (#19).
- `make install` on Linux/macOS no longer fails to locate `crossgen2` (a host-RID
  detection bug added stray whitespace to the lookup path) (#21).
- `+` / `-` / `*` fast paths and `ash` with a constant shift promote to bignum
  correctly on int64 overflow instead of wrapping.
- `(setf accessor)` calls resolve by symbol identity, fixing cross-package
  mis-dispatch of same-named accessors.

## v0.1.8 -- 2026-05-22

### ANSI test suite: 21928/21929 pass (99.995%)

One additional conformance fix since 0.1.7: `FORMAT ~E` subnormal double
rounding now passes consistently (was flaky). Known failure: `DEFGENERIC.ERROR.1`
(SBCL-compatibility warn instead of error, intentional).

### New: `dotnet:call-base` -- invoke base class methods

`(dotnet:call-base self "MethodName" arg1 arg2 ...)` calls the base class
implementation of a virtual method non-virtually, equivalent to C# `base.Method(args)`.
Useful in `dotnet:define-class` method overrides for MonoGame, MAUI, etc.:

```lisp
(:methods
  ("Draw" ((gt "Microsoft.Xna.Framework.GameTime")) :returns Void :override t
    (dotnet:call-base self "Draw" gt)
    ;; custom drawing logic
    ))
```

### New: `dotnet:define-class` -- base constructor arguments

`:ctor` bodies may now start with `(:base arg1 arg2 ...)` to pass arguments
to the base class constructor (C# `: base(...)`):

```lisp
(dotnet:define-class "MyRenderer" ("SomeBaseRenderer")
  (:ctor ((device "GraphicsDevice"))
    (:base device)
    (initialize-renderer self device)))
```

### New: `dotnet:define-class` -- constructors with arguments supported

`:ctor` can have arguments as per the previous example.
The parameter list consists of `(<name> <type>)` pairs.

However, only one constructor is currently supported; any additional
constructors after the first will be silently ignored.

### New: `dotnet:ref` works on C# arrays

`(dotnet:ref arr index)` and `(setf (dotnet:ref arr index) val)` now work
on plain C# arrays (`T[]`), in addition to indexed collections like `List<T>`
and `Dictionary<K,V>`.

### New: `compile-macrolet` is NativeAOT-compatible

`compile-macrolet` no longer uses `Reflection.Emit` internally. Macro
expanders are now interpreted via a lightweight evaluator, making
`macrolet` available in NativeAOT and IL2CPP builds.

### New: MOP `slot-value-using-class`

`slot-value-using-class` generic function dispatch is now supported for
custom metaclasses, enabling MOP-level slot access interception.

### New: `dotcl:dotcl-homedir-pathname` -- ASDF source-registry integration

`dotcl:dotcl-homedir-pathname` returns the parent directory of dotcl's
`contrib/` folder as a pathname, analogous to SBCL's `sbcl-homedir-pathname`.
This enables ASDF's `wrapping-source-registry` to discover dotcl's contrib
systems automatically, so libraries that depend on `dotcl-thread` (e.g.
bordeaux-threads) can be loaded without manual registry configuration.

### Bug fixes

- **Build**: `make install` now correctly finds `crossgen2` on Linux with
  .NET 8+ (Ubuntu 22.04/24.04 reported `RID: ubuntu.xx.xx-x64`; the Makefile
  now normalizes to the portable `linux-x64` NuGet package name).
- **Build**: `(setf documentation)` error when running `make compile-asdf-fasl`
  with an installed `dotcl` binary against a fresh source checkout is fixed.
- **CLOS**: `next-method-p` now returns `nil` correctly in all call paths,
  including `(funcall #'next-method-p)` inside primary methods when no
  next method exists.
- **Compiler**: `defgeneric` lambda-list congruence check now correctly
  identifies required parameters when `&optional` is present.
- **Compiler**: `(setf documentation)` on `cl:` symbols no longer mutates
  the wrong slot due to package-qualified setf key lookup.

## v0.1.7 -- 2026-05-16

### ANSI test suite: 21927/21929 pass (99.99%)

Updated to the latest ansi-test submodule (21791 -> 21929 tests). Four
conformance fixes were applied:

- **`make-load-form-saving-slots`**: now returns CLHS 3.2.4.2-compliant
  creation + init forms. Unknown keyword arguments now signal `program-error`
  (previously ignored via `&allow-other-keys`).
- **`PROBE-FILE` with logical pathnames**: fixed translation during test
  sandbox execution (test infrastructure fix).
- **`DEFGENERIC :argument-precedence-order`**: the check now verifies that
  *all* required parameters appear in the list, not just that listed
  parameters are required parameters.
- **`DEFMETHOD` optional parameter count**: now requires an exact match with
  the generic function (was only rejecting the method-has-more case).

Known failures: `FORMAT.E.26` (subnormal double rounding, flaky) and
`DEFGENERIC.ERROR.1` (SBCL-compatibility warn instead of error, intentional).

### New: `dotcl-repl` -- terminal readline contrib

`contrib/dotcl-repl` provides a line-editing REPL with history and basic
readline-style key bindings on all platforms. Load with `(require "dotcl-repl")`.

### New: `cerror` starts the interactive debugger

`cerror` now invokes the debugger with an active `CONTINUE` restart rather
than immediately continuing. Matches the CLHS specification.

### New: `DOTCL:GC`

`(dotcl:gc)` forces a .NET garbage collection. Useful for memory-sensitive
applications and testing.

### Bug fixes

- **CLOS**: cross-package `compute-class-precedence-list` bug fixed (classes
  defined in a different package than their superclasses could fail to inherit
  correctly).
- **CLOS**: `default-initarg` thunk results are now correctly unwrapped from
  `MvReturn` wrappers.
- **Compiler**: `let` bindings now correctly shadow symbol-macro bindings in
  the same scope.
- **Compiler**: builtin function lookup is now restricted to the `CL` package,
  preventing accidental shadowing by user-defined functions with CL-like names.
- **Compiler**: free-variable analysis now correctly walks `cond` test
  expressions (closures capturing variables used only in `cond` conditions
  were broken).
- **Compiler**: `load-time-value` slot IDs are now namespaced per compiled
  module, preventing collisions when multiple FASLs are loaded.
- **Compiler**: mutation detection for `setf` with compound place expressions
  now correctly marks the variable as mutated (fixes missing boxing).
- **Runtime**: `FORMAT` now accepts character vectors (`char-vector`) as
  format control strings.
- **Runtime**: `(and integer ...)` compound type intersection is now
  normalized to a numeric range for `subtypep`.
- **Runtime**: `*READ-SUPPRESS*` is now also bound as a Lisp dynamic variable
  during `#-`/`#+` feature conditional exclusion.
- **Runtime**: `defstruct` now re-registers `*struct-info*` at FASL load
  time, fixing cross-module struct accessor calls after `load`.
- **Runtime**: `make-load-form` protocol is now applied when serializing
  `LispInstance` objects to FASL.

## v0.1.6 -- 2026-05-07

### New: `DotCL.Runtime` embeddable library NuGet package

`DotCL.Runtime` is now published as a separate NuGet package
(`PackageId=DotCL.Runtime`, `OutputType=Library`). Projects that embed
dotcl can now reference it without the `NU1212` error:

```xml
<PackageReference Include="DotCL.Runtime" Version="0.1.6" />
```

The package bundles `dotcl.core` as a content file, so it is automatically
copied to the consuming project's output directory. The `DotclAsLibrary=true`
workaround used by the sample projects is eliminated.

### New: `save-application` improvements

- `:r2r t` enables ReadyToRun AOT compilation (`--self-contained` only).
- `:no-self-contained t` now correctly passes `--no-self-contained` to
  `dotnet publish` (was silently ignored before).
- Single-file compression is applied automatically for self-contained builds.

### New: `save-application :executable` -- ASDF/UIOP standalone exe

`save-application` with `:executable t` produces a standalone executable
that invokes the Lisp image's top-level entry point. `--help` and
`--version` flags are forwarded to the Lisp side rather than intercepted
by dotcl.

### New: `dotcl:getcwd`

`(dotcl:getcwd)` returns the current working directory as a pathname,
matching the behaviour of `uiop:getcwd`.

### Changed: ANSI conformance 21791/21791 (100%)

- `defmethod` docstrings are retrievable via `(documentation name 'method)`.
- `defgeneric` / `defmethod` CLHS error conditions tightened.
- `read-char` / `peek-char`: `recursive-p` no longer overrides `eof-error-p`.
- `reader`: `recursive-p` argument implemented.
- `defstruct`: `:print-function` / `:print-object` options implemented.
- `defgeneric`: `RegisterFunctionOnSymbol` skips package lock for GFs.
- `defmethod`: optional arity may be less than the GF's.
- `reader`: `SET-MACRO-CHARACTER` / `FlattenTopLevel` unwrap `MvReturn` leak.
- `asdf`: `:package-local-nicknames` added to target features; `defgeneric`
  redefinition demoted to a warning for ASDF compatibility.
- Symbol reference in non-FASL mode changed to inline lookup.

## v0.1.5 -- 2026-05-06

CLHS conformance pass: completed a chapter-by-chapter audit of CLHS
chapters 2-25 and fixed the spec violations found. ANSI test pass count
is 21789/21791 (99.99%; the 2 remaining failures are intentional
SBCL-compatible deviations).

### Spec compliance

Reader / Printer / Format:
- `with-standard-io-syntax` resets `*print-readably*` to T.
- `peek-char` no longer double-echoes on echo streams.
- `get-dispatch-macro-character` returns the registered function.
- `print-unreadable-object` evaluates `:type` / `:identity` at runtime.
- `princ` dynamically binds `*print-escape*` to nil.
- `#\Space` prints as `#\Space` (CLHS 22.1.3.2).
- `fresh-line` is correct after `write-char` / `write-string` / `terpri`.
- FORMAT `~G` (general floating-point) and `~$` (monetary) implemented.
- `#+` / `#-` match feature names with package equality, fixing both
  `#-common-lisp` suppression and the non-keyword feature case.

Pathnames / Files / Streams:
- `translate-logical-pathname` handles string patterns; supports `**`
  inferiors and lowercases components when translating to physical.
- `pathname-match-p` matches `**` against nil-directory pathnames.
- `translate-pathname` recognizes logical-pathname strings.
- `ensure-directories-exist` returns a pathname.
- `make-broadcast-stream` writes to every component.
- Operations on closed streams signal `stream-error`.

CLOS:
- `print` / `write` / `princ` dispatch through the `print-object` GF
  for CLOS instances. User-defined `print-object` methods now take
  effect from `print` (previously only direct calls worked).
- `shared-initialize` overrides existing slot values from initargs, so
  `reinitialize-instance` actually applies its initargs.
- `macro-function` returns NIL for `IF` (special operator).

Documentation:
- `defclass`, `defstruct`, `defun`, and `defmacro` doc strings are
  retrievable via `(documentation name <type>)`. (`defmethod` is a
  follow-up.)

Type / error conformance:
- `typep` recognizes `(MOD n)` type specifiers.
- `defstruct` rejects `setf` on `:read-only` slots.
- `write-byte` signals `type-error` on non-binary-output streams.
- `name-char` accepts string designators.
- `code-char` returns NIL for codes >= `char-code-limit`.
- `nth` signals `type-error` on negative indices.
- `apply` signals `type-error` when the last argument is not a proper
  list.
- `invoke-restart` signals `control-error` when the restart is not
  active.
- `intern` returns the correct `:internal` / `:external` / `:inherited`
  status keyword.
- `copy-symbol` copies `SetfFunction` when `copy-props` is true.

### Added

- `compare-and-swap` / `atomic-incf` / `atomic-decf` macros in the
  `DOTCL` package (lock-based).

## v0.1.4 -- 2026-05-04

CLOS / MOP and ecosystem compatibility release.

### Changed

- ANSI test count reached 21791/21791 briefly during this cycle
  (LOGICAL-PATHNAME.ERROR.9, PROBE-FILE.4, DEFCLASS.ERROR.23,
  DEFGENERIC.30 fixes).
- Method lambda-list congruence relaxed to allow methods with fewer
  optionals than the GF (SBCL behavior; required for Gray-stream
  libraries like `babel` / `fast-io` / `quri` / `chunga`).
- `defgeneric` warns instead of erroring when an existing ordinary
  function is replaced (SBCL behavior; required for `cl-ppcre` etc.).
- `slot-value` works on `defstruct` instances.

### Added

- MOP: `make-instance 'standard-generic-function` / `'standard-method`,
  `reinitialize-instance` on class objects, `validate-superclass` as a
  GF, and custom slot options -- unblocking `closer-mop` and libraries
  built on it.
- Reader: full Unicode character-name support (UCD-derived tables
  generated at build time), including non-BMP `#\Uxxxxxxxx`.
- `with-compilation-unit` honors `:override`.
- Threading primitives exposed as the `DOTCL` public API.
- `bordeaux-threads-2` lock timeout / `with-timeout`.
- `trivial-gray-streams` lambda-list and `stream-element-type` GF fixes.

## v0.1.3 -- 2026-05-03

Ecosystem and demo support.

### Added

- `dotcl:run-process` public API.
- `dotcl:command-line-arguments` public API.
- `MonoGameLispDemo` csproj toggles TFM/RID per host OS.
- `MauiLispDemo` workload restore step documented.

### Fixed

- `LispErrorFormat` / `LispWarnFormat` now use the real `format`
  implementation (better diagnostic output).
- Windows path normalization applied as an `asdf` load advice.
- `crossgen2` path auto-detected from the host RID.
- CI build no longer fails when `git describe` is unavailable.

## v0.1.2 -- 2026-05-03

Build, packaging, and toolchain release.

### Added

- `compile-file :target-features` for cross-compiling FASLs against a
  different feature set; per-OS asdf fasl loading.
- `--version` reports a `git describe`-derived semver string.
- `:package-local-nicknames` added to `*features*`.

### Fixed

- Public mirror build / install issues (dotcl/dotcl #1, #2).
- `ros-pack`: per-RID tarballs now have the `runtime` exec bit set, and
  cross-RID R2R FASL duplication is removed.
- `handler-case`: `*in-try-block*` propagation in `var-is-special`
  branches.
- Copy-propagation peephole removes single-reference `let` / `let*`
  locals.

## v0.1.1 -- 2026-04-30

RID expansion release.

### Changed

- **R2R AOT FASLs now ship for win-x64, win-arm64, linux-x64, linux-arm64,
  osx-x64, osx-arm64.** v0.1.0 only had R2R for win-arm64; other
  platforms used the framework-dependent FASL (slower cold start).
- Added per-RID nupkgs: `dotcl.win-x64`, `dotcl.linux-x64`,
  `dotcl.linux-arm64`, `dotcl.osx-x64`, `dotcl.osx-arm64`.

### Notes

- 32-bit builds (win-x86) intentionally not shipped.
- crossgen2 cross-compile is used; FASLs for non-host RIDs are produced
  on the win-arm64 dev machine.

## v0.1.0 -- 2026-04-29

Initial public release.

### Highlights

- Common Lisp implementation on .NET 10. Lisp source is compiled to CIL
  and runs on the .NET JIT -- same Lisp image runs on Windows, macOS, and
  Linux across x86-64 and ARM64.
- Broadly conforms to the ANSI Common Lisp standard (verified against
  the [ansi-test suite](https://gitlab.common-lisp.net/ansi-test/ansi-test)).
- `dotnet:` package for .NET interop: instantiate types, invoke methods,
  subclass via `dotnet:define-class` (real .NET classes emitted from
  Lisp; frameworks like MAUI / ASP.NET Core / MonoGame see them as
  ordinary subclasses).
- ASDF support (forked + adapted, ships as IL-only `.fasl` for
  cross-platform load).
- Working sample integrations in `samples/`: ASP.NET Core, MAUI,
  MonoGame, MCP server.

### Known limitations

- Single-image model (load-time codegen). No separate compilation per
  file in the traditional Lisp sense.
- Multi-platform R2R AOT currently only available for `win-arm64`.

### License

MIT. See [`LICENSE`](LICENSE).
