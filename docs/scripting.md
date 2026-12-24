# Writing scripts

A file of Lisp, run and then done:

```console
$ dotcl hello.lisp
```

```lisp
;;; hello.lisp
(format t "~&hello~%")
```

dotcl exits when the file has been read, so a script does not need to say so.

## Arguments

`dotcl:script-arguments` is the list of what came after the file name:

```console
$ dotcl greet.lisp world 2
```

```lisp
;;; greet.lisp
(destructuring-bind (&optional (who "someone") (times "1")) (dotcl:script-arguments)
  (dotimes (i (parse-integer times))
    (format t "~&hello ~a~%" who)))
```

The arguments are strings, in order, with nothing else in the list -- no program
name, no flags belonging to dotcl itself. Outside a script (a REPL, `--eval`,
`--load`) it is empty, unless arguments are given after `--` (below).

Anything after the file name belongs to the script, dashes included, so a script
can take `--verbose` without dotcl reading it first:

```console
$ dotcl build.lisp --verbose out/
```

Without a script file, `--` ends dotcl's own options. Everything after it is
the program's arguments, never a script to run and never an option, and
`dotcl:script-arguments` returns it as above:

```console
$ dotcl --load server.lisp --eval '(server:main)' -- --port 8080 conn.json
```

Here `(dotcl:script-arguments)` is `("--port" "8080" "conn.json")`. After a
script file `--` is just one of that script's arguments.

`dotcl:command-line-arguments` is a different thing and is easy to reach for by
mistake. It is shaped the way `uiop:command-line-arguments` expects to find it --
`("dotcl" "--" "world" "twice")` -- so a script's own arguments are what follows
the `--`, and reading the first element answers `"dotcl"`. Use it when handing
the whole command line to code that expects the uiop shape; use
`dotcl:script-arguments` for everything else.

An application fasl run as `dotcl app.fasl a b` is given its arguments the same way as a script: `uiop:command-line-arguments` and `dotcl:script-arguments` both answer `("a" "b")`.

## Exit code

Falling off the end of the file exits 0. `dotcl:quit` sets the code:

```lisp
(handler-case (do-the-work)
  (error (condition)
    (format *error-output* "~&~a~%" condition)
    (dotcl:quit 1)))
```

An unhandled error also exits non-zero, after printing the condition, so a script
that does nothing about failure still reports it to the shell.

The report is one line. An error the runtime raises (a type error from `+`, an undefined
function, a reader error) is `file:line: message`; when it was raised inside a
function you defined, the line is where that function is defined. A condition your own code
signals with `error` is reported as `file:line: TYPE: message`, with the line of the
top-level form being loaded (or the function's definition, as above). A program read
from standard input is reported as `<stdin>:line:`. To see the Lisp
call stack too, run the script with `DOTCL_BACKTRACE=1` in the environment: the
frames (function names and arguments, innermost first) are printed under the
line. Frames of the .NET runtime are not shown, and a call in tail position
does not leave a frame.

That holds even when a restart is available. In a REPL at a terminal an
unhandled error stops at the debugger and you pick a restart; a script run, like
a REPL whose input is piped in, has nobody to ask, so the
debugger prints the condition and the restarts that were available and then
unwinds, and the process exits non-zero. It does not choose a restart on the
program's behalf -- the restarts in scope usually belong to a library rather than
to the script, so taking one would resume at the next form as though the error
had been handled. If a script should carry on past a particular error, say so
with `handler-case` or `handler-bind` around the form that signals it.

## Running a script directly

A `#!` line on the first line is ignored, so a script can be executable on
Unix-like systems:

```lisp
#!/usr/bin/env dotcl
(format t "~&~a~%" (dotcl:script-arguments))
```

```console
$ chmod +x greet.lisp
$ ./greet.lisp world
```

## A script on standard input

`-` in place of the file name reads the script from standard input, and the
rest of the line is its arguments as for a file. With no program named at all
and standard input not a terminal, plain `dotcl` does the same:

```console
$ echo '(print (+ 1 2))' | dotcl
$ generate-code | dotcl - world twice
```

Standard input is the program only when nothing else is: with a file, `--load`
or `--eval` on the line it is the program's data (`... | dotcl --eval
'(print (read-line))'`), and `dotcl repl` stays a REPL. A file named `-` is run
as `./-`.

## `--load` and `--eval`

`--load` and `--eval` do their work and exit, the same as a script does, and they
can be repeated and mixed -- they run in the order given:

```console
$ dotcl --load setup.lisp --eval '(run-report)'
```

The difference from a positional file is what the program is: with a positional
file the script is the program and the rest of the line is its arguments, while
`--load` and `--eval` are instructions to dotcl. A `--load`ed file therefore has
no `script-arguments` of its own.

That is also how to run something and then look around, since `repl` after a
positional file would be one of the file's arguments:

```console
$ dotcl --load app.lisp repl
```

## Speed

A script pays for reading and compiling itself every run. For something run
often, compile it once with `compile-file` and load the fasl, or package the
whole system as a tool -- see [Packaging an app](dotcl-pack.md).
