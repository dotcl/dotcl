# dotcl-async

Promises and computations that can wait for them, with the same names and meaning as the
`JS:ASYNC-FUNCTION`, `JS:ASYNC`, `JS:AWAIT`, `JS:AWAIT-ALL` and `JS:CAN-AWAIT-P` of the clysm `JS`
package. Host independent: it knows nothing about JavaScript. A host layer specialises `THEN`
for its own promise objects and re-exports these symbols from its `JS` package.

    (require "dotcl-async")
    (let ((p (dotcl-async:async (lambda () (+ 1 2)))))
      (dotcl-async:async (lambda () (dotcl-async:await p))))

* `async-function fn` returns a function that starts `fn` as a computation and returns a promise.
* `async fn &rest args` starts `fn` on `args` as a computation, returns its promise.
* `await promise` waits inside a computation; signals `async-rejected` for a rejected promise and
  `cannot-await` where waiting is impossible. A value that is not a promise is returned as it is.
* `await-all promises` waits for all; the first rejection is signalled at once.
* `can-await-p` is true where `await` can wait for a pending promise.
* `make-promise`, `resolve`, `reject`, `promise-state`, `promise-value`, and the generic function
  `then` (`thenable on-fulfilled on-rejected`) for the host layers.

Backends. `:auto` takes the first that applies:

* `:os-thread` when the build has the `:thread-support` feature: each computation runs on a thread
  of its own (it starts from the global values of the specials and runs concurrently).
* `:green` when the function started is an interpreted closure (what `eval` makes without
  Reflection.Emit, or under `:interpret`): a resumable evaluator runs its body on the host thread.
  `await` of a pending promise stores the continuation in the promise callback; settling the promise
  runs the computation on until its next wait. The computation sees the dynamic bindings of its
  caller until its first wait; while it waits they are taken out of the symbols. A wait inside a
  compiled or .NET frame (the function of `mapcar`, a callback) signals `cannot-await`.
  The evaluator runs `quote function if progn let let* setq block return-from tagbody go catch throw
  unwind-protect flet labels lambda and or when unless cond handler-bind handler-case the locally values
  multiple-value-call multiple-value-prog1 macrolet symbol-macrolet progv eval-when load-time-value`, the whole lambda list (`&optional &rest &key &aux`, supplied-p,
  defaults that wait, special parameters), multiple values, global macros (`dolist`, `dotimes`, `case`, `setf`,
  `multiple-value-bind`, ...), global and local symbol macros, and the calls of interpreted closures.
  `signal`, `warn`, `cerror`, `restart-bind` (so `restart-case`, `with-simple-restart`, `assert` and `check-type`
  work) and the functions that look restarts up (`invoke-restart`, `find-restart`, `compute-restarts`,
  `restart-name`, `abort`, `continue`, `muffle-warning`, `use-value`, `store-value`) run on the computation's own
  state, so handlers and restarts established before a wait are still there after it. A restart object made by
  `restart-bind` in a computation is for the evaluator's code only: a compiled or .NET frame that is handed one
  (`#'restart-name` given to `mapcar`) does not know it. `signal`, `warn` and `cerror` called in a computation reach only the handlers the computation has established:
  a `handler-bind` of the host around the call does not see them, as on `:os-thread`, where the computation runs on a
  thread with stacks of its own (the test file runs the same 36 programs on both backends and compares the results).
  A computation can be killed by the host layer
  (`dotcl-async::%kill-computation`): it unwinds through its cleanup forms, which may wait, and its promise is
  rejected with `computation-killed`. There is no timeout: a cleanup form that waits for a promise nobody settles
  keeps the computation, and its promise, pending, and a second kill does nothing.
* `:run-to-completion`: the body runs at once, to the end, in the calling thread; waiting for a promise
  that is still pending is an error. Also what `:green` does with a function that is not an interpreted closure.
