# bench

The three measurements dotcl runs on itself, so the numbers in
[docs/benchmarks.md](../docs/benchmarks.md) can be reproduced. That page is a
snapshot from one commit and one machine for each measurement; it is not
updated as the code changes. One directory per measurement:

- `csharp-parity/`: small kernels written in fully declared Lisp and in C#,
  timed on the same runtime (`make bench-parity`). `modes.lisp` and
  `process-modes.lisp` say when per-process times fall into two groups.
- `il-parity/`: the same data structures in C# and in Lisp, compared by the IL
  instructions each compiler emits (`make il-parity`).
- `cl-bench-runner/`: runs the cl-bench suites on dotcl and SBCL and merges the
  times into `bench-state.json` (`make bench`, `make bench-state`,
  `make bench-survey`). See [its README](cl-bench-runner/README.md) for the
  `BENCH_GC_EACH` option.

The public CI does not run these.
