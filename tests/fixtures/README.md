Frozen pyarrow 25 dumps. Lisp owns the `.sexp` expected rows. Do not regenerate in CI.

`decimal.arrow` (IPC file) and `decimal.arrows` (IPC stream): pyarrow 26.0.1,
`uv run --with pyarrow==26.0.1 python -I gen-decimal.py <dir>` (decimal32 /
64 / 128 / 256, scales 0–38, nulls, max / min at the precision).
`decimal-ipc.sexp` holds the rows pyarrow reads back, written as Lisp
rationals (each value as `Fraction(Decimal)`), so the expected values do not
come from arrow-protocol. Decimal cells are the decimal's value: 123.45 is
`12345/100`.

`defaults.arrow`, `large-string.arrow`, `snappy-dict.parquet`, `temporal.parquet`, `nested-lists.parquet`:
pyarrow 26.0.1, `uv run --with pyarrow==26.0.1 python -I gen-xcheck.py <dir>`
(regressions found by the pyarrow cross-check; see `xcheck-test.lisp`).
