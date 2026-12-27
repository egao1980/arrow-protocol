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

`large-view.arrow` (large_string, large_binary, large_list, fixed_size_list,
string_view and binary_view columns: inline and out-of-line views, nulls),
`dictionary.arrow` / `dictionary.arrows` (dictionary<int8 / int32, string>,
IPC file and stream) and `dictionary-delta.arrows` (a stream whose second
batch follows a delta DictionaryBatch): pyarrow 26.0.1, same `gen-xcheck.py`
(#19; `ipc-types-test.lisp` spells the expected values out). The generator
rewrites every file it makes: run it into a scratch directory and copy only
the new files, so the frozen ones stay as they are.

`null-column.arrow` / `null-column.arrows` (columns int32, null, utf8, null:
a Null column has only a FieldNode, no buffers) and `null-column.parquet`
(int32, null, utf8; the null column is an all-null INT32 with the UNKNOWN
logical type): pyarrow 26.0.1, same `gen-xcheck.py` (#25;
`null-column-test.lisp` spells the expected values out). Pass files that
arrow-protocol wrote as extra arguments to print pyarrow's view of them.

`polars.arrow`, `polars-oldest.arrow` (CompatLevel.oldest: large_string),
`polars-batches.arrow` (two record batches), `polars.arrows` (stream),
`polars-zstd.arrow` / `polars-lz4.arrow` (compressed bodies, refused with
ARROW-UNSUPPORTED-TYPE): polars 2.2.0, `uv run --with polars==2.2.0 --with
pyarrow==26.0.1 python -I gen-polars.py <dir>` (#31). polars writes the file's
leading Schema message with no continuation marker or length; the reader takes
the schema and blocks from the footer. `polars-ipc.sexp` holds pyarrow's
reading of each file (`polars-ipc-test.lisp`).

`metadata.parquet`, `metadata.arrow`, `metadata.arrows` (file, schema and
field metadata, a struct child's too; non-ASCII, empty and binary values):
pyarrow 26.0.1, `uv run --with pyarrow==26.0.1 python -I gen-metadata.py <dir>`
(#22; `metadata-test.lisp` spells the expected values out).

`float16.parquet` (float16 columns with dictionary, PLAIN, BYTE_STREAM_SPLIT
and DELTA_BYTE_ARRAY pages, and a list<float16>; no `ARROW:schema`): pyarrow
26.0.1, `uv run --with pyarrow==26.0.1 --with numpy python -I gen-float16.py
<dir>` (#20; the bit patterns are in `float-bits-test.lisp`).
