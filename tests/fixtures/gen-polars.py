"""IPC files written by polars (#31), checked against pyarrow's reading.

uv run --with polars==2.2.0 --with pyarrow==26.0.1 python -I gen-polars.py <dir>

polars writes the IPC file's leading Schema message without the
continuation marker and length prefix; pyarrow (and the spec) take the
schema from the footer and the batches from the footer blocks.
Writes polars-*.arrow / .arrows and polars-ipc.sexp: for each file, the
columns pyarrow reads back (None -> :null, date -> days since 1970-01-01).
"""
import datetime as dt, io, sys
import polars as pl, pyarrow as pa, pyarrow.ipc as ipc

out = sys.argv[1]
df = pl.DataFrame({
    "name": ["Alice", "Bob", None], "age": [7, 77, None],
    "score": [1.5, None, -2.25], "ok": [True, False, None],
    "cat": pl.Series(["x", "y", "x"], dtype=pl.Categorical),
    "en": pl.Series(["lo", None, "hi"], dtype=pl.Enum(["lo", "hi"])),
    "d": [dt.date(2024, 1, 2), None, dt.date(1970, 1, 1)]})

files = {
    "polars.arrow": lambda b: df.write_ipc(b),
    "polars-oldest.arrow": lambda b: df.write_ipc(b, compat_level=pl.CompatLevel.oldest()),
    "polars-batches.arrow": lambda b: df.write_ipc(b, record_batch_size=2),
    "polars.arrows": lambda b: df.write_ipc_stream(b),
    # Compressed bodies: arrow-protocol signals ARROW-UNSUPPORTED-TYPE.
    "polars-zstd.arrow": lambda b: df.write_ipc(b, compression="zstd"),
    "polars-lz4.arrow": lambda b: df.write_ipc(b, compression="lz4"),
}
EPOCH = dt.date(1970, 1, 1)

def lisp(v):
    if v is None: return ":null"
    if v is True: return "t"
    if v is False: return "nil"
    if isinstance(v, dt.date): return str((v - EPOCH).days)
    if isinstance(v, str): return '"' + v.replace("\\", "\\\\").replace('"', '\\"') + '"'
    if isinstance(v, float): return repr(v) + "d0"
    return str(v)

sexp = [";; polars 2.2.0 files, as pyarrow 26.0.1 reads them (gen-polars.py)."]
for name, write in files.items():
    b = io.BytesIO(); write(b); octets = b.getvalue()
    with open(f"{out}/{name}", "wb") as f:
        f.write(octets)
    src = pa.BufferReader(octets)
    t = (ipc.open_stream(src) if name.endswith(".arrows") else ipc.open_file(src)).read_all()
    cols = " ".join(f'("{c}" ({" ".join(lisp(v) for v in t.column(c).to_pylist())}))'
                    for c in t.column_names)
    sexp.append(f'("{name}" {t.num_rows} {cols})')
with open(f"{out}/polars-ipc.sexp", "w") as f:
    f.write("\n".join(sexp) + "\n")
