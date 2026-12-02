"""Regression fixtures from the pyarrow cross-check (arrow-protocol 0.4.3).

uv run --with pyarrow==26.0.1 python -I gen-xcheck.py <dir>
"""
import sys
import pyarrow as pa, pyarrow.ipc as ipc, pyarrow.parquet as pq

out = sys.argv[1]

# Arrow C++ omits FlatBuffers fields at their default: Int.is_signed=false,
# Date.unit=MILLISECOND, Timestamp.unit=SECOND, Field.nullable=false.
t = pa.table([pa.array([255, 0], pa.uint8()), pa.array([2**64 - 1, 1], pa.uint64()),
              pa.array([86400000, 0], pa.date64()), pa.array([1, -1], pa.timestamp("s"))],
             schema=pa.schema([pa.field("u8", pa.uint8()), pa.field("u64", pa.uint64()),
                               pa.field("d64", pa.date64()),
                               pa.field("ts_s", pa.timestamp("s"), nullable=False)]))
with ipc.new_file(f"{out}/defaults.arrow", t.schema) as w:
    w.write_table(t)

# A type arrow-protocol IPC does not read: must signal, not decode as null.
ls = pa.table({"ls": pa.array(["a", "b"], pa.large_string())})
with ipc.new_file(f"{out}/large-string.arrow", ls.schema) as w:
    w.write_table(ls)

# Snappy dictionary page whose compressed size equals its plain size.
pq.write_table(pa.table({"f64": pa.array([2.25, None, -1e300, 0.0])}),
               f"{out}/snappy-dict.parquet", compression="snappy")

# Parquet stores time32[s] / timestamp[s] in ms and date64 as date32;
# ARROW:schema has the Arrow types.
pq.write_table(pa.table({"t32s": pa.array([59, None], pa.time32("s")),
                         "d64": pa.array([86400000, None], pa.date64()),
                         "ts_s": pa.array([1, None], pa.timestamp("s")),
                         "dur": pa.array([5, None], pa.duration("us")),
                         "ts_tz": pa.array([7, None], pa.timestamp("us", "Europe/Paris"))}),
               f"{out}/temporal.parquet", compression="none")

# Lists nested in lists and in structs (#18): the reader indexed inner lists
# per outer row.
pq.write_table(pa.table({
    "ll": pa.array([[["a"], []], None, [], [["b", "c"]]], pa.list_(pa.list_(pa.string()))),
    "ls": pa.array([[{"n": "x", "t": [1, 2]}, {"n": None, "t": None}], None, [],
                    [{"n": "y", "t": []}]],
                   pa.list_(pa.struct([("n", pa.string()), ("t", pa.list_(pa.int32()))])))}),
    f"{out}/nested-lists.parquet", compression="none")

# IPC decode of large / view / fixed-size list / dictionary layouts (#19).
lv = pa.table({
    "ls": pa.array(["a", None, "héllo"], pa.large_string()),
    "lb": pa.array([b"\x00\x01", b"", None], pa.large_binary()),
    "ll": pa.array([[1, 2], None, []], pa.large_list(pa.int32())),
    "fl": pa.array([[1, 2], None, [3, None]], pa.list_(pa.int16(), 2)),
    "sv": pa.array(["short", None, "a string longer than twelve octets"], pa.string_view()),
    "bv": pa.array([b"\x01\x02\x03", b"binary view payload > 12", None], pa.binary_view())})
with ipc.new_file(f"{out}/large-view.arrow", lv.schema) as w:
    w.write_table(lv)

dt = pa.table({
    "d8": pa.DictionaryArray.from_arrays(pa.array([0, 1, None, 0], pa.int8()),
                                         pa.array(["x", "y"])),
    "d32": pa.DictionaryArray.from_arrays(pa.array([2, 0, 1, 2], pa.int32()),
                                          pa.array(["p", None, "r"]))})
with ipc.new_file(f"{out}/dictionary.arrow", dt.schema) as w:
    w.write_table(dt)
with ipc.new_stream(f"{out}/dictionary.arrows", dt.schema) as w:
    w.write_table(dt)

# Stream with a delta DictionaryBatch: the second batch adds "c" to ["a", "b"].
dty = pa.dictionary(pa.int32(), pa.string())
b1 = pa.record_batch([pa.DictionaryArray.from_arrays(pa.array([0, 1], pa.int32()),
                                                     pa.array(["a", "b"]))], names=["d"])
b2 = pa.record_batch([pa.DictionaryArray.from_arrays(pa.array([2, 0, None], pa.int32()),
                                                     pa.array(["a", "b", "c"]))], names=["d"])
with ipc.new_stream(f"{out}/dictionary-delta.arrows", b1.schema,
                    options=ipc.IpcWriteOptions(emit_dictionary_deltas=True)) as w:
    w.write_batch(b1)
    w.write_batch(b2)

# A Null column has no buffers in IPC, only a FieldNode (#25); in Parquet it
# is an all-null INT32 column with the UNKNOWN logical type.
nt = pa.table({"i": pa.array([1, None, 3], pa.int32()), "n": pa.nulls(3),
               "s": pa.array(["a", None, "ccc"]), "z": pa.nulls(3)})
with ipc.new_file(f"{out}/null-column.arrow", nt.schema) as w:
    w.write_table(nt)
with ipc.new_stream(f"{out}/null-column.arrows", nt.schema) as w:
    w.write_table(nt)
pq.write_table(pa.table({"i": pa.array([1, None, 3], pa.int32()), "n": pa.nulls(3),
                         "s": pa.array(["a", None, "ccc"])}),
               f"{out}/null-column.parquet", compression="none")

# Optional: files arrow-protocol wrote for the same tables; print pyarrow's view
# (null-column-test.lisp spells it out).
for p in sys.argv[2:]:
    if p.endswith(".parquet"):
        r = pq.read_table(p)
    elif p.endswith(".arrows"):
        r = ipc.open_stream(p).read_all()
    else:
        r = ipc.open_file(p).read_all()
    print(p, r.schema, r.to_pydict())
