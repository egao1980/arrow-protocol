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
