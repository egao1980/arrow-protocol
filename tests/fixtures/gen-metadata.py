"""Metadata fixtures (arrow-protocol#22): file, schema and field level.

uv run --with pyarrow==26.0.1 python -I gen-metadata.py <dir>
"""
import sys
import pyarrow as pa, pyarrow.ipc as ipc, pyarrow.parquet as pq

out = sys.argv[1]
schema = pa.schema(
    [pa.field("temp", pa.float64(), metadata={"description": "Temperatur in °C", "raw": b"\xff\x00\x01"}),
     pa.field("place", pa.struct([pa.field("city", pa.utf8(), metadata={"description": "都市"})])),
     pa.field("plain", pa.int32())],
    metadata={"title": "Wetter – 気温", "empty": ""})
t = pa.table([pa.array([1.5, None]), pa.array([{"city": "Bern"}, {"city": "東京"}], schema.field("place").type),
              pa.array([1, 2], pa.int32())], schema=schema)
with pq.ParquetWriter(f"{out}/metadata.parquet", schema, compression="none") as w:
    w.write_table(t)
    w.add_key_value_metadata({"origin": "站 7"})
with ipc.new_file(f"{out}/metadata.arrow", schema, metadata={"origin": "站 7"}) as w:
    w.write_table(t)
with ipc.new_stream(f"{out}/metadata.arrows", schema) as w:
    w.write_table(t)
