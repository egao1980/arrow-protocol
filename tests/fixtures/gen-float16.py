"""float16 columns (Parquet FLOAT16 logical type) written by pyarrow (#20).

uv run --with pyarrow==26.0.1 --with numpy python -I gen-float16.py <dir>
"""
import sys
import numpy as np, pyarrow as pa, pyarrow.parquet as pq

out = sys.argv[1]

# infinities, NaNs with payload, -0, 0, the smallest subnormal, 1.5, 65504
bits = np.array([0x7c00, 0xfc00, 0x7e00, 0xfe03, 0x8000, 0, 1, 0x3e00, 0x7bff, 0], np.uint16)
x = pa.array(bits.view(np.float16), pa.float16(), mask=np.array([False] * 9 + [True]))
lists = pa.ListArray.from_arrays(pa.array([0, 2, 2, 3, 3, 3, 3, 3, 3, 3, 4]),
                                 pa.array(np.array([1.5, -2, 0.5, 7], np.float16)))
pq.write_table(pa.table({"dict": x, "plain": x, "split": x, "delta": x, "list": lists}),
               f"{out}/float16.parquet", compression="none", store_schema=False,
               use_dictionary=["dict"],
               column_encoding={"plain": "PLAIN", "split": "BYTE_STREAM_SPLIT",
                                "delta": "DELTA_BYTE_ARRAY"})
