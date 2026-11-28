"""Writes decimal.arrow (IPC file) and decimal.arrows (IPC stream) with pyarrow."""
import sys
from decimal import Decimal as D
import pyarrow as pa, pyarrow.ipc as ipc

out = sys.argv[1]
cols = {
    "d0":   (pa.decimal128(10, 0),  [D("0"), D("-1"), None, D("9999999999"), D("-9999999999")]),
    "d2":   (pa.decimal128(9, 2),   [D("123.45"), D("-0.07"), None, D("9999999.99"), D("-9999999.99")]),
    "d18":  (pa.decimal128(38, 18), [D("1.000000000000000001"), D("-0.000000000000000001"), None,
                                     D("99999999999999999999.999999999999999999"), D("0")]),
    "d38":  (pa.decimal128(38, 38), [D("0." + "9" * 38), D("-0." + "9" * 38), None, D("0." + "0" * 37 + "1"), D("0")]),
    "d256": (pa.decimal256(40, 3),  [D("1" + "0" * 30), D("-0.001"), None, D("9" * 37 + ".999"), D("0")]),
    "d32":  (pa.decimal32(9, 2),    [D("1.25"), D("-1.25"), None, D("9999999.99"), D("0")]),
    "d64":  (pa.decimal64(18, 4),   [D("12345678901234.5678"), D("-1"), None, D("0.0001"), D("0")]),
}
t = pa.table({k: pa.array(v, type=ty) for k, (ty, v) in cols.items()})
with ipc.new_file(f"{out}/decimal.arrow", t.schema) as w:
    w.write_table(t)
with ipc.new_stream(f"{out}/decimal.arrows", t.schema) as w:
    w.write_table(t)
print(t.schema)
