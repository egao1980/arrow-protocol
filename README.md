# arrow-protocol

CLOS Apache Arrow / Parquet for [cl-stack](https://github.com/egao1980/cl-stack). Implements `serdes-protocol` `:arrow` (IPC) and `:parquet`.

Native Lisp codec — **not** a CFFI wrap of Arrow C++. Wave-1 covers the type/encoding subset below.

```lisp
(asdf:load-system "arrow-protocol")

(let* ((schema (stack-arrow:make-arrow-schema
                (list (stack-arrow:make-arrow-field :name "n" :type :int32)
                      (stack-arrow:make-arrow-field :name "s" :type :utf8))))
       (table (stack-arrow:table-from-rows
               (list (alexandria:alist-hash-table '(("n" . 1) ("s" . "a")) :test #'equal))
               :schema schema)))
  (stack-arrow:encode table :format :arrow)
  (stack-arrow:encode table :format :parquet)
  (serdes-protocol:encode table :format :arrow)
  (serdes-protocol:encode table :format :parquet))
```

| Call | `:arrow` | `:parquet` |
|------|----------|------------|
| `encode` / `decode` | IPC file (`ARROW1` + footer) | parquet file |
| `stream-encode-value` / `stream-decode-value` | IPC stream (schema, batches, EOS) | signals `arrow-error` |

Missing values are `:null` (boolean `nil` stays false). Timestamps are epoch integers in the type’s unit.

**Decimals** (`(:decimal precision scale [bit-width])`, bit width 32, 64, 128 or 256; by default 128 up to 38 digits, else 256). A cell is the decimal's value as an exact rational: `12.34` at scale 2 is `617/50`, `3.00` is `3` — the same through IPC (file, stream), the C Data Interface and Parquet. `make-arrow-array` accepts integers, ratios and floats (read with `rationalize`, so `12.34d0` → `617/50`); a value with digits past the scale or more digits than the precision signals `decimal-not-representable` (an `arrow-type-error`; slots `value` `precision` `scale` `reason` = `:scale` / `:precision` / `:not-a-number`) with restarts `use-value` and, for `:scale`, `round-to-scale` (half to even). Nothing is rounded silently. Values read from IPC, C Data or Parquet are not checked against the precision (Arrow C++ does not either; DuckDB exports HUGEINT, up to 39 digits, as decimal(38, 0)); encoders check the scale and that the unscaled integer fits its storage width (`reason :width`). Bind `*check-decimal-precision*` to `nil` to build arrays from such data yourself. On the wire the unscaled integer `value × 10^scale` is stored as Arrow specifies — two's complement **little-endian**, 4 / 8 / 16 / 32 octets — and in Parquet as INT32 (precision ≤ 9), INT64 (≤ 18) or a **big-endian** FIXED_LEN_BYTE_ARRAY (16 octets up to 38 digits, else 32), as the Parquet spec specifies. `decimal-unscaled value scale &optional precision`, `decimal-to-rational unscaled scale`, `decimal-value value spec` and `decimal-byte-width spec` convert. (Before 0.4.0 IPC wrote big-endian and decoded to the unscaled integer, and an integer cell meant the unscaled integer.)

**Column storage** follows the Arrow layout. Fixed-width types (int8…uint64, float32/64, date, time, timestamp, duration) keep their values in a specialized vector, e.g. `(simple-array double-float (*))`; bool is a packed bitmap; utf8 / binary are int32 offsets plus one octet vector. Nulls are a separate validity bitmap (octets, LSB-first, 1 = valid, `nil` when there are none) with a cached null count. Decimal, fixed-size-binary, float16, list, struct and map stay boxed (a `simple-vector` with `:null`).

| | |
|--|--|
| `make-arrow-array type values` | Lisp values (`:null` for nulls) → typed storage; a value that does not fit signals `arrow-type-error` |
| `make-typed-arrow-array type data &key validity null-count offsets length` | wraps an existing specialized vector (or bitmap / octets + offsets), no copy |
| `array-ref`, `array-null-p`, `array-value-octets` | element access; `array-value-octets` → `(values octets start end)` of a utf8 / binary value, no copy |
| `arrow-array-data` / `-validity` / `-offsets` / `-null-count` / `-kind` / `-element-type` / `-typed-p` | the buffers themselves (do not modify) |
| `arrow-array-values` | boxed `simple-vector` view, built on first use and cached |
| `make-column-builder` / `column-builder-push` / `column-builder-finish` | build one column value by value |

IPC write copies each typed buffer into the message body with one `memcpy` ([`buffer-protocol`](https://github.com/egao1980/buffer-protocol)), and IPC read copies each body buffer out the same way. On a big-endian host, or on ABCL (whose CFFI copies a vector instead of pinning it, and whose arrays box floats and 64-bit integers), the same functions run a per-element little-endian loop with identical output.

**Floats** keep every bit through IPC and Parquet: infinities, -0.0, subnormals and NaN payloads, float16 too (since 0.7.1; before, a float16 NaN or infinity was an error). A float16 value too large for the type is written as infinity. In Parquet a float16 column is a FIXED_LEN_BYTE_ARRAY(2) with the FLOAT16 logical type, as pyarrow writes it (since 0.8.0; before, it was read as `(:fixed-size-binary 2)` and not written).

**ABCL** (tested in CI since 0.6.3). Float64 and 64-bit integer columns are `simple-vector`s there, and `make-typed-arrow-array` takes one for those types. Text goes through [`encoding-protocol`](https://github.com/egao1980/encoding-protocol): a code point past U+FFFF is a surrogate pair in an ABCL string and its 4 UTF-8 octets in the column, so utf8 values round-trip octet for octet through IPC, Parquet and the C Data Interface. A float decimal value is read as the simplest rational that reads back as that float (`12.34d0` → 617/50) on every Lisp. Not yet on ABCL: gzip Parquet pages (compression-protocol#27) and empty `:static` buffers (buffer-protocol#9).

**Foreign storage.** A fixed-width, bool, utf8 or binary array may keep its buffers in foreign or static memory as [`buffer-protocol`](https://github.com/egao1980/buffer-protocol) buffers, with an Arrow-style `arrow-array-offset`. Every accessor and IPC / Parquet encode work on it. `copy-arrow-array a &key storage` (or `copy-arrow` for batches / tables) copies the buffers with one `memcpy` each, into Lisp vectors (`:lisp`, the default), static vectors (`:static`: stable address, `aref`-able; 64-byte aligned where `stack-buffer:static-alignment-supported-p` says so, SBCL on Linux / macOS, else the static-vectors default) or 64-byte-aligned foreign memory (`:foreign`). `combine-batches table &key storage` and `table-column table name &key storage` take the same kinds: each fixed-width column gets one `memcpy` per batch straight from the source buffers (foreign batches are copied once); bool, utf8 and binary columns too (offsets rebased, validity bitmaps merged at any offset); boxed columns (nested, decimal, ...) stay Lisp values. A `:static` / `:foreign` result owns its buffers, even for a one-batch table; `:lisp` returns a one-batch table's batch as it is. `release-arrow` / `with-arrow-storage` drop the references (and free owned buffers); reading a released array signals `stack-buffer:buffer-released-error`.

### Arrow C Data Interface: `arrow-protocol/c-data`

```lisp
(asdf:load-system "arrow-protocol/c-data")   ; package stack-arrow-c

;; import: zero-copy views, the producer's release runs once, at scope exit
(stack-arrow-c:with-imported-arrow (batch (stack-arrow-c:import-record-batch array-ptr schema-ptr))
  (arrow-protocol:array-ref (first (arrow-protocol:arrow-record-batch-columns batch)) 0))

;; export: the consumer owns the structs and calls release (any thread)
(stack-arrow-c:export-arrow-schema (arrow-protocol:arrow-table-schema table) schema-ptr)
(stack-arrow-c:export-record-batch batch array-ptr :start 0 :length 2048)
(stack-arrow-c:export-arrow-stream table stream-ptr)
```

| | |
|--|--|
| `c-arrow-schema`, `c-arrow-array`, `c-arrow-array-stream` | the C structs (`(cffi:with-foreign-object (p '(:struct stack-arrow-c:c-arrow-array)))`) |
| `format-to-type` / `type-to-format` | format strings ⇄ type specs, every arrow-protocol type (`tsu:UTC`, `d:p,s[,bits]`, `w:n`, `+l`, `+s`, `+m`, ...) |
| `import-arrow-array ptr schema`, `import-record-batch ptr schema`, `import-arrow-columns ptr schema &key select` | move the struct into Lisp memory, view its buffers; `schema` is an ArrowSchema pointer, an `arrow-schema` / field / type, or `parse-c-schema`'s result |
| `import-arrow-schema ptr`, `import-arrow-field ptr` | Lisp schema; releases the C schema unless `:release nil` |
| `import-arrow-stream ptr`, `map-arrow-stream fn ptr`, `do-arrow-stream` | ArrowArrayStream → table, or one batch at a time |
| `with-imported-arrow`, `import-release-count` | scoped release; producer releases called so far |
| `export-arrow-array`, `export-record-batch`, `export-arrow-schema`, `export-arrow-stream` | fill a struct the consumer then owns |
| `export-live-count`, `export-release-count` | exported structs not yet released; release callbacks run |

What is shared and what is copied:

| direction | zero-copy | copied |
|--|--|--|
| import | int8…uint64, float32/64, date, time, timestamp, duration, bool, utf8, binary; large utf8 / binary share the data, copy only the offsets | string / binary views (`vu` / `vz` → utf8 / binary), decimal, fixed-size binary, float16, null, list, struct, map, dictionary-encoded columns (decoded to the value type): arrow-protocol stores those as boxed Lisp values |
| export | buffers already `:static` / `:foreign` (imported arrays, `copy-arrow-array :storage :foreign`) | Lisp vectors (the GC may move them): one `memcpy` per buffer into 64-byte-aligned memory; boxed columns are encoded into fresh buffers |

Ownership follows the spec: an imported struct is moved (its `release` set to NULL), every view of it shares one buffer-protocol owner, and the producer's `release` runs exactly once, with the last `release-arrow` (a finalizer is only a backstop, and warns `stack-buffer:buffer-leaked`). An export's `private_data` is a handle-table id; its `release` callback takes a lock, frees and drops references, and never signals, so a consumer may call it from any thread. `offset`, `null_count = -1` and NULL validity buffers are honoured both ways; unsupported formats (intervals, unions, run-end encoded, list views) signal `arrow-unsupported-type` only when that column is imported.

**Metadata** (0.7.0). An alist of strings at three levels, in the places pyarrow uses:

| level | write | read |
|--|--|--|
| field | `(make-arrow-field … :metadata '(("description" . "…")))`, struct children too | `arrow-field-metadata` |
| schema | `(make-arrow-schema fields :metadata …)` | `arrow-schema-metadata` |
| file | `:key-value-metadata` of `encode`, `encode-parquet`, `encode-ipc` | `parquet-key-value-metadata`, `ipc-key-value-metadata` (footer only, no data decoded) |

- Field and schema metadata go through IPC files and streams, Parquet, the C Data Interface, `:columns` and the table functions. A list's element and a map's key and value have no field in the type, so theirs is dropped.
- The schema's metadata is in the Parquet footer too, as pyarrow writes it: `(serdes-protocol:encode table :format :parquet)` needs no option for it. `:key-value-metadata` wins for a key in both. Read back, the schema has its own list; a file without `ARROW:schema` gives it the footer's.
- A value may be octets. IPC and `ARROW:schema` keep them; the Parquet footer holds text, so there they are base64. A value that is not UTF-8 is read as octets.
- `ARROW:schema` is refused at every level, `ARROW:extension:*` at file and schema level (`arrow-schema-error`). On a field the extension keys are what makes an extension column.
- An IPC stream has no file level (`arrow-encode-error`).
- Size: a Parquet footer is under 4 GiB by format, and pyarrow reads one string up to 100 MB by default. Schema metadata counts about 2.3 times (footer, and base64 in `ARROW:schema`).
- With `:footer-key` the metadata is encrypted with the footer; with `:plaintext-footer` it can be read by anyone.

**Write defaults:** parquet uses dictionary + snappy when `cl-stack-snappy` is loaded, else uncompressed. Nested write is compliant 3-level LIST. Encryption is `AES_GCM_V1` via `crypto-protocol` (`:footer-key`).

Parquet footer field 5 (`key_value_metadata`) stores **`ARROW:schema`** by default — base64 of the IPC schema message, same convention as pyarrow / Arrow C++ `store_schema()`. `:store-schema nil` omits it; decode then uses the SchemaElement tree. Times and timestamps carry the TIME / TIMESTAMP logical types (UTC-adjusted when the timestamp has a time zone), null columns UNKNOWN. As in Arrow C++, `(:time32 :s)` and `(:timestamp :s ...)` are stored in milliseconds and `:date64` as DATE (days); decode converts back to the `ARROW:schema` type (also for pyarrow files: durations stored as plain INT64, decimal32 / 64 / 256 labels). A stored type that does not correspond to the column (or an `ARROW:schema` arrow-protocol cannot read) falls back to the SchemaElement type. `parquet-schema` / `parquet-key-value-metadata` read the footer only.

`parquet-schema` → `arrow-schema` is faithful when field 5 is present. Compiling that to `defschema` is still lossy — go through [`schema-protocol-arrow`](https://github.com/egao1980/schema-protocol-arrow) `parse-schema` / `:format :arrow`.

**Soft natives:** `cl-stack-snappy` / `cl-stack-zstd` / `cl-stack-brotli` / chipz+salza2 (gzip). Missing decode codec → `arrow-unsupported-type`.

IPC decode signals `arrow-unsupported-type` for types it does not read (large utf8 / binary / list, string / binary views, fixed-size list, list views, intervals, unions, run-end encoded, dictionary-encoded fields) instead of guessing. Deferred: Arrow dictionary/union/extension in IPC, Flight, C Device Interface, `AES_GCM_CTR_V1`, KMS.

CI: canned [`cl-repository`](https://github.com/egao1980/cl-repository) (`test-system.yml` / `publish-source.yml`). Deps from `ghcr.io/egao1980/cl-systems`.

## License

MIT
