(in-package #:arrow-protocol/tests)

;;; Regressions from the pyarrow 26 cross-check (fixtures: gen-xcheck.py).

(defun field-types (table)
  (mapcar #'arrow-field-type (arrow-schema-fields (arrow-table-schema table))))

(defun cells-of (table name)
  (coerce (arrow-array-values (table-column table name)) 'list))

(deftest pyarrow-ipc-flatbuffer-defaults
  "Arrow C++ omits FlatBuffers fields at their default value."
  (let ((tb (decode (read-octets-file (fixture-path "defaults.arrow")) :format :arrow)))
    (ok (equal '(:uint8 :uint64 :date64 (:timestamp :s)) (field-types tb))
        "Int.is_signed false, Date.unit MILLISECOND, Timestamp.unit SECOND")
    (ok (equal '(255 0) (cells-of tb "u8")))
    (ok (equal (list (1- (expt 2 64)) 1) (cells-of tb "u64")))
    (ok (equal '(86400000 0) (cells-of tb "d64")))
    (ok (equal '(1 -1) (cells-of tb "ts_s")))
    (ok (equal '(t t t nil) (mapcar #'arrow-field-nullable (arrow-schema-fields (arrow-table-schema tb))))
        "Field.nullable false is omitted")))

(deftest pyarrow-ipc-large-string-decodes
  (ok (equal '("a" "b")
             (cells-of (decode (read-octets-file (fixture-path "large-string.arrow")) :format :arrow)
                       "ls"))
      "large_string decodes (#19), not refused and not null"))

(deftest pyarrow-parquet-snappy-equal-size-page
  (if (not (arrow-protocol::parquet-codec-available-p :snappy))
      (ok t "cl-stack-snappy not loaded")
      (ok (equal '(2.25d0 :null -1d300 0d0)
                 (cells-of (decode (read-octets-file (fixture-path "snappy-dict.parquet")) :format :parquet)
                           "f64"))
          "a Snappy page as long as its plain bytes is still decompressed")))

(deftest pyarrow-parquet-stored-temporal-units
  (let ((tb (decode (read-octets-file (fixture-path "temporal.parquet")) :format :parquet)))
    (ok (equal '((:time32 :s) :date64 (:timestamp :s) (:duration :us) (:timestamp :us "Europe/Paris"))
               (field-types tb)))
    (ok (equal '(59 :null) (cells-of tb "t32s")) "TIME_MILLIS back to seconds")
    (ok (equal '(86400000 :null) (cells-of tb "d64")) "DATE back to date64 ms")
    (ok (equal '(1 :null) (cells-of tb "ts_s")))
    (ok (equal '(5 :null) (cells-of tb "dur")))
    (ok (equal '(7 :null) (cells-of tb "ts_tz")))))

(deftest parquet-temporal-logical-types
  "Times and timestamps carry TIME / TIMESTAMP logical types (#12); seconds
   and date64 are stored as Arrow C++ stores them and read back."
  (let* ((types '((:time32 :s) (:time32 :ms) (:time64 :us) (:time64 :ns) :date64
                  (:timestamp :s) (:timestamp :ms) (:timestamp :us "UTC") (:timestamp :ns)))
         (schema (make-arrow-schema (loop for ty in types for i from 0
                                          collect (make-arrow-field :name (format nil "c~D" i) :type ty))))
         (values (loop for ty in types collect (if (eq ty :date64) (list 86400000 :null) (list 3 :null))))
         (table (make-table schema :columns (mapcar #'make-arrow-array types values)))
         (octets (encode table :format :parquet :compression :uncompressed))
         (stored (decode octets :format :parquet))
         (bare (decode (encode table :format :parquet :compression :uncompressed :store-schema nil)
                       :format :parquet)))
    (ok (equalp types (field-types stored)))
    (ok (equal values (loop for i below (length types) collect (cells-of stored (format nil "c~D" i)))))
    (ok (equal '((:time32 :ms) (:time32 :ms) (:time64 :us) (:time64 :ns) :date32
                 (:timestamp :ms) (:timestamp :ms) (:timestamp :us "UTC") (:timestamp :ns))
               (field-types bare))
        "without ARROW:schema the logical types give the stored types")
    (ok (equal '(3000 :null) (cells-of bare "c0")) "seconds stored as milliseconds")
    (ok (equal '(1 :null) (cells-of bare "c4")) "date64 stored as days")))

(deftest parquet-map-key-value-has-no-logical-type
  ;; an empty LogicalType is UNDEFINED, which pyarrow refuses on a group
  (let* ((table (make-table (make-arrow-schema '(("m" (:map :utf8 :int32))))
                            :columns (list (make-arrow-array '(:map :utf8 :int32) (list (ht "k" 1))))))
         (md (arrow-protocol::%read-parquet-file-metadata
              (encode table :format :parquet :compression :uncompressed)))
         (kv (find "key_value" (getf md :schema) :key (lambda (e) (getf e :name)) :test #'string=)))
    (ok kv)
    (ok (null (getf kv :logical)))))

(deftest parquet-unsupported-leaf-signals
  (ok (signals (encode (make-table (make-arrow-schema '(("h" :no-such-type)))
                                   :columns (list (make-arrow-array :float16 '(1.5f0))))
                       :format :parquet)
               'arrow-unsupported-type)))

(deftest ipc-float16-round-trip
  (let* ((values '(1.5f0 :null -2.0f0 65504.0f0 0.0f0))
         (table (make-table (make-arrow-schema '(("h" :float16)))
                            :columns (list (make-arrow-array :float16 values)))))
    (dolist (fmt '(:file :stream))
      (ok (equal values (cells-of (decode-ipc (encode-ipc table :format fmt)) "h")) (format nil "~S" fmt)))
    (ok (search (coerce #(#x00 #x3e #x00 #x00 #x00 #xc0 #xff #x7b) '(vector (unsigned-byte 8)))
                (encode-ipc table))
        "binary16 little-endian: 1.5 = #x3e00, -2 = #xc000, 65504 = #x7bff")))

(deftest parquet-decimal-width-from-stored-schema
  (let* ((table (make-table (make-arrow-schema '(("d" (:decimal 9 2 32)) ("e" (:decimal 10 2 256))))
                            :columns (list (make-arrow-array '(:decimal 9 2 32) '(5/4 :null))
                                           (make-arrow-array '(:decimal 10 2 256) '(-1/100 :null)))))
         (back (decode (encode table :format :parquet :compression :uncompressed) :format :parquet)))
    (ok (equal '((:decimal 9 2 32) (:decimal 10 2 256)) (field-types back)))
    (ok (equal '(5/4 :null) (cells-of back "d")))
    (ok (equal '(-1/100 :null) (cells-of back "e")))))

(deftest parquet-null-column-unknown-logical-type
  (let* ((table (make-table (make-arrow-schema '(("n" :null)))
                            :columns (list (make-arrow-array :null '(:null :null)))))
         (bare (decode (encode table :format :parquet :compression :uncompressed :store-schema nil)
                       :format :parquet)))
    (ok (equal '(:null) (field-types bare)) "UNKNOWN logical type reads as null")
    (ok (equal '(:null :null) (cells-of bare "n")))))

(deftest pyarrow-parquet-nested-lists
  "#18: pyarrow's list<list<utf8>> and list<struct<n, t: list<int32>>>."
  (let ((tb (decode (read-octets-file (fixture-path "nested-lists.parquet")) :format :parquet)))
    (ok (equalp (list #(#("a") #()) :null #() #(#("b" "c")))
                (cells-of tb "ll")))
    (ok (equalp (list (vector (ht "n" "x" "t" #(1 2)) (ht "n" :null "t" :null))
                      :null
                      #()
                      (vector (ht "n" "y" "t" #())))
                (cells-of tb "ls")))))
