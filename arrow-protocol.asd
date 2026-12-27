(defsystem "arrow-protocol"
  :version "0.7.1"
  :description "CLOS Apache Arrow / Parquet for cl-stack; implements serdes-protocol :arrow / :parquet"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("cffi" "serdes-protocol"
               (:version "binary-protocol" "0.3.0")
               (:version "encoding-protocol" "0.12.0")
               (:version "compression-protocol" "0.3.0")
               (:version "buffer-protocol" "0.3.0"))
  :properties (:cl-repo
               (:ci (:with ("cl-stack-snappy" "cl-stack-zstd" "cl-stack-brotli"
                            "compression-backend-chipz" "crypto-backend-ironclad"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "types")
               (:file "buffers")
               (:file "array")
               (:file "table")
               (:file "storage")
               (:file "flatbuffers")
               (:file "ipc")
               (:file "rle")
               (:file "delta")
               (:file "dremel")
               (:file "compress")
               (:file "crypto")
               (:file "parquet")
               (:file "protocol")
               (:file "serdes"))
  :in-order-to ((test-op (test-op "arrow-protocol/tests"))))

(defsystem "arrow-protocol/c-data"
  :description "Arrow C Data and C Stream Interface: zero-copy import, export to C consumers"
  :depends-on ("arrow-protocol" "cffi" "uiop" "bordeaux-threads"
               (:version "buffer-protocol" "0.3.0"))
  :serial t
  :pathname "src/c-data"
  :components ((:file "package")
               (:file "structs")
               (:file "format")
               (:file "import")
               (:file "export")))

(defsystem "arrow-protocol/tests"
  :depends-on ("arrow-protocol" "arrow-protocol/c-data" "serdes-protocol"
               (:version "binary-protocol" "0.3.0")
               "compression-backend-chipz" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "types-test")
               (:file "ipc-test")
               (:file "parquet-test")
               (:file "serdes-test")
               (:file "fixture-test")
               (:file "typed-test")
               (:file "c-data-test")
               (:file "decimal-test")
               (:file "xcheck-test")
               (:file "ipc-types-test")
               (:file "null-column-test")
               (:file "combine-storage-test")
               (:file "polars-ipc-test")
               (:file "metadata-test")
               (:file "float-bits-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
