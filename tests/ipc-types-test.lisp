(in-package #:arrow-protocol/tests)

;;; IPC decode of large offsets, views, fixed-size lists and dictionary
;;; encoding (#19). Fixtures: pyarrow 26.0.1, gen-xcheck.py; the expected
;;; values are written out here, not computed by arrow-protocol.

(defun octs (&rest bytes)
  (coerce bytes '(vector (unsigned-byte 8))))

(defun fixture-table (name)
  (decode (read-octets-file (fixture-path name)) :format :arrow))

(deftest ipc-large-and-view-types
  (let ((tb (fixture-table "large-view.arrow")))
    (ok (equal '(:utf8 :binary (:list :int32) (:list :int16) :utf8 :binary) (field-types tb))
        "large / view / fixed-size list read as their value types")
    (ok (equal (list "a" :null (coerce '(#\h #\LATIN_SMALL_LETTER_E_WITH_ACUTE #\l #\l #\o) 'string))
               (cells-of tb "ls"))
        "large_string")
    (ok (equalp (list (octs 0 1) (octs) :null) (cells-of tb "lb")) "large_binary")
    (ok (equalp (list #(1 2) :null #()) (cells-of tb "ll")) "large_list<int32>")
    (ok (equalp (list #(1 2) :null (vector 3 :null)) (cells-of tb "fl")) "fixed_size_list<int16, 2>")
    (ok (equal (list "short" :null "a string longer than twelve octets") (cells-of tb "sv"))
        "string_view: inline, null, out of line")
    (ok (equalp (list (octs 1 2 3) (babel:string-to-octets "binary view payload > 12") :null)
                (cells-of tb "bv"))
        "binary_view: inline, out of line, null")))

(deftest ipc-large-offsets-over-2gib-signal
  (ok (signals (arrow-protocol::%narrow-offsets
                (make-array 2 :initial-contents (list 0 (expt 2 31))) :utf8)
               'arrow-unsupported-type)
      "64-bit offsets past 2 GiB are refused as the C Data import refuses them"))

(deftest ipc-dictionary-file-and-stream
  (dolist (name '("dictionary.arrow" "dictionary.arrows"))
    (let ((tb (fixture-table name)))
      (ok (equal '(:utf8 :utf8) (field-types tb)) (format nil "~A: value types" name))
      (ok (equal '("x" "y" :null "x") (cells-of tb "d8")) (format nil "~A: int8 indices" name))
      (ok (equal '("r" "p" :null "r") (cells-of tb "d32"))
          (format nil "~A: int32 indices, null dictionary value" name)))))

(deftest ipc-dictionary-delta-stream
  (let ((tb (fixture-table "dictionary-delta.arrows")))
    (ok (= 2 (length (arrow-table-batches tb))))
    (ok (equal '("a" "b" "c" "a" :null) (cells-of tb "d"))
        "the delta DictionaryBatch appends \"c\" to [\"a\", \"b\"]"))
  (with-open-file (in (fixture-path "dictionary-delta.arrows") :element-type '(unsigned-byte 8))
    (let ((s (make-instance 'arrow-protocol::arrow-binary-input-stream
                            :underlying in :backend (make-arrow-serdes-backend))))
      (ok (equal '("a" "b") (cells-of (serdes-protocol:stream-decode-value s) "d"))
          "serdes stream: first batch")
      (ok (equal '("c" "a" :null) (cells-of (serdes-protocol:stream-decode-value s) "d"))
          "serdes stream: batch after the delta")
      (ok (eq :eof (serdes-protocol:stream-decode-value s))))))
