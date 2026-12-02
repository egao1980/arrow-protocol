(in-package #:arrow-protocol/tests)

;;; A Null column has no buffers in IPC, only a field node (#25). Fixtures:
;;; pyarrow 26.0.1, gen-xcheck.py; expected values written out by hand.

(defparameter *null-column-cells*
  '(("i" (1 :null 3)) ("n" (:null :null :null)) ("s" ("a" :null "ccc"))
    ("z" (:null :null :null))))

(defun null-column-table (&optional (names '("i" "n" "s" "z")))
  (table-from-rows
   (list (ht "i" 1 "n" :null "s" "a" "z" :null)
         (ht "i" :null "n" :null "s" :null "z" :null)
         (ht "i" 3 "n" :null "s" "ccc" "z" :null))
   :schema (make-arrow-schema
            (remove-if-not (lambda (f) (member (first f) names :test #'string=))
                           '(("i" :int32) ("n" :null) ("s" :utf8) ("z" :null))))))

(defun check-null-columns (tb label &optional (names '("i" "n" "s" "z")))
  (ok (equal (subseq '(:int32 :null :utf8 :null) 0 (length names)) (field-types tb))
      (format nil "~A: types" label))
  (dolist (name names)
    (ok (equal (second (assoc name *null-column-cells* :test #'string=))
               (cells-of tb name))
        (format nil "~A: column ~A" label name))))

(deftest ipc-null-column-from-pyarrow
  (dolist (name '("null-column.arrow" "null-column.arrows"))
    (check-null-columns (fixture-table name) name)))

(deftest ipc-null-column-writes-no-buffers
  (let ((tb (null-column-table)))
    (multiple-value-bind (nodes buffers chunks)
        (arrow-protocol::%append-buffers nil '() '() '() (table-column tb "n"))
      (ok (equal '((3 3)) nodes) "a field node with length 3, null count 3")
      (ok (and (null buffers) (null chunks)) "no buffers"))
    (multiple-value-bind (meta chunks)
        (arrow-protocol::%record-batch-parts
         (arrow-record-batch-columns (combine-batches tb)))
      (declare (ignore meta))
      ;; int32: validity + values; utf8: validity + offsets + data
      (ok (= 5 (length chunks)) "the batch has pyarrow's five buffers"))
    ;; pyarrow 26.0.1 reads both files back as
    ;; {'i': [1, None, 3], 'n': [None]*3, 's': ['a', None, 'ccc'], 'z': [None]*3}
    (dolist (format '(:file :stream))
      (check-null-columns (decode (encode-ipc tb :format format) :format :arrow)
                          (format nil "round trip ~(~A~)" format)))))

(deftest parquet-null-column
  (let ((names '("i" "n" "s")))
    (check-null-columns (decode (read-octets-file (fixture-path "null-column.parquet"))
                                :format :parquet)
                        "pyarrow parquet" names)
    ;; pyarrow 26.0.1 reads arrow-protocol's file as
    ;; {'i': [1, None, 3], 'n': [None]*3, 's': ['a', None, 'ccc']}
    (check-null-columns (decode (encode (null-column-table names) :format :parquet)
                                :format :parquet)
                        "parquet round trip" names)))

(deftest c-data-null-child
  ;; Null has no buffers in the C Data interface either; the struct's later
  ;; children must still line up
  (let* ((array (make-arrow-array '(:struct ("i" :int32) ("n" :null) ("s" :utf8))
                                  (list (ht "i" 1 "n" :null "s" "a") :null
                                        (ht "i" :null "n" :null "s" "b"))))
         (back (c-round-trip array)))
    (ok (cells= (list (ht "i" 1 "n" :null "s" "a") :null (ht "i" :null "n" :null "s" "b"))
                (values-of back)))
    (release-arrow back)))
