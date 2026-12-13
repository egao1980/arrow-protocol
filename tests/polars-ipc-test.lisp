(in-package #:arrow-protocol/tests)

;;; IPC files written by polars (#31): the leading Schema message has no
;;; continuation marker or length; readers take the schema and the blocks
;;; from the footer. Fixtures: polars 2.2.0, gen-polars.py; expected cells:
;;; pyarrow 26.0.1's reading of the same bytes (polars-ipc.sexp).

(defparameter *polars-types* '(:utf8 :int64 :float64 :bool :utf8 :utf8 :date32))

(defun polars-expected (name)
  (with-open-file (in (fixture-path "polars-ipc.sexp"))
    (let ((*read-eval* nil))
      (loop for form = (read in nil in)
            until (eq form in)
            when (string= name (first form))
              return (cddr form)))))

(deftest-parametrize polars-ipc-reads-as-pyarrow
    ((name batches)
     ("polars.arrow" 1)
     ("polars-oldest.arrow" 1)
     ("polars-batches.arrow" 2)
     ("polars.arrows" 1))
  (let ((tb (fixture-table name))
        (expected (polars-expected name)))
    (ok (= 7 (length expected)) (format nil "~A: pyarrow columns" name))
    (ok (equal *polars-types* (field-types tb)) (format nil "~A: types" name))
    (ok (= batches (length (arrow-table-batches tb))) (format nil "~A: batches" name))
    (loop for (column cells) in expected
          do (ok (equal cells (cells-of tb column))
                 (format nil "~A: column ~A agrees with pyarrow" name column)))))

(deftest-parametrize polars-ipc-compressed-signals
    ((name) ("polars-zstd.arrow") ("polars-lz4.arrow"))
  (ok (signals (fixture-table name) 'arrow-unsupported-type)
      (format nil "~A: compressed body is refused, schema is found" name)))

(deftest ipc-file-bad-footer-signals
  (let ((octets (read-octets-file (fixture-path "polars.arrow"))))
    (setf (aref octets (- (length octets) 7)) #x40)
    (ok (signals (decode octets :format :arrow) 'arrow-decode-error)
        "footer length past the start of the file")))
