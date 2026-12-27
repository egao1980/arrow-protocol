(in-package #:arrow-protocol/tests)

;;; Every bit of a float survives: infinities, both zeros, subnormals and NaNs with
;;; their payload. Compared as bits, because NaNs are not equal to themselves.

(defparameter *float-patterns*
  '((:float64 64 (#x7ff0000000000000 #xfff0000000000000 #x7ff8000000000000 #xfff8000000000123
                  #x8000000000000000 0 1 #x3ff8000000000000 #x7fefffffffffffff))
    (:float32 32 (#x7f800000 #xff800000 #x7fc00000 #xffc00123 #x80000000 0 1 #x3fc00000 #x7f7fffff))
    (:float16 16 (#x7c00 #xfc00 #x7e00 #xfe03 #x8000 0 1 #x3e00 #x7bff))))

(defun column-bits (table size)
  (loop for v in (cells-of table "x")
        collect (if (eq v :null) v (binary-protocol:float-bits v size))))

(defun float-table (type size patterns)
  (make-table (make-arrow-schema `(("x" ,type)))
              :columns (list (make-arrow-array
                              type
                              (append (loop for bits in patterns
                                            collect (binary-protocol:bits-float bits size))
                                      '(:null))))))

(deftest float-bits-through-ipc
  (loop for (type size patterns) in *float-patterns*
        for want = (append patterns '(:null))
        for table = (float-table type size patterns)
        do (dolist (bulk '(nil t))
             (let* ((arrow-protocol::*bulk-copy* (and bulk arrow-protocol::*bulk-copy*))
                    (back (decode-ipc (encode-ipc table))))
               (ok (equal want (column-bits back size))
                   (format nil "~(~A~), ~:[per element~;bulk~]" type bulk))))))

(deftest float-bits-through-parquet
  (loop for (type size patterns) in *float-patterns*
        for want = (append patterns '(:null))
        for table = (float-table type size patterns)
        do (dolist (options '((:dictionary nil) (:dictionary t) (:encoding :byte-stream-split)))
             (flet ((octets ()
                      (apply #'encode table :format :parquet :compression :uncompressed options)))
               (let ((octets (octets)))
                 (dolist (bulk '(nil t))
                   (let ((arrow-protocol::*bulk-copy* (and bulk arrow-protocol::*bulk-copy*))
                         (label (format nil "~(~A ~S~), ~:[per element~;bulk~]" type options bulk)))
                     (ok (equalp octets (octets)) (format nil "~A: same octets" label))
                     (ok (equal want (column-bits (decode octets :format :parquet) size))
                         (format nil "~A: same bits back" label)))))))))

(deftest float16-overflow-is-infinity
  (let ((table (make-table (make-arrow-schema '(("x" :float16)))
                           :columns (list (make-arrow-array
                                           :float16 '(65519f0 65520f0 -1f6 1d300))))))
    (ok (equal '(#x7bff #x7c00 #xfc00 #x7c00)
               (column-bits (decode-ipc (encode-ipc table)) 16)))))

(deftest parquet-float16-from-pyarrow
  ;; #20: FIXED_LEN_BYTE_ARRAY(2) with the FLOAT16 logical type, no ARROW:schema
  (let ((table (decode (read-octets-file (fixture-path "float16.parquet")) :format :parquet))
        (want (append (third (assoc :float16 *float-patterns*)) '(:null))))
    (ok (equal '(:float16 :float16 :float16 :float16 (:list :float16)) (field-types table)))
    (dolist (name '("dict" "plain" "split" "delta"))
      (ok (equal want (loop for v in (cells-of table name)
                            collect (if (eq v :null) v (binary-protocol:float-bits v 16))))
          name))
    (ok (equalp '((1.5f0 -2f0) () (0.5f0))
                (mapcar (lambda (cell) (coerce cell 'list)) (subseq (cells-of table "list") 0 3))))))

(deftest parquet-float16-fields
  (dolist (store-schema '(t nil))
    (let* ((table (make-table (make-arrow-schema '(("x" :float16) ("l" (:list :float16))))
                              :columns (list (make-arrow-array :float16 '(1.5f0 :null 1d300))
                                             (make-arrow-array '(:list :float16) '((0.5f0 :null) :null ())))))
           (octets (encode table :format :parquet :compression :uncompressed :store-schema store-schema))
           (back (decode octets :format :parquet)))
      (ok (equal '(:float16 (:list :float16)) (field-types back))
          (format nil "types, ~:[no ~;~]ARROW:schema" store-schema))
      (ok (equal '(#x3e00 :null #x7c00) (column-bits back 16)))
      (ok (equalp '(0.5f0 :null) (coerce (first (cells-of back "l")) 'list))))))

(deftest parquet-fixed-width-encodings
  ;; a decimal of 19 digits or more is a FIXED_LEN_BYTE_ARRAY as well
  (dolist (type '((:decimal 20 2) :float16))
    (dolist (encoding '(:plain :byte-stream-split :delta-byte-array))
      (let* ((values '(3/2 :null -2 0))
             (table (make-table (make-arrow-schema `(("x" ,type)))
                                :columns (list (make-arrow-array type values))))
             (back (decode (encode table :format :parquet :compression :uncompressed :encoding encoding)
                           :format :parquet)))
        (ok (every (lambda (a b) (or (eq a b) (= a b))) values (cells-of back "x"))
            (format nil "~S ~S" type encoding))))))

(deftest parquet-footer-names-the-value-encoding
  (let* ((table (float-table :float32 32 '(#x3fc00000)))
         (octets (encode table :format :parquet :compression :uncompressed :encoding :byte-stream-split))
         (group (first (getf (arrow-protocol::%read-parquet-file-metadata octets) :row-groups)))
         (meta (getf (first (getf group :columns)) :meta)))
    (ok (member :byte-stream-split (getf meta :encodings)))))
