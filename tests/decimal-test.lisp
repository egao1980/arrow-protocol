(in-package #:arrow-protocol/tests)

;;; Decimals (issue #14): the Lisp value of a cell is the decimal's value (an
;;; exact rational), the same through IPC (file, stream), the C Data
;;; Interface and Parquet. Arrow stores two's complement little-endian
;;; unscaled integers; Parquet INT32 / INT64 or big-endian FLBA.

(defun dec-max (precision scale)
  (/ (1- (expt 10 precision)) (expt 10 scale)))

(defparameter *decimal-cases*
  `(((:decimal 1 0) (9 -9 :null 0))
    ((:decimal 10 0) (0 -1 :null 9999999999 -9999999999))
    ((:decimal 10 2) (5/4 -1/100 :null ,(dec-max 10 2) 12.34d0 3))
    ((:decimal 18 18) (,(dec-max 18 18) ,(- (dec-max 18 18)) :null 1/1000000000000000000))
    ((:decimal 38 0) (,(dec-max 38 0) ,(- (dec-max 38 0)) :null 0))
    ((:decimal 38 2) (,(dec-max 38 2) -7/100 :null 1))
    ((:decimal 38 18) (,(dec-max 38 18) ,(- (dec-max 38 18)) :null ,(/ 1 (expt 10 18))))
    ((:decimal 38 38) (,(dec-max 38 38) ,(- (dec-max 38 38)) :null ,(/ 1 (expt 10 38))))
    ((:decimal 40 3) (,(expt 10 30) -1/1000 :null ,(dec-max 40 3)))
    ((:decimal 76 10) (,(dec-max 76 10) ,(- (dec-max 76 10)) :null 0))
    ((:decimal 9 2 32) (,(dec-max 9 2) ,(- (dec-max 9 2)) :null 5/4))
    ((:decimal 18 4 64) (,(dec-max 18 4) ,(- (dec-max 18 4)) :null 1/10000))
    ((:decimal 10 2 256) (,(dec-max 10 2) -1/100 :null 0))))

(defun decimal-table (type values)
  (make-table (make-arrow-schema (list (make-arrow-field :name "d" :type type)))
              :columns (list (make-arrow-array type values))))

(defun column-values (table)
  (coerce (arrow-array-values (table-column table "d")) 'list))

(defun expected-decimals (values)
  (mapcar (lambda (v) (if (floatp v) (arrow-protocol::%float-rational v) v)) values))

(deftest float-rational-is-the-simplest
  ;; CL:RATIONALIZE on ABCL is the exact binary value (#10)
  (ok (= 617/50 (arrow-protocol::%float-rational 12.34d0)))
  (ok (= 617/50 (arrow-protocol::%float-rational 12.34f0)))
  (ok (= 1/10 (arrow-protocol::%float-rational 0.1d0)))
  (ok (= -1/400 (arrow-protocol::%float-rational -2.5d-3)))
  (ok (= 0 (arrow-protocol::%float-rational 0d0)))
  (ok (= (rational 1d30) (arrow-protocol::%float-rational 1d30)))
  (ok (= 1234 (decimal-unscaled 12.34f0 2)))
  (ok (eq :scale (decimal-failure-reason (lambda () (decimal-unscaled 0.1d0 0))))))

(deftest decimal-cells-are-values
  (ok (= 1234500 (decimal-unscaled 12345 2)) "an integer is the value, not the unscaled integer")
  (ok (= 1234 (decimal-unscaled 12.34d0 2)))
  (ok (= 125 (decimal-unscaled 5/4 2)))
  (ok (= -1 (decimal-unscaled -1/100 2)))
  (ok (= 123/100 (decimal-to-rational 123 2)))
  (ok (equal '(617/50 3 :null)
             (coerce (arrow-array-values (make-arrow-array '(:decimal 10 2) '(12.34d0 3 :null))) 'list)))
  (ok (equal '(:decimal 10 2) (normalize-arrow-type '(:decimal 10 2 128))) "default width dropped")
  (ok (equal '(:decimal 40 2) (normalize-arrow-type '(:decimal 40 2 256))))
  (ok (equal '(:decimal 9 2 32) (normalize-arrow-type '(:decimal 9 2 32))))
  (ok (= 4 (decimal-byte-width '(:decimal 9 2 32))))
  (ok (= 16 (decimal-byte-width '(:decimal 38 2))))
  (ok (= 32 (decimal-byte-width '(:decimal 39 2))))
  (ok (signals (normalize-arrow-type '(:decimal 10 2 32)) 'arrow-type-error) "10 digits > 32 bits"))

(defun decimal-failure-reason (thunk)
  (handler-case (progn (funcall thunk) nil)
    (decimal-not-representable (c) (decimal-not-representable-reason c))))

(deftest decimal-not-representable-signals
  (ok (eq :scale (decimal-failure-reason
                  (lambda () (make-arrow-array '(:decimal 10 2) '(1/1000)))))
      "digits past the scale are not rounded")
  (ok (eq :scale (decimal-failure-reason
                  (lambda () (make-arrow-array '(:decimal 10 2) '(1/3))))))
  (ok (eq :precision (decimal-failure-reason
                      (lambda () (make-arrow-array '(:decimal 3 0) '(1000))))))
  (ok (eq :precision (decimal-failure-reason
                      (lambda () (make-arrow-array '(:decimal 38 0) (list (expt 10 38)))))))
  (ok (eq :not-a-number (decimal-failure-reason
                         (lambda () (make-arrow-array '(:decimal 10 2) '("1.5"))))))
  (ok (typep (make-condition 'decimal-not-representable :value 1 :scale 0 :reason :scale)
             'arrow-type-error))
  (ok (search "decimal(10, 2)"
              (princ-to-string (make-condition 'decimal-not-representable
                                               :value 1/1000 :precision 10 :scale 2 :reason :scale)))))

(deftest decimal-restarts
  (flet ((with-restart (name values &rest args)
           (handler-bind ((decimal-not-representable
                            (lambda (c) (apply #'invoke-restart (find-restart name c) args))))
             (coerce (arrow-array-values (make-arrow-array '(:decimal 10 2) values)) 'list))))
    (ok (equal '(0 1/50 1/4) (with-restart 'round-to-scale '(1/1000 15/1000 2501/10000)))
        "round half to even at the scale")
    (ok (equal '(7) (with-restart 'use-value '(1/1000) 7)))
    (ok (null (handler-case
                  (handler-bind ((decimal-not-representable
                                   (lambda (c) (when (find-restart 'round-to-scale c)
                                                 (invoke-restart 'round-to-scale)))))
                    (make-arrow-array '(:decimal 3 0) '(1000)))
                (decimal-not-representable () nil)))
        "no ROUND-TO-SCALE for a precision overflow")))

(deftest decimal-ipc-round-trip
  (loop for (type values) in *decimal-cases* do
  (let ((table (decimal-table type values)))
    (dolist (fmt '(:file :stream))
      (let ((back (decode-ipc (encode-ipc table :format fmt))))
        (ok (equal (expected-decimals values) (column-values back)) (format nil "~S ~S" type fmt))
        (ok (equal (normalize-arrow-type type)
                   (arrow-field-type (first (arrow-schema-fields (arrow-table-schema back)))))
            (format nil "~S ~S type" type fmt)))))))

(deftest decimal-c-data-round-trip
  (loop for (type values) in *decimal-cases* do
  (let* ((array (make-arrow-array type values))
         (back (c-round-trip array))
         (slice (c-round-trip array :start 1 :length 2)))
    (ok (equal (expected-decimals values) (values-of back)) (format nil "~S" type))
    (ok (equal (subseq (expected-decimals values) 1 3) (values-of slice)) (format nil "~S slice" type))
    (ok (equal (normalize-arrow-type type) (arrow-array-type back)))
    (release-arrow back)
    (release-arrow slice))))

(deftest decimal-parquet-round-trip
  (loop for (type values) in *decimal-cases* do
  (let ((table (decimal-table type values)))
    (dolist (args '((:compression :uncompressed :dictionary nil)
                    (:compression :uncompressed :dictionary t)
                    (:compression :uncompressed :dictionary nil :store-schema nil)))
      (let ((back (decode (apply #'encode table :format :parquet args) :format :parquet)))
        (ok (equal (expected-decimals values) (column-values back))
            (format nil "~S ~S" type args)))))))

(defun octets-search (needle haystack)
  (search (coerce needle '(vector (unsigned-byte 8))) haystack))

(defparameter *golden-125-le*
  ;; 1.25 at scale 2 → unscaled 125, decimal128 little-endian
  #(#x7d 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0))

(defparameter *golden-minus-1-le*
  ;; -0.01 at scale 2 → unscaled -1: all ones
  #(#xff #xff #xff #xff #xff #xff #xff #xff #xff #xff #xff #xff #xff #xff #xff #xff))

(deftest decimal-golden-little-endian
  (let* ((table (decimal-table '(:decimal 10 2) '(5/4 -1/100 258/100)))
         (golden (concatenate 'vector *golden-125-le* *golden-minus-1-le*
                              #(2 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0))))
    (dolist (fmt '(:file :stream))
      (ok (octets-search golden (encode-ipc table :format fmt)) (format nil "IPC ~S body" fmt)))
    (cffi:with-foreign-object (a '(:struct stack-arrow-c:c-arrow-array))
      (stack-arrow-c:export-arrow-array (table-column table "d") a)
      (let* ((buffers (cffi:foreign-slot-value a '(:struct stack-arrow-c:c-arrow-array)
                                               'stack-arrow-c::buffers))
             (data (cffi:mem-aref buffers :pointer 1)))
        (ok (equalp golden (coerce (loop for k below 48 collect (cffi:mem-aref data :uint8 k)) (quote vector)))
            "C Data buffer"))
      (stack-arrow-c:release-c-struct a 'stack-arrow-c:c-arrow-array))))

(deftest decimal-parquet-big-endian
  ;; Parquet FIXED_LEN_BYTE_ARRAY decimals are big-endian (Parquet spec)
  (let ((octets (encode (decimal-table '(:decimal 20 2) '(5/4 -1/100))
                        :format :parquet :compression :uncompressed :dictionary nil)))
    (ok (octets-search (concatenate 'vector (make-array 15 :initial-element 0) #(#x7d)
                                    (make-array 16 :initial-element #xff))
                       octets))))

(deftest decimal-c-format-strings
  (ok (equal "d:9,2,32" (stack-arrow-c:type-to-format '(:decimal 9 2 32))))
  (ok (equal "d:10,2" (stack-arrow-c:type-to-format '(:decimal 10 2))))
  (ok (equal "d:10,2,256" (stack-arrow-c:type-to-format '(:decimal 10 2 256))))
  (ok (equal '(:decimal 10 2 256) (stack-arrow-c:format-to-type "d:10,2,256")))
  (ok (equal '(:decimal 40 3) (stack-arrow-c:format-to-type "d:40,3,256")))
  (ok (equal '(:decimal 18 4 64) (stack-arrow-c:format-to-type "d:18,4,64"))))

(defun pyarrow-decimal-schema ()
  (make-arrow-schema
   (list (make-arrow-field :name "d0" :type '(:decimal 10 0))
         (make-arrow-field :name "d2" :type '(:decimal 9 2))
         (make-arrow-field :name "d18" :type '(:decimal 38 18))
         (make-arrow-field :name "d38" :type '(:decimal 38 38))
         (make-arrow-field :name "d256" :type '(:decimal 40 3))
         (make-arrow-field :name "d32" :type '(:decimal 9 2 32))
         (make-arrow-field :name "d64" :type '(:decimal 18 4 64)))))

(deftest pyarrow-ipc-decimals
  (let ((want (expected-table "decimal-ipc.sexp" (pyarrow-decimal-schema))))
    (dolist (name '("decimal.arrow" "decimal.arrows"))
      (let ((back (decode (read-octets-file (fixture-path name)) :format :arrow)))
        (ok (table= want back) name)
        (ok (equal (mapcar #'arrow-field-type (arrow-schema-fields (pyarrow-decimal-schema)))
                   (mapcar #'arrow-field-type (arrow-schema-fields (arrow-table-schema back))))
            (format nil "~A types" name))))))

(deftest decimal-wire-values-past-the-precision
  "Read paths do not check the precision, only the storage width bounds
   values (DuckDB exports HUGEINT, up to 39 digits, as decimal(38, 0))."
  (let* ((big (1- (expt 2 127)))
         (values (list big (- big) :null 0))
         (array (let ((*check-decimal-precision* nil))
                  (make-arrow-array '(:decimal 38 0) values)))
         (table (make-table (make-arrow-schema '(("d" (:decimal 38 0)))) :columns (list array))))
    (ok (eq :precision (decimal-failure-reason (lambda () (make-arrow-array '(:decimal 38 0) (list big)))))
        "built from Lisp values: checked")
    (dolist (fmt '(:file :stream))
      (ok (equal values (column-values (decode-ipc (encode-ipc table :format fmt)))) (format nil "IPC ~S" fmt)))
    (ok (equal values (column-values (decode (encode table :format :parquet) :format :parquet))) "Parquet")
    (let ((back (c-round-trip array)))
      (ok (equal values (values-of back)) "C Data")
      (release-arrow back))
    (let* ((over (let ((*check-decimal-precision* nil))
                   (make-arrow-array '(:decimal 38 0) (list (expt 2 127)))))
           (over-table (make-table (make-arrow-schema '(("d" (:decimal 38 0)))) :columns (list over))))
      (ok (eq :width (decimal-failure-reason (lambda () (encode-ipc over-table)))) "IPC: past 128 bits")
      (ok (eq :width (decimal-failure-reason (lambda () (encode over-table :format :parquet)))) "Parquet: past 16 octets")
      (ok (eq :width (decimal-failure-reason (lambda () (c-round-trip over)))) "C Data: past 128 bits"))))
