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
  (loop for (type size patterns) in (butlast *float-patterns*)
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
