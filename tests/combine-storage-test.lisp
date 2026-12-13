(in-package #:arrow-protocol/tests)

;;; COMBINE-BATCHES / TABLE-COLUMN :STORAGE (arrow-protocol#27).

(defparameter *combine-schema*
  (make-arrow-schema '(("i" :int32) ("f" :float64) ("b" :bool) ("s" :utf8)
                       ("y" :binary) ("d" (:decimal 10 2)))))

(defparameter *combine-columns*
  ;; batch 1: no nulls (no validity bitmap); lengths 3, 11, 5 are not
  ;; multiples of 8, so the bitmaps are merged at odd bit positions
  `(("i" (1 2 3) (4 :null 6 7 8 9 10 11 :null 13 14) (15 16 :null 18 19))
    ("f" (1d0 2d0 3d0) (4d0 5d0 :null 7d0 8d0 9d0 1d1 11d0 12d0 13d0 :null) (:null 1d0 2d0 3d0 4d0))
    ("b" (t nil t) (nil t t :null t nil nil t t nil t) (:null t nil t nil))
    ("s" ("a" "bb" "ccc") ("d" "e" :null "" "g" "h" "i" "j" :null "λ" "k") ("x" :null "yy" "" "z"))
    ("y" (#(1) #(2 3) #()) (#(4) :null #() #(5) #(6) #(7) #(8) #(9) #(10) :null #(11))
     (#(12) #(13) :null #() #(255)))
    ("d" (1/4 1/2 3/4) (1 :null 2 3 4 5 6 7 8 9 10) (:null 11 12 13 14))))

(defun combine-batch (k)
  "Batch K (0-2) of the sample table, Lisp storage."
  (make-record-batch *combine-schema*
                     (loop for f in (arrow-schema-fields *combine-schema*)
                           for (nil . batches) in *combine-columns*
                           collect (sample-array (arrow-field-type f) (nth k batches)))))

(defun combine-table (&optional (batches (list (combine-batch 0) (combine-batch 1) (combine-batch 2))))
  (make-table *combine-schema* :batches batches))

(defun combine-expected (name)
  (let ((type (arrow-field-type (find name (arrow-schema-fields *combine-schema*)
                                      :key #'arrow-field-name :test #'string=))))
    (values-of (sample-array type (apply #'append (rest (assoc name *combine-columns*
                                                               :test #'string=)))))))

(defun storage-of (array)
  "Kinds of ARRAY's buffers: :LISP for Lisp vectors."
  (remove-duplicates
   (loop for x in (list (arrow-array-data array) (arrow-array-validity array)
                        (arrow-array-offsets array))
         when x collect (if (stack-buffer:bufferp x) (stack-buffer:buffer-kind x) :lisp))))

(defun aligned-64-p (array)
  (let ((d (arrow-array-data array)))
    (zerop (mod (cffi:pointer-address (stack-buffer:buffer-pointer d)) 64))))

(defun check-combined (batch storage label)
  (loop for f in (arrow-schema-fields *combine-schema*)
        for col in (arrow-record-batch-columns batch)
        for name = (arrow-field-name f)
        do (ok (cells= (combine-expected name) (values-of col))
               (format nil "~A ~S ~A values" label storage name))
           (ok (= (count :null (combine-expected name)) (arrow-array-null-count col))
               (format nil "~A ~S ~A null count" label storage name))
           (ok (= 19 (arrow-array-length col)))
           (cond ((eq (arrow-array-kind col) :boxed)
                  (ok (simple-vector-p (arrow-array-data col)) "boxed stays Lisp"))
                 (t (ok (equal (list storage) (storage-of col))
                        (format nil "~A ~S ~A buffers" label storage name))
                    (ok (zerop (arrow-array-offset col)))
                    (when (eq storage :foreign)
                      (ok (aligned-64-p col) (format nil "~A ~A 64-byte aligned" label name)))))))

(deftest-parametrize combine-batches-storage
    ((storage) (:lisp) (:static) (:foreign))
  (let* ((table (combine-table))
         (batch (combine-batches table :storage storage)))
    (check-combined batch storage "lisp input")
    (release-arrow batch)
    (ok (eq (not (eq storage :lisp)) (arrow-released-p batch))
        "release-arrow frees owned buffers")
    (ok (cells= (combine-expected "i") (values-of (first (arrow-record-batch-columns (combine-batches table))))) "source intact")))

(deftest combine-batches-default-unchanged
  (let* ((table (combine-table (list (combine-batch 1))))
         (lisp (combine-batches table))
         (foreign (combine-batches table :storage :foreign)))
    (ok (eq lisp (first (arrow-table-batches table))) ":lisp one batch: the batch itself")
    (ok (not (eq foreign lisp)) ":foreign one batch: a fresh copy")
    (ok (eq :foreign (stack-buffer:buffer-kind (arrow-array-data (first (arrow-record-batch-columns foreign))))))
    (release-arrow foreign)
    (ok (not (arrow-released-p table)) "source not released")
    (ok (signals (combine-batches table :storage :heap) 'type-error))))

(deftest combine-batches-empty-table
  (dolist (storage (list :lisp
                         ;; ABCL: an empty :static buffer fails (buffer-protocol#9)
                         #-abcl :static
                         :foreign))
    (let ((batch (combine-batches (combine-table '()) :storage storage)))
      (ok (= 0 (arrow-record-batch-length batch)) (format nil "~S empty" storage))
      (ok (= 6 (length (arrow-record-batch-columns batch))))
      (release-arrow batch))))

(defun foreign-batch (k start)
  "Batch K imported over C Data with offset START (views of the export)."
  (let ((lisp (combine-batch k)))
    (make-record-batch *combine-schema*
                       (loop for col in (arrow-record-batch-columns lisp)
                             collect (c-round-trip col :start start)))))

(deftest-parametrize combine-batches-foreign-input
    ((storage) (:lisp) (:static) (:foreign))
  ;; Imported batches with a non-zero array offset (validity at odd bit
  ;; positions, utf8 offsets not starting at 0); the sample table is built
  ;; with one extra leading row per batch, then sliced off.
  (let* ((*combine-columns*
           (mapcar (lambda (entry)
                     (destructuring-bind (name &rest batches) entry
                       (cons name (mapcar (lambda (b) (cons (first b) b)) batches))))
                   *combine-columns*))
         (sources (loop for k below 3 collect (foreign-batch k 1)))
         (table (combine-table sources))
         (batch nil))
    ;; expected values: drop the extra leading row again
    (let ((*combine-columns*
            (mapcar (lambda (entry) (cons (first entry) (mapcar #'rest (rest entry))))
                    *combine-columns*)))
      (ok (every (lambda (b) (= 1 (arrow-array-offset (first (arrow-record-batch-columns b)))))
                 sources)
          "inputs are offset views")
      (setf batch (combine-batches table :storage storage))
      (release-arrow sources)
      (ok (arrow-released-p table))
      (check-combined batch storage "foreign input")
      (ok (cells= (combine-expected "s") (values-of (table-column (make-table *combine-schema* :batches (list batch)) "s")))
          "result independent of the released sources")
      (release-arrow batch))))

(deftest table-column-storage
  (let ((table (combine-table)))
    (dolist (storage '(:lisp :static :foreign))
      (dolist (name '("f" "s" "b"))
        (let ((kept nil))
          (with-arrow-storage (col (table-column table name :storage storage))
            (setf kept col)
            (ok (cells= (combine-expected name) (values-of col))
                (format nil "table-column ~A ~S" name storage))
            (ok (equal (list storage) (storage-of col))))
          (ok (eq (not (eq storage :lisp)) (arrow-released-p kept))
              (format nil "with-arrow-storage released ~A ~S" name storage)))))
    (ok (cells= (combine-expected "d") (values-of (table-column table "d" :storage :foreign)))
        "boxed column: Lisp values")
    (ok (signals (table-column table "nope" :storage :foreign) 'arrow-schema-error))))

(deftest copy-arrow-array-static
  (let* ((a (sample-array :utf8 '("a" :null "ccc")))
         (s (copy-arrow-array a :storage :static)))
    (ok (equal '(:static) (storage-of s)))
    (ok (equal (values-of a) (values-of s)))
    (ok (signals (copy-arrow-array (sample-array '(:decimal 10 2) '(1)) :storage :static)
                 'arrow-type-error))
    (release-arrow s)
    (ok (arrow-released-p s))))

(defun buffers-aligned-64-p (array)
  "Every buffer of ARRAY starts on a 64-byte boundary."
  (loop for x in (list (arrow-array-data array) (arrow-array-validity array)
                       (arrow-array-offsets array))
        always (or (null x)
                   (zerop (mod (cffi:pointer-address (stack-buffer:buffer-pointer x)) 64)))))

(deftest static-storage-aligned-64
  ;; arrow-protocol#29
  (if (not (stack-buffer:static-alignment-supported-p 64))
      (skip "static 64-byte alignment not supported on this Lisp")
      (progn
        (let ((batch (combine-batches (combine-table) :storage :static)))
          (loop for f in (arrow-schema-fields *combine-schema*)
                for col in (arrow-record-batch-columns batch)
                unless (eq (arrow-array-kind col) :boxed)
                  do (ok (buffers-aligned-64-p col)
                         (format nil "combine-batches :static ~A 64-byte aligned"
                                 (arrow-field-name f))))
          (release-arrow batch))
        (dolist (spec '((:utf8 ("a" :null "ccc")) (:float64 (1d0 :null 3d0)) (:bool (t nil :null))))
          (let ((s (copy-arrow-array (sample-array (first spec) (second spec)) :storage :static)))
            (ok (equal '(:static) (storage-of s)))
            (ok (buffers-aligned-64-p s)
                (format nil "copy-arrow-array :static ~S 64-byte aligned" (first spec)))
            (release-arrow s))))))
