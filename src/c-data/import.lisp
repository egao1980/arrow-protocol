(in-package #:arrow-protocol/c-data)

;;; Import: C Data ArrowArray → arrow-arrays, zero-copy for fixed-width,
;;; bool, utf8 and binary columns.
;;;
;;; The producer's struct is moved into Lisp-owned memory first (so its
;;; memory may go), then every buffer becomes a read-only :FOREIGN
;;; buffer-protocol view sharing one owner (the ANCHOR). The owner calls the
;;; producer's release exactly once, when the last view is released
;;; (RELEASE-ARROW, WITH-IMPORTED-ARROW), or from the finalizer backstop
;;; with a STACK-BUFFER:BUFFER-LEAKED warning.
;;;
;;; Copied instead (arrow-protocol keeps them as boxed Lisp values, or has
;;; no such layout): null, float16, decimal, fixed-size binary, list,
;;; struct, map, dictionary-encoded columns (decoded to their value type),
;;; string / binary views (vu / vz → utf8 / binary). Large utf8 / binary
;;; (U / Z) share their data buffer and copy only the offsets to int32.

(defvar *import-lock* (bt2:make-lock :name "arrow c-data import"))
(defvar *import-release-count* 0)

(defun import-release-count ()
  "How many producer release callbacks imports have called so far."
  *import-release-count*)

(defun %anchor (moved struct description)
  (buf:wrap-foreign moved (%struct-size struct)
                    :description description :read-only t
                    :release (lambda ()
                               (%call-release moved struct)
                               (cffi:foreign-free moved)
                               (bt2:with-lock-held (*import-lock*)
                                 (incf *import-release-count*)))))

(defvar *views*)

(defun %view (anchor pointer count element-type)
  (let ((b (buf:wrap-foreign pointer count :element-type element-type :owner anchor :read-only t)))
    (push b *views*)
    b))

(defmacro %with-views ((anchor moved struct description) &body body)
  "Run BODY with ANCHOR owning MOVED; drop the anchor's own reference after.
   On a non-local exit the views BODY made are released too."
  (let ((ok (gensym "OK")))
    `(let ((,anchor (%anchor ,moved ',struct ,description))
           (*views* '())
           (,ok nil))
       (unwind-protect (multiple-value-prog1 (progn ,@body) (setf ,ok t))
         (unless ,ok
           (dolist (v *views*) (unless (buf:buffer-released-p v) (buf:release v))))
         (buf:release ,anchor)))))

(defun %bit-p (pointer i)
  (logbitp (logand i 7) (cffi:mem-aref pointer :uint8 (ash i -3))))

(defun %count-nulls (validity start n)
  (loop for i from start below (+ start n) count (not (%bit-p validity i))))

(defun %signed (u bits)
  (if (logbitp (1- bits) u) (- u (ash 1 bits)) u))

(defun %le-integer (pointer octets)
  (let ((u 0))
    (dotimes (k octets (%signed u (* 8 octets)))
      (setf u (logior u (ash (cffi:mem-aref pointer :uint8 k) (* 8 k)))))))

(defun %half-to-single (h)
  (let ((sign (if (logbitp 15 h) -1 1))
        (e (ldb (byte 5 10) h))
        (m (ldb (byte 10 0) h)))
    (cond ((= e 31) (if (zerop m)
                        (if (= sign 1)
                            #+sbcl sb-ext:single-float-positive-infinity
                            #-sbcl (/ 1f0 0f0)
                            #+sbcl sb-ext:single-float-negative-infinity
                            #-sbcl (/ -1f0 0f0))
                        (error 'arrow:arrow-unsupported-type :feature :float16
                                                             :message "float16 NaN has no Lisp value")))
          ((zerop e) (* sign (scale-float (float m 1f0) -24)))
          (t (* sign (scale-float (float (+ 1024 m) 1f0) (- e 25)))))))

(defun %int-at (pointer element-type j)
  (ecase element-type
    (:i8 (cffi:mem-aref pointer :int8 j)) (:u8 (cffi:mem-aref pointer :uint8 j))
    (:i16 (cffi:mem-aref pointer :int16 j)) (:u16 (cffi:mem-aref pointer :uint16 j))
    (:i32 (cffi:mem-aref pointer :int32 j)) (:u32 (cffi:mem-aref pointer :uint32 j))
    (:i64 (cffi:mem-aref pointer :int64 j)) (:u64 (cffi:mem-aref pointer :uint64 j))))

(defun %children (pointer)
  (let ((n (%slot pointer c-arrow-array n-children))
        (children (%slot pointer c-arrow-array children)))
    (loop for i below n collect (cffi:mem-aref children :pointer i))))

(defun %import-node (pointer cf anchor &optional length (extra-offset 0))
  "The arrow-array for the C array at POINTER described by C-FIELD CF. With
   LENGTH / EXTRA-OFFSET, the struct child seen through its parent's slice."
  (let* ((own-n (%slot pointer c-arrow-array length))
         (n (or length own-n))
         (off (+ (%slot pointer c-arrow-array offset) extra-offset))
         (layout (c-field-layout cf))
         (type (c-field-type cf))
         (buffers (%slot pointer c-arrow-array buffers)))
    (when (eq layout :unsupported)
      (error (c-field-arg cf)))
    (when (zerop n)
      (return-from %import-node (arrow:make-arrow-array type #())))
    (flet ((ptr (i) (cffi:mem-aref buffers :pointer i)))
      (let* ((vp (if (eq layout :null) (cffi:null-pointer) (ptr 0)))
             (given (%slot pointer c-arrow-array null-count))
             (nulls (cond ((cffi:null-pointer-p vp) 0)
                          ((and (= n own-n) (zerop extra-offset) (>= given 0)) given)
                          (t (%count-nulls vp off n))))
             (validity (when (and (plusp nulls)
                                  (member layout '(:fixed :bool :varlen :large-varlen))
                                  (null (c-field-dictionary cf)))
                         (%view anchor vp (ceiling (+ off n) 8) :u8))))
        (flet ((valid-p (i) (or (zerop nulls) (%bit-p vp (+ off i))))
               (boxed (fn)
                 (let ((values (make-array n)))
                   (dotimes (i n)
                     (setf (svref values i) (if (or (zerop nulls) (%bit-p vp (+ off i)))
                                                (funcall fn (+ off i))
                                                :null)))
                   (arrow:make-arrow-array type values))))
          (when (c-field-dictionary cf)
            (return-from %import-node
              (let ((dict (%import-node (%slot pointer c-arrow-array dictionary)
                                        (c-field-dictionary cf) anchor))
                    (et (c-field-arg cf)))
                (unwind-protect
                     (boxed (lambda (j)
                              (arrow:array-ref dict (%int-at (ptr 1) et j))))
                  (arrow:release-arrow dict)))))
          (ecase layout
            (:fixed
             (arrow:make-typed-arrow-array type (%view anchor (ptr 1) (+ off n) (c-field-arg cf))
                                           :validity validity :null-count nulls :length n :offset off))
            (:bool
             (arrow:make-typed-arrow-array type (%view anchor (ptr 1) (ceiling (+ off n) 8) :u8)
                                           :validity validity :null-count nulls :length n :offset off))
            (:varlen
             (let ((end (cffi:mem-aref (ptr 1) :int32 (+ off n))))
               (arrow:make-typed-arrow-array type (%view anchor (ptr 2) end :u8)
                                             :offsets (%view anchor (ptr 1) (+ off n 1) :i32)
                                             :validity validity :null-count nulls :length n :offset off)))
            (:large-varlen
             (let ((offsets (make-array (+ off n 1) :element-type '(signed-byte 32))))
               (dotimes (i (+ off n 1))
                 (let ((o (cffi:mem-aref (ptr 1) :int64 i)))
                   (unless (typep o '(signed-byte 32))
                     (error 'arrow:arrow-unsupported-type
                            :feature :large-utf8 :message "large utf8 / binary over 2 GiB"))
                   (setf (aref offsets i) o)))
               (arrow:make-typed-arrow-array type (%view anchor (ptr 2) (aref offsets (+ off n)) :u8)
                                             :offsets offsets :validity validity :null-count nulls
                                             :length n :offset off)))
            (:view
             (let ((utf8 (eq type :utf8)))
               (boxed (lambda (j)
                        (let* ((v (cffi:inc-pointer (ptr 1) (* 16 j)))
                               (len (cffi:mem-ref v :int32))
                               (src (if (<= len 12)
                                        (cffi:inc-pointer v 4)
                                        (cffi:inc-pointer (ptr (+ 2 (cffi:mem-ref v :int32 8)))
                                                          (cffi:mem-ref v :int32 12)))))
                          (if utf8
                              (cffi:foreign-string-to-lisp src :count len :encoding :utf-8)
                              (buf:foreign-to-vector src len)))))))
            (:null (arrow:make-arrow-array type (make-array n :initial-element :null)))
            (:float16
             (boxed (lambda (j) (%half-to-single (cffi:mem-aref (ptr 1) :uint16 j)))))
            (:decimal
             (let ((w (c-field-arg cf)) (scale (third type)))
               (let ((arrow::*check-decimal-precision* nil))
                 (boxed (lambda (j) (arrow:decimal-to-rational
                                     (%le-integer (cffi:inc-pointer (ptr 1) (* w j)) w) scale))))))
            (:fixed-binary
             (let ((w (c-field-arg cf)))
               (boxed (lambda (j) (buf:foreign-to-vector (cffi:inc-pointer (ptr 1) (* w j)) w)))))
            ((:list :large-list :fixed-list)
             (let ((child (%import-node (first (%children pointer)) (first (c-field-children cf)) anchor))
                   (size (c-field-arg cf)))
               (unwind-protect
                    (boxed (lambda (j)
                             (multiple-value-bind (a z)
                                 (ecase layout
                                   (:list (values (cffi:mem-aref (ptr 1) :int32 j)
                                                  (cffi:mem-aref (ptr 1) :int32 (1+ j))))
                                   (:large-list (values (cffi:mem-aref (ptr 1) :int64 j)
                                                        (cffi:mem-aref (ptr 1) :int64 (1+ j))))
                                   (:fixed-list (values (* j size) (* (1+ j) size))))
                               (let ((v (make-array (- z a))))
                                 (loop for k from a below z for i from 0
                                       do (setf (svref v i) (arrow:array-ref child k)))
                                 v))))
                 (arrow:release-arrow child))))
            (:struct
             (let ((children (loop for p in (%children pointer)
                                   for ccf in (c-field-children cf)
                                   collect (%import-node p ccf anchor n off))))
               (unwind-protect
                    (let ((values (make-array n)))
                      (dotimes (i n (arrow:make-arrow-array type values))
                        (setf (svref values i)
                              (if (valid-p i)
                                  (let ((ht (make-hash-table :test #'equal)))
                                    (loop for ch in children for ccf in (c-field-children cf)
                                          do (setf (gethash (c-field-name ccf) ht) (arrow:array-ref ch i)))
                                    ht)
                                  :null))))
                 (arrow:release-arrow children))))
            (:map
             (let* ((ecf (first (c-field-children cf)))
                    (entries (%import-node (first (%children pointer)) ecf anchor)))
               (unwind-protect
                    (boxed (lambda (j)
                             (let ((ht (make-hash-table :test #'equal)))
                               (loop for k from (cffi:mem-aref (ptr 1) :int32 j)
                                       below (cffi:mem-aref (ptr 1) :int32 (1+ j))
                                     for e = (arrow:array-ref entries k)
                                     do (setf (gethash (gethash "key" e) ht) (gethash "value" e)))
                               ht)))
                 (arrow:release-arrow entries))))))))))

;;; Public import

(defun import-arrow-array (array schema)
  "Import the C Data ArrowArray at pointer ARRAY (moved: its release becomes
   NULL) as an arrow-array. SCHEMA describes it: an ArrowSchema pointer (not
   released), an arrow-field or a type spec. Fixed-width, bool, utf8 and
   binary arrays share the producer's buffers; release them with
   RELEASE-ARROW or WITH-IMPORTED-ARROW."
  (let ((cf (%as-c-field schema))
        (moved (%move array 'c-arrow-array)))
    (%with-views (anchor moved c-arrow-array "imported Arrow array")
      (%import-node moved cf anchor))))

(defun %struct-c-field (schema)
  (let ((cf (%as-c-field schema)))
    (unless (eq (c-field-layout cf) :struct)
      (error 'arrow-c-data-error :message (format nil "a record batch needs a struct schema, not ~S"
                                                  (c-field-type cf))))
    cf))

(defun import-arrow-columns (array schema &key select)
  "The columns of the C Data struct ArrowArray at ARRAY (moved), a record
   batch, as a list of arrow-arrays sharing one owner. SELECT, a list of
   generalized booleans per column, skips columns (NIL in the result): their
   buffers are never viewed and are freed with the rest."
  (let* ((cf (%struct-c-field schema))
         (moved (%move array 'c-arrow-array)))
    (%with-views (anchor moved c-arrow-array "imported Arrow record batch")
      (let ((n (%slot moved c-arrow-array length))
            (off (%slot moved c-arrow-array offset)))
        (loop for p in (%children moved)
              for ccf in (c-field-children cf)
              for i from 0
              collect (when (or (null select) (nth i select))
                        (%import-node p ccf anchor n off)))))))

(defun %schema-of (cf schema)
  (if (arrow:arrow-schema-p schema)
      schema
      (arrow:make-arrow-schema (mapcar #'%c-field-arrow-field (c-field-children cf))
                               :metadata (c-field-metadata cf))))

(defun import-record-batch (array schema)
  "The C Data struct ArrowArray at ARRAY (moved) as an arrow-record-batch.
   SCHEMA: an ArrowSchema pointer (not released) or an arrow-schema."
  (let ((cf (%struct-c-field schema)))
    (arrow:make-record-batch (%schema-of cf schema) (import-arrow-columns array cf))))

(defun import-arrow-field (schema &key (release t))
  "The arrow-field of the C Data ArrowSchema at pointer SCHEMA. RELEASE (the
   default) calls its release after."
  (multiple-value-prog1 (%c-field-arrow-field (%schema-c-field schema))
    (when release (%call-release schema 'c-arrow-schema))))

(defun import-arrow-schema (schema &key (release t))
  "The arrow-schema of the C Data struct ArrowSchema at pointer SCHEMA (a
   record batch schema). RELEASE (the default) calls its release after."
  (multiple-value-prog1 (%schema-of (%struct-c-field schema) nil)
    (when release (%call-release schema 'c-arrow-schema))))

(defmacro with-imported-arrow ((var form) &body body)
  "Bind VAR to the imported array, batch or table FORM returns and release
   it (ARROW:RELEASE-ARROW) when BODY exits: the producer's release runs
   then, unless BODY retained views of its own."
  `(arrow:with-arrow-storage (,var ,form) ,@body))

;;; Streams

(defun %stream-check (stream code what)
  (unless (zerop code)
    (let ((fn (%stream-fn stream 'get-last-error)))
      (error 'arrow-c-data-error
             :code code
             :message (format nil "~A failed~@[: ~A~]" what
                              (unless (cffi:null-pointer-p fn)
                                (%c-string (cffi:foreign-funcall-pointer fn () :pointer stream
                                                                         :pointer))))))))

(defun map-arrow-stream (function stream &key (release-batches t))
  "Call FUNCTION with each record batch of the C ArrowArrayStream at pointer
   STREAM (moved, released at the end). RELEASE-BATCHES (the default)
   releases each batch when FUNCTION returns; NIL hands them over. Returns
   the stream's arrow-schema."
  (let ((moved (%move stream 'c-arrow-array-stream)))
    (unwind-protect
         (let* ((cf (cffi:with-foreign-object (s '(:struct c-arrow-schema))
                      (%stream-check moved (cffi:foreign-funcall-pointer
                                            (%stream-fn moved 'get-schema) ()
                                            :pointer moved :pointer s :int)
                                     "get_schema")
                      (unwind-protect (%struct-c-field s)
                        (%call-release s 'c-arrow-schema))))
                (schema (%schema-of cf nil)))
           (loop
             (cffi:with-foreign-object (a '(:struct c-arrow-array))
               (%stream-check moved (cffi:foreign-funcall-pointer
                                     (%stream-fn moved 'get-next) ()
                                     :pointer moved :pointer a :int)
                              "get_next")
               (when (%released-p a 'c-arrow-array)
                 (return schema))
               (let ((batch (arrow:make-record-batch schema (import-arrow-columns a cf))))
                 (if release-batches
                     (arrow:with-arrow-storage (b batch) (funcall function b))
                     (funcall function batch))))))
      (%call-release moved 'c-arrow-array-stream)
      (cffi:foreign-free moved))))

(defmacro do-arrow-stream ((batch stream) &body body)
  "Run BODY with BATCH bound to each record batch of the C ArrowArrayStream
   at STREAM, releasing each batch after BODY."
  `(map-arrow-stream (lambda (,batch) ,@body) ,stream))

(defun import-arrow-stream (stream)
  "Every record batch of the C ArrowArrayStream at STREAM as an arrow-table
   (zero-copy batches: release it with RELEASE-ARROW / WITH-IMPORTED-ARROW)."
  (let ((batches '()))
    (let ((schema (map-arrow-stream (lambda (b) (push b batches)) stream :release-batches nil)))
      (arrow:make-table schema :batches (nreverse batches)))))
