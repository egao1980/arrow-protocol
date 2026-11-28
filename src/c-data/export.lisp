(in-package #:arrow-protocol/c-data)

;;; Export: arrow-arrays / batches / tables / schemas → C Data structs a
;;; consumer (DuckDB, pyarrow, nanoarrow ...) takes over.
;;;
;;; Buffers already in :STATIC or :FOREIGN memory (imported arrays,
;;; COPY-ARROW-ARRAY :STORAGE :FOREIGN, buffers built by hand) are exported
;;; zero-copy: the export holds a slice (one reference) until the consumer
;;; releases it. Lisp vectors can move with the GC, so each is copied once
;;; into 64-byte-aligned foreign memory. Boxed columns (nested, decimal,
;;; fixed-size binary, float16) are encoded into fresh buffers.
;;;
;;; Each exported struct's private_data is an id in a handle table. Its
;;; release callback (which the consumer may call from any thread) removes
;;; the handle, releases the children it still owns, drops the buffer
;;; references and frees the memory: a lock, frees, no Lisp allocation of
;;; note, no signalling.

(defstruct (export-handle (:constructor %make-export-handle))
  (blocks '())        ; foreign blocks to free
  (buffers '())       ; buffer-protocol references to release
  (children '())      ; child structs (inside BLOCKS) released with this one
  (dictionary nil)
  stream)             ; stream state

(defvar *export-lock* (bt2:make-lock :name "arrow c-data export"))
(defvar *exports* (make-hash-table))
(defvar *export-id* 0)
(defvar *export-release-count* 0)

(defun export-live-count ()
  "Exported structs (arrays, schemas, streams, children included) not yet released."
  (bt2:with-lock-held (*export-lock*) (hash-table-count *exports*)))

(defun export-release-count ()
  "How many times consumers called the release callback of an exported struct."
  *export-release-count*)

(defun %register (handle)
  (bt2:with-lock-held (*export-lock*)
    (let ((id (incf *export-id*)))
      (setf (gethash id *exports*) handle)
      (cffi:make-pointer id))))

(defun %take-handle (private-data countp)
  (let ((id (cffi:pointer-address private-data)))
    (bt2:with-lock-held (*export-lock*)
      (when countp (incf *export-release-count*))
      (let ((h (gethash id *exports*)))
        (remhash id *exports*)
        h))))

(defun %free-handle (h struct)
  (dolist (c (export-handle-children h)) (%release-struct c struct nil))
  (when (export-handle-dictionary h) (%release-struct (export-handle-dictionary h) struct nil))
  (dolist (b (export-handle-buffers h))
    (unless (buf:buffer-released-p b) (buf:release b)))
  (dolist (p (export-handle-blocks h)) (cffi:foreign-free p)))

(defun %release-struct (pointer struct countp)
  "Release our exported STRUCT at POINTER: its handle, children and memory."
  (let ((place (list :struct struct)))
    (unless (%released-p pointer struct)
      (let ((h (%take-handle (cffi:foreign-slot-value pointer place 'private-data) countp)))
        (setf (cffi:foreign-slot-value pointer place 'release) (cffi:null-pointer))
        (when h (%free-handle h struct))))))

(cffi:defcallback %release-array :void ((pointer :pointer))
  (%release-struct pointer 'c-arrow-array t))

(cffi:defcallback %release-schema :void ((pointer :pointer))
  (%release-struct pointer 'c-arrow-schema t))

;;; Memory helpers

(defun %block (h octets)
  (let ((p (cffi:foreign-alloc :uint8 :count (max octets 1))))
    (push p (export-handle-blocks h))
    p))

(defun %hold (h buffer)
  "Keep BUFFER (a fresh reference) alive until H is released; its pointer."
  (push buffer (export-handle-buffers h))
  (buf:buffer-pointer buffer))

(defun %storage-ptr (h storage element-type)
  "A C pointer to STORAGE's element 0: zero-copy for a buffer (a new slice
   held by H), else one copy of the Lisp vector into aligned foreign memory."
  (if (buf:bufferp storage)
      (%hold h (buf:buffer-slice storage 0))
      (%hold h (arrow::%region-foreign storage element-type 0 (length storage)))))

(defun %octets-ptr (h octets)
  (%hold h (arrow::%region-foreign octets :u8 0 (length octets))))

(defun %children-block (h n)
  "(values child-structs-pointer children-pointer-array) for N child ArrowArrays."
  (let* ((size (%struct-size 'c-arrow-array))
         (structs (%block h (* n size)))
         (ptrs (%block h (* n 8))))
    (dotimes (i n)
      (setf (cffi:mem-aref ptrs :pointer i) (cffi:inc-pointer structs (* i size))))
    (values structs ptrs)))

(defun %fill-array (out h &key length null-count offset buffers children)
  "Fill the ArrowArray at OUT; BUFFERS a list of pointers (NIL → NULL),
   CHILDREN a list of (array c-field start length) exported into fresh structs."
  (let ((bufs (%block h (* 8 (max 1 (length buffers))))))
    (loop for b in buffers for i from 0
          do (setf (cffi:mem-aref bufs :pointer i) (or b (cffi:null-pointer))))
    (multiple-value-bind (structs ptrs) (%children-block h (length children))
      (declare (ignore structs))
      (loop for (array cf start len) in children for i from 0
            for child = (cffi:mem-aref ptrs :pointer i)
            do (%export-node array cf child start len)
               (push child (export-handle-children h)))
      (setf (%slot out c-arrow-array length) length
            (%slot out c-arrow-array null-count) null-count
            (%slot out c-arrow-array offset) offset
            (%slot out c-arrow-array n-buffers) (length buffers)
            (%slot out c-arrow-array n-children) (length children)
            (%slot out c-arrow-array buffers) bufs
            (%slot out c-arrow-array children) ptrs
            (%slot out c-arrow-array dictionary) (cffi:null-pointer)
            (%slot out c-arrow-array release) (cffi:callback %release-array)
            (%slot out c-arrow-array private-data) (%register h)))))

;;; Boxed columns → fresh buffers

(defun %valid-octets (values)
  "(values bitmap-octets-or-nil null-count) of a simple-vector with :NULL."
  (let ((nulls (count :null values)))
    (if (zerop nulls)
        (values nil 0)
        (let ((bits (make-array (ceiling (length values) 8) :element-type '(unsigned-byte 8)
                                                            :initial-element 0)))
          (dotimes (i (length values) (values bits nulls))
            (unless (eq (svref values i) :null)
              (setf (aref bits (ash i -3)) (logior (aref bits (ash i -3)) (ash 1 (logand i 7))))))))))

(defun %single-to-half (x)
  "IEEE binary16 bits of real X (round to nearest; overflow → infinity)."
  (let* ((r (rational x))
         (s (if (minusp r) #x8000 0))
         (a (abs r)))
    (if (zerop a)
        s
        (multiple-value-bind (m e) (integer-decode-float (float a 1d0))
          (let ((exp (+ e (integer-length m) -1)))   ; 2^exp <= a < 2^(exp+1)
            (cond ((> exp 15) (logior s #x7c00))
                  ((>= exp -14)
                   (let ((mant (round (* a (expt 2 (- 10 exp))))))
                     (when (= mant 2048) (setf mant 1024) (incf exp))
                     (if (> exp 15)
                         (logior s #x7c00)
                         (logior s (ash (+ exp 15) 10) (- mant 1024)))))
                  (t (logior s (round (* a (expt 2 24)))))))))))

(defun %fixed-octets (values width encode)
  (let ((out (make-array (* width (length values)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (i (length values) out)
      (let ((v (svref values i)))
        (unless (eq v :null) (funcall encode v out (* i width)))))))

(defun %put-le (out pos width integer)
  (let ((u (ldb (byte (* 8 width) 0) integer)))
    (dotimes (k width) (setf (aref out (+ pos k)) (ldb (byte 8 (* 8 k)) u)))))

(defun %offsets-of (values size-fn)
  (let ((offsets (make-array (1+ (length values)) :element-type '(signed-byte 32) :initial-element 0))
        (pos 0))
    (dotimes (i (length values) offsets)
      (let ((v (svref values i)))
        (unless (eq v :null) (incf pos (funcall size-fn v)))
        (setf (aref offsets (1+ i)) pos)))))

(defun %export-boxed (array cf out start n h)
  (let* ((all (arrow:arrow-array-values array))
         (values (if (and (zerop start) (= n (length all))) all (subseq all start (+ start n))))
         (type (c-field-type cf)))
    (multiple-value-bind (bits nulls) (%valid-octets values)
      (let ((vptr (when bits (%octets-ptr h bits))))
        (flet ((emit (buffers &optional children)
                 (%fill-array out h :length n :null-count nulls :offset 0
                                    :buffers buffers :children children)))
          (ecase (c-field-layout cf)
            (:null (setf nulls n) (emit '()))
            (:decimal
             (let ((w (c-field-arg cf)) (scale (third type)))
               (emit (list vptr (%octets-ptr h (%fixed-octets values w
                                                              (lambda (v o p)
                                                                (%put-le o p w (arrow:decimal-unscaled v scale (second type))))))))))
            (:fixed-binary
             (let ((w (c-field-arg cf)))
               (emit (list vptr (%octets-ptr h (%fixed-octets values w
                                                              (lambda (v o p)
                                                                (unless (= (length v) w)
                                                                  (error 'arrow:arrow-type-error
                                                                         :message (format nil "~S is not ~D octets" v w)))
                                                                (replace o v :start1 p))))))))
            (:float16
             (emit (list vptr (%octets-ptr h (%fixed-octets values 2
                                                            (lambda (v o p) (%put-le o p 2 (%single-to-half v))))))))
            (:list
             (let* ((offsets (%offsets-of values #'length))
                    (child-cf (first (c-field-children cf)))
                    (child (arrow:make-arrow-array (c-field-type child-cf)
                                                   (loop for v across values
                                                         unless (eq v :null) append (coerce v 'list)))))
               (emit (list vptr (%storage-ptr h offsets :i32))
                     (list (list child child-cf 0 (arrow:arrow-array-length child))))))
            (:struct
             (emit (list vptr)
                   (loop for ccf in (c-field-children cf)
                         collect (list (arrow:make-arrow-array
                                        (c-field-type ccf)
                                        (map 'vector (lambda (v) (if (eq v :null) :null
                                                                     (arrow::%row-get v (c-field-name ccf))))
                                             values))
                                       ccf 0 n))))
            (:map
             (let* ((entries (map 'vector (lambda (v) (if (eq v :null) #() (arrow::%map-entries v))) values))
                    (offsets (%offsets-of values (lambda (v) (length (arrow::%map-entries v)))))
                    (ecf (first (c-field-children cf)))
                    (child (arrow:make-arrow-array (c-field-type ecf)
                                                   (loop for e across entries append (coerce e 'list)))))
               (emit (list vptr (%storage-ptr h offsets :i32))
                     (list (list child ecf 0 (arrow:arrow-array-length child))))))))))))

(defun %export-node (array cf out start n)
  "Fill the ArrowArray at OUT with ARRAY's elements [START, START + N)."
  (let ((h (%make-export-handle)))
    (unless (equal (arrow:normalize-arrow-type (arrow:arrow-array-type array)) (c-field-type cf))
      (unless (eq (arrow:type-head (arrow:arrow-array-type array)) (arrow:type-head (c-field-type cf)))
        (error 'arrow:arrow-type-error
               :message (format nil "array of ~S exported as ~S"
                                (arrow:arrow-array-type array) (c-field-type cf)))))
    (if (eq (arrow:arrow-array-kind array) :boxed)
        (%export-boxed array cf out start n h)
        (let* ((whole (and (zerop start) (= n (arrow:arrow-array-length array))))
               (nulls (arrow:arrow-array-null-count array))
               (vptr (when (plusp nulls)
                       (%storage-ptr h (arrow:arrow-array-validity array) :u8)))
               (data (arrow:arrow-array-data array)))
          (%fill-array out h
                       :length n
                       :null-count (cond ((zerop nulls) 0) (whole nulls) (t -1))
                       :offset (+ (arrow:arrow-array-offset array) start)
                       :buffers (ecase (arrow:arrow-array-kind array)
                                  (:fixed (list vptr (%storage-ptr h data (arrow:arrow-array-element-type array))))
                                  (:bool (list vptr (%storage-ptr h data :u8)))
                                  (:varlen (list vptr (%storage-ptr h (arrow:arrow-array-offsets array) :i32)
                                                 (%storage-ptr h data :u8)))))))))

;;; Public export

(defun export-arrow-array (array out &key schema (start 0) length)
  "Export ARRAY (elements [START, START + LENGTH)) into the ArrowArray at
   pointer OUT, which the consumer then owns and releases. SCHEMA (a type
   spec, arrow-field or C-FIELD) defaults to ARRAY's type."
  (let ((n (or length (- (arrow:arrow-array-length array) start))))
    (%export-node array (%as-c-field (or schema (arrow:arrow-array-type array))) out start n)
    out))

(defun export-record-batch (batch out &key (start 0) length)
  "Export BATCH's rows [START, START + LENGTH) as a struct ArrowArray at
   OUT. Column buffers are shared (zero-copy for foreign storage), not sliced."
  (let* ((schema (arrow:arrow-record-batch-schema batch))
         (cf (%as-c-field schema))
         (n (or length (- (arrow:arrow-record-batch-length batch) start)))
         (h (%make-export-handle)))
    (%fill-array out h :length n :null-count 0 :offset 0 :buffers (list nil)
                       :children (loop for col in (arrow:arrow-record-batch-columns batch)
                                       for ccf in (c-field-children cf)
                                       collect (list col ccf start n)))
    out))

(defun %export-schema-node (cf out)
  (let* ((h (%make-export-handle))
         (children (c-field-children cf))
         (size (%struct-size 'c-arrow-schema))
         (structs (%block h (* size (length children))))
         (ptrs (%block h (* 8 (length children)))))
    (flet ((str (s) (let ((p (cffi:foreign-string-alloc s :encoding :utf-8)))
                      (push p (export-handle-blocks h))
                      p)))
      (loop for ccf in children for i from 0
            for child = (cffi:inc-pointer structs (* i size))
            do (setf (cffi:mem-aref ptrs :pointer i) child)
               (%export-schema-node ccf child)
               (push child (export-handle-children h)))
      (let ((metadata (%encode-metadata (c-field-metadata cf))))
        (unless (cffi:null-pointer-p metadata) (push metadata (export-handle-blocks h)))
        (setf (%slot out c-arrow-schema format) (str (type-to-format (c-field-type cf)))
              (%slot out c-arrow-schema name) (str (c-field-name cf))
              (%slot out c-arrow-schema metadata) metadata
              (%slot out c-arrow-schema flags) (if (c-field-nullable cf) +flag-nullable+ 0)
              (%slot out c-arrow-schema n-children) (length children)
              (%slot out c-arrow-schema children) ptrs
              (%slot out c-arrow-schema dictionary) (cffi:null-pointer)
              (%slot out c-arrow-schema release) (cffi:callback %release-schema)
              (%slot out c-arrow-schema private-data) (%register h))))
    out))

(defun export-arrow-schema (schema out)
  "Export SCHEMA (an arrow-schema → a struct schema, an arrow-field, or a
   type spec) into the ArrowSchema at pointer OUT."
  (%export-schema-node (%as-c-field schema) out))

;;; Streams

(defstruct (stream-state (:constructor %make-stream-state (schema batches)))
  schema batches (last-error (cffi:null-pointer)))

(defun %stream-state (stream)
  (let ((id (cffi:pointer-address (%stream-fn stream 'private-data))))
    (bt2:with-lock-held (*export-lock*)
      (let ((h (gethash id *exports*)))
        (and h (export-handle-stream h))))))

(defun %set-last-error (state condition)
  (unless (cffi:null-pointer-p (stream-state-last-error state))
    (cffi:foreign-string-free (stream-state-last-error state)))
  (setf (stream-state-last-error state)
        (cffi:foreign-string-alloc (princ-to-string condition) :encoding :utf-8)))

(defconstant +einval+ 22)

(defmacro %stream-callback ((state stream) &body body)
  "BODY → 0, or EINVAL with the condition as last error for Arrow / buffer errors."
  `(let ((,state (%stream-state ,stream)))
     (if (null ,state)
         +einval+
         (handler-case (progn ,@body 0)
           ((or arrow:arrow-error buf:buffer-error) (c)
             (%set-last-error ,state c)
             +einval+)))))

(cffi:defcallback %stream-get-schema :int ((stream :pointer) (out :pointer))
  (%stream-callback (state stream)
    (export-arrow-schema (stream-state-schema state) out)))

(cffi:defcallback %stream-get-next :int ((stream :pointer) (out :pointer))
  (%stream-callback (state stream)
    (let ((batch (pop (stream-state-batches state))))
      (if batch
          (export-record-batch batch out)
          (setf (%slot out c-arrow-array release) (cffi:null-pointer))))))

(cffi:defcallback %stream-get-last-error :pointer ((stream :pointer))
  (let ((state (%stream-state stream)))
    (if state (stream-state-last-error state) (cffi:null-pointer))))

(cffi:defcallback %stream-release :void ((stream :pointer))
  (let ((place '(:struct c-arrow-array-stream)))
    (unless (cffi:null-pointer-p (cffi:foreign-slot-value stream place 'release))
      (let ((h (%take-handle (cffi:foreign-slot-value stream place 'private-data) t)))
        (setf (cffi:foreign-slot-value stream place 'release) (cffi:null-pointer))
        (when h
          (let ((e (stream-state-last-error (export-handle-stream h))))
            (unless (cffi:null-pointer-p e) (cffi:foreign-string-free e))))))))

(defun export-arrow-stream (table out)
  "Export arrow-table TABLE as the ArrowArrayStream at pointer OUT: one
   record batch per get_next. TABLE must stay unreleased until the stream is."
  (let ((h (%make-export-handle
            :stream (%make-stream-state (arrow:arrow-table-schema table)
                                        (copy-list (arrow:arrow-table-batches table))))))
    (setf (%stream-fn out 'get-schema) (cffi:callback %stream-get-schema)
          (%stream-fn out 'get-next) (cffi:callback %stream-get-next)
          (%stream-fn out 'get-last-error) (cffi:callback %stream-get-last-error)
          (%stream-fn out 'release) (cffi:callback %stream-release)
          (%stream-fn out 'private-data) (%register h))
    out))
