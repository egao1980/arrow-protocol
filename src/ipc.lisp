(in-package #:arrow-protocol)

;;; Arrow IPC (Schema.fbs / Message.fbs / File.fbs) — V5, little endian.

(defparameter +arrow-magic+
  (make-array 6 :element-type '(unsigned-byte 8)
              :initial-contents (map 'list #'char-code "ARROW1")))

(defparameter +ipc-continuation+ #xFFFFFFFF)

(defun %type-union-id (head)
  (ecase head
    (:null 1) (:int8 2) (:int16 2) (:int32 2) (:int64 2)
    (:uint8 2) (:uint16 2) (:uint32 2) (:uint64 2)
    (:float16 3) (:float32 3) (:float64 3)
    (:binary 4) (:utf8 5) (:bool 6) (:decimal 7)
    (:date32 8) (:date64 8) (:time32 9) (:time64 9)
    (:timestamp 10) (:list 12) (:struct 13)
    (:fixed-size-binary 15) (:map 17) (:duration 18)))

(defun %int-width (head)
  (ecase head
    ((:int8 :uint8) 8) ((:int16 :uint16) 16)
    ((:int32 :uint32) 32) ((:int64 :uint64) 64)))

(defun %time-unit (u)
  (ecase u (:s 0) (:ms 1) (:us 2) (:ns 3)
         (:second 0) (:millisecond 1) (:microsecond 2) (:nanosecond 3)))

(defun %write-type-table (b spec)
  (let ((head (type-head spec)))
    (ecase head
      (:null (fbb-table b '()))
      ((:int8 :int16 :int32 :int64)
       (fbb-table b `((0 . (:i32 ,(%int-width head))) (1 . (:bool t)))))
      ((:uint8 :uint16 :uint32 :uint64)
       (fbb-table b `((0 . (:i32 ,(%int-width head))) (1 . (:bool nil)))))
      (:float16 (fbb-table b '((0 . (:i16 0)))))
      (:float32 (fbb-table b '((0 . (:i16 1)))))
      (:float64 (fbb-table b '((0 . (:i16 2)))))
      ((:binary :utf8 :bool) (fbb-table b '()))
      (:decimal
       (fbb-table b `((0 . (:i32 ,(decimal-precision spec)))
                      (1 . (:i32 ,(decimal-scale spec)))
                      (2 . (:i32 ,(* 8 (decimal-byte-width spec)))))))
      (:date32 (fbb-table b '((0 . (:i16 0)))))
      (:date64 (fbb-table b '((0 . (:i16 1)))))
      (:time32
       (fbb-table b `((0 . (:i16 ,(%time-unit (or (first (type-args spec)) :ms))))
                      (1 . (:i32 32)))))
      (:time64
       (fbb-table b `((0 . (:i16 ,(%time-unit (or (first (type-args spec)) :us))))
                      (1 . (:i32 64)))))
      (:timestamp
       (let* ((args (type-args spec))
              (unit (%time-unit (or (first args) :us)))
              (tz (second args))
              (tz-m (when tz (fbb-string b tz))))
         (fbb-table b `((0 . (:i16 ,unit))
                        ,@(when tz-m `((1 . (:off ,tz-m))))))))
      (:duration
       (fbb-table b `((0 . (:i16 ,(%time-unit (or (first (type-args spec)) :ms)))))))
      (:fixed-size-binary
       (fbb-table b `((0 . (:i32 ,(or (first (type-args spec)) 16))))))
      ((:list :struct :map) (fbb-table b '())))))

(defun %field-children (field)
  (let ((spec (arrow-field-type field)))
    (case (type-head spec)
      (:list (list (make-arrow-field :name "item"
                                     :type (or (first (type-args spec)) :null))))
      (:struct (type-args spec))
      (:map
       (list (make-arrow-field
              :name "entries" :nullable nil
              :type (list :struct
                          (make-arrow-field :name "key" :nullable nil
                                            :type (or (first (type-args spec)) :utf8))
                          (make-arrow-field :name "value"
                                            :type (or (second (type-args spec)) :null))))))
      (t nil))))

(defun %write-metadata (b metadata)
  "Mark of the KeyValue vector of METADATA, or NIL when there is none."
  (when metadata
    (fbb-vector b (loop for (key . value) in metadata
                        collect (let ((k (fbb-string b key))
                                      (v (fbb-string b value)))
                                  (fbb-table b `((0 . (:off ,k)) (1 . (:off ,v)))))))))

(defun %read-metadata (buf table slot)
  "The KeyValue vector at SLOT of TABLE as an alist."
  (loop for entry in (fb-offset-vector buf table slot)
        for value = (fb-indirect buf entry 1)
        collect (cons (or (fb-string-field buf entry 0) "")
                      (if value
                          (%metadata-value (subseq buf (+ value 4) (+ value 4 (%u32le buf value))))
                          ""))))

(defun %write-field (b field)
  (let* ((name-m (fbb-string b (arrow-field-name field)))
         (kids (%field-children field))
         (kid-ms (mapcar (lambda (k) (%write-field b k)) kids))
         (kids-v (when kid-ms (fbb-vector b kid-ms)))
         (metadata-v (%write-metadata b (arrow-field-metadata field)))
         (type-m (%write-type-table b (arrow-field-type field)))
         (union-id (%type-union-id (type-head (arrow-field-type field)))))
    (fbb-table b `((0 . (:off ,name-m))
                   (1 . (:bool ,(arrow-field-nullable field)))
                   (2 . (:u8 ,union-id))
                   (3 . (:off ,type-m))
                   ,@(when kids-v `((5 . (:off ,kids-v))))
                   ,@(when metadata-v `((6 . (:off ,metadata-v))))))))

(defun %write-schema (b schema)
  (let* ((fms (mapcar (lambda (f) (%write-field b f)) (arrow-schema-fields schema)))
         (fv (fbb-vector b fms))
         (metadata-v (%write-metadata b (arrow-schema-metadata schema))))
    (fbb-table b `((0 . (:i16 0))             ; little endian
                   (1 . (:off ,fv))
                   ,@(when metadata-v `((2 . (:off ,metadata-v))))))))

(defun %write-message (b header-id header-mark body-length)
  (fbb-table b `((0 . (:i16 4))               ; V5
                 (1 . (:u8 ,header-id))
                 (2 . (:off ,header-mark))
                 (3 . (:i64 ,body-length)))))

;;; Buffer layout per field (depth-first):
;;; primitive: validity, values
;;; utf8/binary: validity, offsets, data
;;; list: validity, offsets, + child
;;; struct: validity, + children
;;; map: same as list(struct)

(defun %pad8 (n) (* 8 (ceiling n 8)))

(defun %write-i32le (out pos n)
  (loop for i from 0 below 4
        do (setf (aref out (+ pos i)) (ldb (byte 8 (* i 8)) n))))

(defun %write-i64le (out pos n)
  (loop for i from 0 below 8
        do (setf (aref out (+ pos i)) (ldb (byte 8 (* i 8)) n))))

(defun %map-entries (value)
  "Hash-table or alist → vector of {key,value} row mappings."
  (let ((acc '()))
    (cond
      ((hash-table-p value)
       (maphash (lambda (k v)
                  (let ((ht (make-hash-table :test #'equal)))
                    (setf (gethash "key" ht) k
                          (gethash "value" ht) v)
                    (push ht acc)))
                value))
      ((listp value)
       (dolist (pair value)
         (let ((ht (make-hash-table :test #'equal)))
           (setf (gethash "key" ht) (car pair)
                 (gethash "value" ht) (if (consp (cdr pair)) (second pair) (cdr pair)))
           (push ht acc)))))
    (coerce (nreverse acc) 'vector)))

;;; A body chunk is (VECTOR ELEMENT-TYPE COUNT): COUNT ELEMENT-TYPE values
;;; of VECTOR, written little-endian. Octet chunks are (OCTETS :U8 N).
;;; Typed column buffers go into the body as they are: no per-value encode.

(defun %chunk-octets (chunk)
  (* (third chunk) (stack-buffer:element-size (second chunk))))

(defun %octet-chunk (octets &optional (n (length octets)))
  (list octets :u8 n))

(defun %write-chunk (out pos chunk)
  "VECTOR may be a buffer-protocol buffer (foreign storage): one memcpy into
   OUT, or a per-element pass where *BULK-COPY* is off."
  (destructuring-bind (vector et count) chunk
    (cond ((stack-buffer:bufferp vector)
           (if (and *bulk-copy* (typep out 'octets))
               (when (plusp count)
                 (cffi:with-pointer-to-vector-data (p out)
                   (stack-buffer:memcpy (cffi:inc-pointer p pos) (stack-buffer:buffer-pointer vector)
                                        (* count (stack-buffer:element-size et)))))
               (let ((size (stack-buffer:element-size et)))
                 (dotimes (i count)
                   (%write-element-le out (+ pos (* i size)) et (stack-buffer:buffer-ref vector i))))))
          ((eq et :u8)
           (replace out vector :start1 pos :end2 count))
          (t (%elements-to-octets vector out pos et :count count)))))

(defun %ipc-ready (array)
  "ARRAY, or a Lisp copy when its foreign storage does not start at element 0
   (IPC buffers always start at their first value)."
  (if (and (arrow-array-foreign-p array)
           (or (plusp (arrow-array-offset array))
               (and (eq (arrow-array-kind array) :varlen)
                    (/= 0 (%slot-ref (arrow-array-offsets array) 0)))))
      (copy-arrow-array array)
      array))

(defun %append-buffers (acc nodes buffers body-chunks array)
  "Push ARRAY's field nodes, buffer descriptors and body chunks (all three
   lists in reverse order) and return them. BUFFERS entries are
   (offset length) relative to the body start."
  (declare (ignore acc))
  (let* ((array (%ipc-ready array))
         (n (arrow-array-length array))
         (nulls (arrow-array-null-count array))
         (spec (arrow-array-type array))
         (head (type-head spec)))
    (push (list n (if (eq head :null) n nulls)) nodes)
    ;; Null: a field node and no buffers (#25)
    (when (eq head :null)
      (return-from %append-buffers (values nodes buffers body-chunks)))
    (flet ((add (chunk)
             (let ((off (if body-chunks
                            (destructuring-bind (o l) (first buffers)
                              (+ o (%pad8 l)))
                            0)))
               (push (list off (%chunk-octets chunk)) buffers)
               (push chunk body-chunks)))
           (empty () (%octet-chunk (make-array 0 :element-type '(unsigned-byte 8)))))
      (add (if (zerop nulls)
               (empty)
               (%octet-chunk (or (arrow-array-validity array) (validity-bitmap array))
                             (ceiling n 8))))
      (case (arrow-array-kind array)
        (:fixed
         (add (list (arrow-array-data array) (%type-element spec) n)))
        (:bool
         (add (%octet-chunk (arrow-array-data array) (ceiling n 8))))
        (:varlen
         (let ((offsets (arrow-array-offsets array)))
           (add (list offsets :i32 (1+ n)))
           (add (%octet-chunk (arrow-array-data array) (%slot-ref offsets n)))))
        (t
         (case head
           (:decimal
            ;; two's complement little-endian unscaled integers (Arrow spec)
            (let* ((w (decimal-byte-width spec))
                   (b (make-array (* n w) :element-type '(unsigned-byte 8) :initial-element 0)))
              (loop for i from 0 below n
                    for v = (array-ref array i)
                    unless (eq v :null)
                      do (let ((u (%decimal-wire-unscaled v spec w)))
                           (loop for k from 0 below w
                                 do (setf (aref b (+ (* i w) k)) (ldb (byte 8 (* k 8)) u)))))
              (add (%octet-chunk b))))
           (:float16
            (let ((b (make-array (* n 2) :element-type '(unsigned-byte 8) :initial-element 0)))
              (loop for i from 0 below n
                    for v = (array-ref array i)
                    unless (eq v :null)
                      do (let ((h (%single-to-half v)))
                           (setf (aref b (* 2 i)) (ldb (byte 8 0) h)
                                 (aref b (1+ (* 2 i))) (ldb (byte 8 8) h))))
              (add (%octet-chunk b))))
           (:fixed-size-binary
            (let* ((w (or (first (type-args spec)) 16))
                   (b (make-array (* n w) :element-type '(unsigned-byte 8) :initial-element 0)))
              (loop for i from 0 below n
                    for v = (array-ref array i)
                    unless (eq v :null)
                      do (replace b v :start1 (* i w)))
              (add (%octet-chunk b))))
           (:list
            (let ((offs (make-array (* (1+ n) 4) :element-type '(unsigned-byte 8)))
                  (child-vals '())
                  (offset 0))
              (%write-i32le offs 0 0)
              (loop for i from 0 below n
                    for v = (array-ref array i)
                    do (unless (eq v :null)
                         (let ((seq (coerce v 'list)))
                           (dolist (e seq) (push e child-vals))
                           (incf offset (length seq))))
                       (%write-i32le offs (* (1+ i) 4) offset))
              (add (%octet-chunk offs))
              (multiple-value-setq (nodes buffers body-chunks)
                (%append-buffers nil nodes buffers body-chunks
                                 (make-arrow-array (or (first (type-args spec)) :null)
                                                   (nreverse child-vals))))))
           (:struct
            (let ((fields (type-args spec)))
              (loop for f in fields
                    for fname = (arrow-field-name f)
                    for child-vals = (loop for i from 0 below n
                                           for v = (array-ref array i)
                                           collect (if (eq v :null)
                                                       :null
                                                       (%row-get v fname)))
                    do (multiple-value-setq (nodes buffers body-chunks)
                         (%append-buffers nil nodes buffers body-chunks
                                          (make-arrow-array (arrow-field-type f)
                                                            child-vals))))))
           (:map
            (let* ((kt (or (first (type-args spec)) :utf8))
                   (vt (or (second (type-args spec)) :null))
                   (struct-spec (list :struct
                                      (make-arrow-field :name "key" :nullable nil :type kt)
                                      (make-arrow-field :name "value" :type vt)))
                   (entries '())
                   (offs (make-array (* (1+ n) 4) :element-type '(unsigned-byte 8)))
                   (offset 0))
              (%write-i32le offs 0 0)
              (loop for i from 0 below n
                    for v = (array-ref array i)
                    do (unless (eq v :null)
                         (let ((ents (%map-entries v)))
                           (loop for e across ents do (push e entries))
                           (incf offset (length ents))))
                       (%write-i32le offs (* (1+ i) 4) offset))
              (add (%octet-chunk offs))
              (multiple-value-setq (nodes buffers body-chunks)
                (%append-buffers nil nodes buffers body-chunks
                                 (make-arrow-array struct-spec (nreverse entries))))))
           (t (error 'arrow-unsupported-type :feature head
                     :message "IPC encode"))))))
    (values nodes buffers body-chunks)))

(defun %write-body (out pos chunks)
  "Write CHUNKS (in order) at POS, each padded to 8 octets."
  (dolist (c chunks pos)
    (%write-chunk out pos c)
    (incf pos (%pad8 (%chunk-octets c)))))

(defun %record-batch-parts (columns)
  "→ (values metadata-octets body-chunks body-length) for one record batch."
  (let ((nodes '())
        (buffers '())
        (chunks '()))
    (loop for col in columns
          do (multiple-value-setq (nodes buffers chunks)
               (%append-buffers nil nodes buffers chunks col)))
    (setf nodes (nreverse nodes)
          buffers (nreverse buffers)
          chunks (nreverse chunks))
    (let* ((body-length (loop for c in chunks sum (%pad8 (%chunk-octets c))))
           (b (make-fbb))
           (n (if columns (arrow-array-length (first columns)) 0)))
      ;; FieldNode struct vector: write inline structs then length
      (fbb-align b 8)
      (dolist (nd (reverse nodes))
        (fbb-i64 b (second nd))
        (fbb-i64 b (first nd)))
      (let ((nodes-v (fbb-u32 b (length nodes))))
        (fbb-align b 8)
        (dolist (bf (reverse buffers))
          (fbb-i64 b (second bf))
          (fbb-i64 b (first bf)))
        (let* ((bufs-v (fbb-u32 b (length buffers)))
               (rb (fbb-table b `((0 . (:i64 ,n))
                                  (1 . (:off ,nodes-v))
                                  (2 . (:off ,bufs-v)))))
               (msg (%write-message b 3 rb body-length)))
          (values (fbb-finish b msg) chunks body-length))))))

(defun %record-batch-message (schema columns)
  "→ (values metadata-octets body-octets) for one record batch."
  (declare (ignore schema))
  (multiple-value-bind (meta chunks body-length) (%record-batch-parts columns)
    (let ((body (make-array body-length :element-type '(unsigned-byte 8) :initial-element 0)))
      (%write-body body 0 chunks)
      (values meta body))))

(defun %schema-message (schema)
  (let ((b (make-fbb)))
    (let* ((sch (%write-schema b schema))
           (msg (%write-message b 1 sch 0)))
      (fbb-finish b msg))))

;;; Encapsulated messages: continuation, metadata length, metadata padded to
;;; 8, body padded to 8. A message is (META CHUNKS BODY-LENGTH).

(defun %message-prefix-size (meta) (+ 8 (%pad8 (length meta))))

(defun %message-size (message)
  (destructuring-bind (meta chunks body-length) message
    (declare (ignore chunks))
    (+ (%message-prefix-size meta) (%pad8 body-length))))

(defun %write-encapsulated (out pos message)
  "Write MESSAGE at POS of zero-filled OUT. Returns the position after it."
  (destructuring-bind (meta chunks body-length) message
    (%write-uint-le out pos 4 +ipc-continuation+)
    (%write-uint-le out (+ pos 4) 4 (%pad8 (length meta)))
    (replace out meta :start1 (+ pos 8))
    (%write-body out (+ pos (%message-prefix-size meta)) chunks)
    (+ pos (%message-prefix-size meta) (%pad8 body-length))))

(defun %table-messages (table)
  "Schema message first, then one message per record batch."
  (cons (list (%schema-message (arrow-table-schema table)) '() 0)
        (mapcar (lambda (batch)
                  (multiple-value-list
                   (%record-batch-parts (arrow-record-batch-columns batch))))
                (arrow-table-batches table))))

(defun %encapsulate (meta body)
  "IPC continuation + metadata + pad8 + body + pad8."
  (let* ((message (list meta (list (%octet-chunk (coerce body 'octets))) (length body)))
         (out (make-array (%message-size message)
                          :element-type '(unsigned-byte 8) :initial-element 0)))
    (%write-encapsulated out 0 message)
    out))

(defun encode-ipc-stream (table)
  (let* ((messages (%table-messages table))
         (out (make-array (+ 8 (loop for m in messages sum (%message-size m)))
                          :element-type '(unsigned-byte 8) :initial-element 0))
         (pos 0))
    (dolist (m messages)
      (setf pos (%write-encapsulated out pos m)))
    ;; EOS: continuation + zero length
    (%write-uint-le out pos 4 +ipc-continuation+)
    out))

(defun encode-ipc-file (table &optional key-value-metadata)
  (let* ((messages (%table-messages table))
         (payload-size (loop for m in messages sum (%message-size m)))
         (blocks '())
         (b (make-fbb))
         (sch (%write-schema b (arrow-table-schema table)))
         (metadata-v (%write-metadata b (%metadata-alist key-value-metadata))))
    ;; File Block: absolute offset, metaDataLength (prefix + padded
    ;; flatbuffer), bodyLength. Dictionary blocks are not written.
    (let ((pos 8))
      (dolist (m messages)
        (push (list pos (%message-prefix-size (first m)) (%pad8 (third m))) blocks)
        (incf pos (%message-size m))))
    (setf blocks (rest (nreverse blocks)))  ; skip the schema message
    (fbb-align b 8)
    (dolist (blk (reverse blocks))
      ;; struct Block { offset: long; metaDataLength: int; (pad 4) bodyLength: long }
      ;; written back to front
      (fbb-i64 b (third blk))
      (fbb-put-bytes b (fbb-prep b 4) 0 4)
      (fbb-put-bytes b (fbb-prep b 4) (second blk) 4)
      (fbb-i64 b (first blk)))
    (let* ((rb-v (fbb-u32 b (length blocks)))
           (footer (fbb-table b `((0 . (:i16 4))
                                  (1 . (:off ,sch))
                                  (3 . (:off ,rb-v))
                                  ,@(when metadata-v `((4 . (:off ,metadata-v)))))))
           (fb (fbb-finish b footer))
           (out (make-array (+ 8 payload-size (length fb) 10)
                            :element-type '(unsigned-byte 8) :initial-element 0))
           (pos 8))
      (replace out +arrow-magic+)
      (dolist (m messages)
        (setf pos (%write-encapsulated out pos m)))
      (replace out fb :start1 pos)
      (%write-uint-le out (+ pos (length fb)) 4 (length fb))
      (replace out +arrow-magic+ :start1 (+ pos (length fb) 4))
      out)))

;;; Decode

(defun %int-spec (width signed)
  (if signed
      (case width (8 :int8) (16 :int16) (32 :int32) (t :int64))
      (case width (8 :uint8) (16 :uint16) (32 :uint32) (t :uint64))))

;;; A field's wire layout, beside its arrow-field: what the body holds when
;;; that differs from the field type's own layout (large offsets, views,
;;; fixed-size lists, dictionary indices). NIL means the type's layout.

(defstruct (%wire (:constructor %make-wire (&key layout arg children dict-id index-type)))
  layout arg children dict-id index-type)

(defun %wire-child (wire i)
  (and wire (nth i (%wire-children wire))))

(defvar *ipc-dictionary-fields* nil
  "While a schema is read: alist (id spec . value-wire) of its dictionary-encoded fields.")

(defvar *ipc-dictionaries* nil
  "Hash table dictionary id → simple-vector of values, for the record batches being read.")

(defvar *ipc-variadic-counts* nil
  "The record batch's variadicBufferCounts not yet used by a view field.")

(defun %read-type (buf table union-id)
  "→ (values spec layout arg). LAYOUT is how the body stores SPEC when it
   is not SPEC's own layout: :LARGE-VARLEN (64-bit offsets), :VIEW (16-octet
   views + variadic data buffers), :LARGE-LIST, :FIXED-LIST (ARG = size)."
  (case union-id
    (16 (return-from %read-type
          (values :list :fixed-list (if table (fb-i32-field buf table 0 0) 0))))
    (19 (return-from %read-type (values :binary :large-varlen nil)))
    (20 (return-from %read-type (values :utf8 :large-varlen nil)))
    (21 (return-from %read-type (values :list :large-list nil)))
    (23 (return-from %read-type (values :binary :view nil)))
    (24 (return-from %read-type (values :utf8 :view nil))))
  (unless table
    (return-from %read-type :null))
  (case union-id
    (1 :null)
    (2 (%int-spec (fb-i32-field buf table 0 32) (fb-bool-field buf table 1 nil)))
    (3 (case (fb-i16-field buf table 0 0)
         (0 :float16) (1 :float32) (t :float64)))
    (4 :binary)
    (5 :utf8)
    (6 :bool)
    (7 (normalize-arrow-type
        (list :decimal (fb-i32-field buf table 0 38) (fb-i32-field buf table 1 0)
              (fb-i32-field buf table 2 128))))
    (8 (if (zerop (fb-i16-field buf table 0 1)) :date32 :date64))
    (9 (let ((u (fb-i16-field buf table 0 1))
             (w (fb-i32-field buf table 1 32)))
         (list (if (= w 32) :time32 :time64)
               (case u (0 :s) (1 :ms) (2 :us) (t :ns)))))
    (10 (let ((u (fb-i16-field buf table 0 0))
              (tz (fb-string-field buf table 1)))
          (if tz
              (list :timestamp (case u (0 :s) (1 :ms) (2 :us) (t :ns)) tz)
              (list :timestamp (case u (0 :s) (1 :ms) (2 :us) (t :ns))))))
    (12 :list)
    (13 :struct)
    (15 (list :fixed-size-binary (fb-i32-field buf table 0 16)))
    (17 :map)
    (18 (list :duration (case (fb-i16-field buf table 0 1)
                          (0 :s) (1 :ms) (2 :us) (t :ns))))
    (t (error 'arrow-unsupported-type
              :feature (case union-id
                         (11 :interval) (14 :union) (22 :run-end-encoded)
                         (25 :list-view) (26 :large-list-view)
                         (t union-id))
              :message "IPC decode"))))

(defun %read-field (buf table)
  "→ (values arrow-field wire). A dictionary-encoded field has its value
   type; the wire holds the dictionary id and index type."
  (let* ((name (or (fb-string-field buf table 0) ""))
         (nullable (fb-bool-field buf table 1 nil))
         (union-id (fb-u8-field buf table 2 0))
         (dictionary (fb-indirect buf table 4))
         (ty (fb-indirect buf table 3))
         (kids (fb-offset-vector buf table 5))
         (kid-fields '())
         (kid-wires '()))
    (dolist (k kids)
      (multiple-value-bind (f w) (%read-field buf k)
        (push f kid-fields)
        (push w kid-wires)))
    (setf kid-fields (nreverse kid-fields)
          kid-wires (nreverse kid-wires))
    (multiple-value-bind (spec layout arg) (%read-type buf ty union-id)
      (setf spec
            (case (type-head spec)
              (:list
               (list :list (if kid-fields (arrow-field-type (first kid-fields)) :null)))
              (:struct
               (cons :struct kid-fields))
              (:map
               (let* ((inner (and kid-fields (arrow-field-type (first kid-fields))))
                      (fields (and (eq (type-head inner) :struct) (type-args inner))))
                 (list :map
                       (if fields (arrow-field-type (first fields)) :utf8)
                       (if (second fields) (arrow-field-type (second fields)) :null))))
              (t spec)))
      (let ((wire (when (or layout dictionary (some #'identity kid-wires))
                    (%make-wire :layout layout :arg arg :children kid-wires))))
        (when dictionary
          (let* ((id (fb-i64-field buf dictionary 0 0))
                 (it (fb-indirect buf dictionary 1))
                 (index-type (if it
                                 (%int-spec (fb-i32-field buf it 0 32) (fb-bool-field buf it 1 nil))
                                 :int32))
                 (value-wire (and (or layout (some #'identity kid-wires))
                                  (%make-wire :layout layout :arg arg :children kid-wires))))
            (push (list* id spec value-wire) *ipc-dictionary-fields*)
            (setf (%wire-dict-id wire) id
                  (%wire-index-type wire) index-type)))
        (values (%with-read-metadata (make-arrow-field :name name :type spec :nullable nullable)
                                     (%read-metadata buf table 6))
                wire)))))

(defun %read-schema (buf table)
  "→ (values schema wires dictionary-fields): one wire per field, and the
   alist (id spec . value-wire) of the dictionary-encoded fields."
  (let ((*ipc-dictionary-fields* '())
        (fields '())
        (wires '()))
    (dolist (tbl (or (fb-offset-vector buf table 1) '()))
      (multiple-value-bind (f w) (%read-field buf tbl)
        (push f fields)
        (push w wires)))
    (values (%with-read-metadata (make-arrow-schema (nreverse fields)) (%read-metadata buf table 2))
            (nreverse wires)
            (reverse *ipc-dictionary-fields*))))

(defun %i32-at (buf i)
  (%i32le buf i))

(defun %i64-at (buf i)
  (%i64le buf i))

;;; BUFFERS entries are (offset length) into BODY (absolute positions).

(defun %buffer-range (buffers i body min-length)
  "(values start length) of buffer I, checked against BODY."
  (let ((bf (nth i buffers)))
    (unless bf
      (error 'arrow-decode-error :message (format nil "missing IPC buffer ~D" i)))
    (destructuring-bind (start len) bf
      (when (or (< len min-length) (> (+ start len) (length body)))
        (error 'arrow-decode-error
               :message (format nil "IPC buffer ~D (~D octets at ~D) too short or past the body"
                                i len start)))
      (values start len))))

(defun %narrow-offsets (wide spec)
  "64-bit offsets WIDE as a fresh int32 vector; past 2 GiB is refused as
   the C Data import refuses it."
  (let ((offsets (%make-element-vector (length wide) :i32)))
    (dotimes (i (length wide) offsets)
      (let ((o (aref wide i)))
        (unless (typep o '(signed-byte 32))
          (error 'arrow-unsupported-type
                 :feature (if (eq (type-head spec) :utf8) :large-utf8 :large-binary)
                 :message "large utf8 / binary over 2 GiB"))
        (setf (aref offsets i) o)))))

(defun %decode-typed (spec kind n nulls validity buffers body buf-i &optional large)
  "One ARROW-ARRAY of typed storage from the body buffers, by bulk copy.
   LARGE: utf8 / binary with 64-bit offsets."
  (ecase kind
    (:fixed
     (let ((et (%type-element spec)))
       (let ((start (%buffer-range buffers buf-i body (* n (stack-buffer:element-size et)))))
         (%%make-arrow-array :type spec :kind kind :length n :null-count nulls
                             :validity validity
                             :data (%octets-to-elements body start n et)))))
    (:bool
     (let ((start (%buffer-range buffers buf-i body (ceiling n 8))))
       (%%make-arrow-array :type spec :kind kind :length n :null-count nulls
                           :validity validity
                           :data (subseq body start (+ start (ceiling n 8))))))
    (:varlen
     (let* ((ostart (%buffer-range buffers buf-i body (* (if large 8 4) (1+ n))))
            (offsets (if large
                         (%narrow-offsets (%octets-to-elements body ostart (1+ n) :i64) spec)
                         (%octets-to-elements body ostart (1+ n) :i32)))
            (a (aref offsets 0))
            (z (aref offsets n))
            (dstart (%buffer-range buffers (1+ buf-i) body z)))
       (when (or (minusp a) (< z a))
         (error 'arrow-decode-error :message "bad utf8 / binary offsets"))
       (unless (zerop a)
         (dotimes (i (1+ n)) (decf (aref offsets i) a)))
       (%%make-arrow-array :type spec :kind kind :length n :null-count nulls
                           :validity validity :offsets offsets
                           :data (subseq body (+ dstart a) (+ dstart z)))))))

(defun %decode-views (spec n buffers body buf-i valid node-i)
  "Utf8View / BinaryView: buffer BUF-I holds N 16-octet views (length,
   then ≤ 12 inline octets, or a 4-octet prefix, data buffer index and
   offset), the next variadicBufferCounts entry many data buffers follow.
   → (values array node-i next-buf-i)."
  (when (endp *ipc-variadic-counts*)
    (error 'arrow-decode-error :message "view field without a variadicBufferCounts entry"))
  (let* ((nbuf (pop *ipc-variadic-counts*))
         (vstart (%buffer-range buffers buf-i body (* 16 n)))
         (data (loop for k from 1 to nbuf
                     collect (multiple-value-list (%buffer-range buffers (+ buf-i k) body 0))))
         (utf8 (eq (type-head spec) :utf8))
         (out (make-array n)))
    (dotimes (i n)
      (setf (svref out i)
            (if (funcall valid i)
                (let* ((v (+ vstart (* 16 i)))
                       (len (%i32-at body v)))
                  (multiple-value-bind (start end)
                      (if (<= len 12)
                          (values (+ v 4) (+ v 4 len))
                          (let* ((bi (%i32-at body (+ v 8)))
                                 (off (%i32-at body (+ v 12)))
                                 (range (nth bi data)))
                            (unless (and range (<= 0 off) (<= (+ off len) (second range)))
                              (error 'arrow-decode-error
                                     :message (format nil "view ~D: ~D octets at ~D of data buffer ~D out of range"
                                                      i len off bi)))
                            (values (+ (first range) off) (+ (first range) off len))))
                    (when (minusp len)
                      (error 'arrow-decode-error :message (format nil "view ~D: negative length" i)))
                    (if utf8
                        (%utf8-string body :start start :end end)
                        (subseq body start end))))
                :null)))
    (values (make-arrow-array spec out) node-i (+ buf-i 1 nbuf))))

(defun %decode-dictionary-indices (spec nodes buffers body node-i buf-i wire)
  "A dictionary-encoded field: its indices (WIRE's index type) looked up in
   the dictionary WIRE names → (values array of SPEC values, node-i, buf-i)."
  (multiple-value-bind (indices ni bi)
      (%decode-array (%wire-index-type wire) nodes buffers body node-i buf-i)
    (let* ((id (%wire-dict-id wire))
           (dict (or (and *ipc-dictionaries* (gethash id *ipc-dictionaries*))
                     (error 'arrow-decode-error
                            :message (format nil "no DictionaryBatch for dictionary id ~D" id))))
           (n (arrow-array-length indices))
           (out (make-array n)))
      (dotimes (i n)
        (let ((k (array-ref indices i)))
          (setf (svref out i)
                (cond ((eq k :null) :null)
                      ((< -1 k (length dict)) (svref dict k))
                      (t (error 'arrow-decode-error
                                :message (format nil "dictionary ~D index ~D out of range (~D values)"
                                                 id k (length dict))))))))
      (values (make-arrow-array spec out) ni bi))))

(defun %decode-array (spec nodes buffers body node-i buf-i &optional wire)
  "Decode the array of type SPEC at field node NODE-I, buffer BUF-I →
   (values array last-node-i next-buf-i). WIRE: its wire layout, or NIL."
  (when (and wire (%wire-dict-id wire))
    (return-from %decode-array
      (%decode-dictionary-indices spec nodes buffers body node-i buf-i wire)))
  (let* ((node (or (nth node-i nodes)
                   (error 'arrow-decode-error :message (format nil "missing IPC field node ~D" node-i))))
         (n (first node))
         (nulls (second node))
         (head (type-head spec))
         (layout (and wire (%wire-layout wire)))
         (vis (nth buf-i buffers))
         (validity (when (and vis (plusp (second vis)) (plusp nulls))
                     (subseq body (first vis)
                             (+ (first vis) (min (second vis) (ceiling n 8)))))))
    ;; Null has no buffers in IPC, only its field node (#25)
    (when (eq head :null)
      (return-from %decode-array
        (values (make-arrow-array spec (make-array n :initial-element :null))
                node-i buf-i)))
    (incf buf-i)
    (labels ((valid (i)
               (or (null validity)
                   (plusp (logand (aref validity (ash i -3))
                                  (ash 1 (ldb (byte 3 0) i))))))
             (vals (raw)
               (values (make-arrow-array
                        spec
                        (loop for i from 0 below n
                              collect (if (valid i) (aref raw i) :null)))
                       node-i buf-i)))
      (when (eq layout :view)
        (return-from %decode-array
          (%decode-views spec n buffers body buf-i #'valid node-i)))
      (let ((kind (%storage-kind spec)))
        (unless (eq kind :boxed)
          (return-from %decode-array
            (values (%decode-typed spec kind n nulls validity buffers body buf-i
                                   (eq layout :large-varlen))
                    node-i
                    (+ buf-i (if (eq kind :varlen) 2 1))))))
      (case head
        (:decimal
         ;; two's complement little-endian unscaled integers
         (let* ((w (decimal-byte-width spec))
                (off (%buffer-range buffers buf-i body (* w n)))
                (scale (or (decimal-scale spec) 0))
                (raw (make-array n)))
           (incf buf-i)
           (loop for i from 0 below n
                 do (let ((u 0))
                      (loop for k from (1- w) downto 0
                            do (setf u (logior (ash u 8)
                                               (aref body (+ off (* i w) k)))))
                      (when (logbitp (1- (* 8 w)) u)
                        (decf u (ash 1 (* 8 w))))
                      (setf (aref raw i) (decimal-to-rational u scale))))
           (let ((*check-decimal-precision* nil)) (vals raw))))
        (:float16
         (let ((off (%buffer-range buffers buf-i body (* 2 n)))
               (raw (make-array n)))
           (incf buf-i)
           (dotimes (i n)
             (setf (aref raw i)
                   (if (valid i)
                       (%half-to-single (logior (aref body (+ off (* 2 i)))
                                                (ash (aref body (+ off (* 2 i) 1)) 8)))
                       :null)))
           (vals raw)))
        (:fixed-size-binary
         (let* ((bf (nth buf-i buffers))
                (off (first bf))
                (w (or (first (type-args spec)) 16))
                (raw (make-array n)))
           (incf buf-i)
           (loop for i from 0 below n
                 do (setf (aref raw i) (subseq body (+ off (* i w)) (+ off (* (1+ i) w)))))
           (vals raw)))
        (:list
         ;; list / large list: validity, offsets (int32 / int64); fixed-size
         ;; list: validity only, item I is child [I*size, (I+1)*size)
         (let* ((size (and (eq layout :fixed-list) (%wire-arg wire)))
                (off-b (unless size
                         (prog1 (nth buf-i buffers) (incf buf-i)))))
           (multiple-value-bind (child ni bi)
               (%decode-array (or (first (type-args spec)) :null)
                              nodes buffers body (1+ node-i) buf-i (%wire-child wire 0))
             (let ((raw (make-array n))
                   (cvals (arrow-array-values child)))
               (flet ((bound (i)
                        (cond (size (* i size))
                              ((eq layout :large-list) (%i64-at body (+ (first off-b) (* i 8))))
                              (t (%i32-at body (+ (first off-b) (* i 4)))))))
                 (loop for i from 0 below n
                       for a = (bound i)
                       for z = (bound (1+ i))
                       do (unless (<= 0 a z (length cvals))
                            (error 'arrow-decode-error
                                   :message (format nil "bad list offsets ~D..~D for ~D child values"
                                                    a z (length cvals))))
                          (setf (aref raw i) (subseq cvals a z))))
               (values (make-arrow-array spec
                                         (loop for i from 0 below n
                                               collect (if (valid i) (aref raw i) :null)))
                       ni bi)))))
        (:map
         (let* ((off-b (nth buf-i buffers))
                (kt (or (first (type-args spec)) :utf8))
                (vt (or (second (type-args spec)) :null))
                (struct-spec (list :struct
                                   (make-arrow-field :name "key" :nullable nil :type kt)
                                   (make-arrow-field :name "value" :type vt))))
           (incf buf-i)
           (multiple-value-bind (child ni bi)
               (%decode-array struct-spec nodes buffers body (1+ node-i) buf-i (%wire-child wire 0))
             (let ((raw (make-array n))
                   (cvals (arrow-array-values child)))
               (loop for i from 0 below n
                     for a = (%i32-at body (+ (first off-b) (* i 4)))
                     for z = (%i32-at body (+ (first off-b) (* (1+ i) 4)))
                     do (setf (aref raw i)
                              (let ((ht (make-hash-table :test #'equal)))
                                (loop for j from a below z
                                      for e = (svref cvals j)
                                      do (setf (gethash (%row-get e "key") ht)
                                               (%row-get e "value")))
                                ht)))
               (values (make-arrow-array spec
                                         (loop for i from 0 below n
                                               collect (if (valid i) (aref raw i) :null)))
                       ni bi)))))
        (:struct
         (let ((fields (type-args spec))
               (ni node-i)
               (bi buf-i)
               (child-arrs '()))
           (loop for f in fields
                 for k from 0
                 do (multiple-value-bind (ch n2 b2)
                        (%decode-array (arrow-field-type f) nodes buffers body (1+ ni) bi
                                       (%wire-child wire k))
                      (push ch child-arrs)
                      (setf ni n2 bi b2)))
           (setf child-arrs (nreverse child-arrs))
           (let ((raw (make-array n)))
             (loop for i from 0 below n
                   do (let ((ht (make-hash-table :test #'equal)))
                        (loop for f in fields
                              for ch in child-arrs
                              do (setf (gethash (arrow-field-name f) ht)
                                       (array-ref ch i)))
                        (setf (aref raw i) ht)))
             (values (make-arrow-array spec
                                       (loop for i from 0 below n
                                             collect (if (valid i) (aref raw i) :null)))
                     ni bi))))
        (t
         (let ((bf (nth buf-i buffers)))
           (when bf (incf buf-i))
           (values (make-arrow-array spec (make-array n :initial-element :null))
                   node-i buf-i)))))))

(defun %batch-columns (meta rb body body-start specs wires)
  "Decode the columns SPECS (wire layouts WIRES) of the RecordBatch table RB
   in META, whose body starts at BODY-START of BODY."
  (let* ((node-ptrs (fb-struct-vector meta rb 1 16))
         (buf-ptrs (fb-struct-vector meta rb 2 16))
         (nodes (mapcar (lambda (p)
                          (list (%i64le meta p) (%i64le meta (+ p 8))))
                        (or node-ptrs '())))
         (buffers (mapcar (lambda (p)
                            (list (+ body-start (%i64le meta p)) (%i64le meta (+ p 8))))
                          (or buf-ptrs '())))
         (*ipc-variadic-counts* (mapcar (lambda (p) (%i64le meta p))
                                        (fb-struct-vector meta rb 4 8)))
         (node-i 0)
         (buf-i 0)
         (cols '()))
    (when (fb-indirect meta rb 3)
      (error 'arrow-unsupported-type :feature :ipc-compression
                                     :message "IPC decode: compressed record batch body"))
    (loop for spec in specs
          for k from 0
          do (multiple-value-bind (arr ni bi)
                 (%decode-array spec nodes buffers body node-i buf-i (nth k wires))
               (push arr cols)
               (setf node-i (1+ ni) buf-i bi)))
    (nreverse cols)))

(defun %read-record-batch (meta body schema &optional (body-start 0) wires)
  "Decode the record batch in META whose body starts at BODY-START of BODY.
   WIRES: the schema's wire layouts (%READ-SCHEMA); dictionary-encoded
   fields look their dictionaries up in *IPC-DICTIONARIES*."
  (let* ((root (fb-root meta))
         (hdr-id (fb-u8-field meta root 1 0))
         (hdr (fb-indirect meta root 2)))
    (unless (= hdr-id 3)
      (return-from %read-record-batch nil))
    (let ((body (if (typep body 'octets) body (coerce body 'octets))))
      (make-record-batch schema
                         (%batch-columns meta hdr body body-start
                                         (mapcar #'arrow-field-type (arrow-schema-fields schema))
                                         wires)))))

;;; Reading a message sequence: the schema, its wire layouts and
;;; dictionary-encoded fields, and the dictionaries read so far (id →
;;; simple-vector of values). DictionaryBatch messages come before the
;;; record batches that use them (stream order; an IPC file writes its
;;; dictionaries first, and its footer blocks list the same messages).

(defstruct (%ipc-reader (:constructor %make-ipc-reader ()))
  schema wires dictionary-fields (dictionaries (make-hash-table)))

(defun %read-dictionary-batch (reader meta hdr body body-start)
  "Store (or, isDelta, extend) the dictionary of the DictionaryBatch HDR."
  (let* ((id (fb-i64-field meta hdr 0 0))
         (rb (or (fb-indirect meta hdr 1)
                 (error 'arrow-decode-error :message "DictionaryBatch without data")))
         (delta (fb-bool-field meta hdr 2 nil))
         (entry (or (assoc id (%ipc-reader-dictionary-fields reader))
                    (error 'arrow-decode-error
                           :message (format nil "DictionaryBatch id ~D matches no schema field" id))))
         (*ipc-dictionaries* (%ipc-reader-dictionaries reader))
         (column (first (%batch-columns meta rb body body-start
                                        (list (second entry)) (list (cddr entry)))))
         (vals (arrow-array-values column))
         (table (%ipc-reader-dictionaries reader))
         (old (gethash id table)))
    (setf (gethash id table)
          (if (and delta old)
              (concatenate 'simple-vector old vals)
              (copy-seq vals)))))

(defun %ipc-read-message (reader meta body body-start)
  "Apply one IPC message to READER: a Schema sets it, a DictionaryBatch
   updates its dictionaries; a RecordBatch → the decoded batch."
  (let* ((root (fb-root meta))
         (hdr-id (fb-u8-field meta root 1 0))
         (hdr (fb-indirect meta root 2))
         (body (if (typep body 'octets) body (coerce body 'octets))))
    (case hdr-id
      (1 (multiple-value-bind (schema wires dictionary-fields) (%read-schema meta hdr)
           (setf (%ipc-reader-schema reader) schema
                 (%ipc-reader-wires reader) wires
                 (%ipc-reader-dictionary-fields reader) dictionary-fields)
           (clrhash (%ipc-reader-dictionaries reader))
           nil))
      (2 (unless (%ipc-reader-schema reader)
           (error 'arrow-decode-error :message "IPC DictionaryBatch before the schema"))
       (%read-dictionary-batch reader meta hdr body body-start)
       nil)
      (3 (when (%ipc-reader-schema reader)
           (let ((*ipc-dictionaries* (%ipc-reader-dictionaries reader)))
             (%read-record-batch meta body (%ipc-reader-schema reader) body-start
                                 (%ipc-reader-wires reader)))))
      (t nil))))

(defun %parse-messages (octets &key (start 0) (end (length octets)))
  "Encapsulated messages of OCTETS[START, END) → (values schema batches).
   Bodies are read in place: no per-message copy."
  (let ((octets (if (typep octets 'octets) octets (coerce octets 'octets)))
        (pos start)
        (reader (%make-ipc-reader))
        (batches '()))
    (loop while (<= (+ pos 8) end)
          do (let ((cont (%u32le octets pos))
                   (mlen (%u32le octets (+ pos 4))))
               (cond
                 ((/= cont +ipc-continuation+)
                  (return))
                 ((zerop mlen)
                  (return))
                 (t
                  (when (> (+ pos 8 mlen) end)
                    (error 'arrow-decode-error :message "truncated IPC message metadata"))
                  (let* ((meta (subseq octets (+ pos 8) (+ pos 8 mlen)))
                         (body-len (fb-i64-field meta (fb-root meta) 3 0))
                         (body-off (+ pos 8 (%pad8 mlen))))
                    (when (> (+ body-off body-len) end)
                      (error 'arrow-decode-error :message "truncated IPC message body"))
                    (let ((batch (%ipc-read-message reader meta octets body-off)))
                      (when batch (push batch batches)))
                    (setf pos (+ body-off (%pad8 body-len))))))))
    (values (%ipc-reader-schema reader) (nreverse batches))))

;;; An IPC file is read through its footer, as the format asks: the
;;; schema is the footer's, and the dictionaries and record batches are the
;;; messages its blocks point at. The stream part before the footer is not
;;; scanned: polars writes its leading Schema message with no prefix (#31).

(defun %ipc-file-footer (octets)
  "The Footer flatbuffer of the IPC file OCTETS: magic, stream part, footer,
   footer length (int32), magic."
  (let* ((n (length octets))
         (flen (if (>= n 18) (%i32le octets (- n 10)) 0))
         (start (- n 10 flen)))
    (unless (and (plusp flen)
                 (>= start 8)
                 (equalp (subseq octets (- n 6)) +arrow-magic+))
      (error 'arrow-decode-error :message "IPC file footer missing or truncated"))
    (subseq octets start (- n 10))))

(defun %ipc-file-blocks (footer slot)
  "Footer SLOT (2 dictionaries, 3 recordBatches) → list of
   (offset metadata-length body-length)."
  (mapcar (lambda (p)
            (list (%i64le footer p) (%i32le footer (+ p 8)) (%i64le footer (+ p 16))))
          (or (fb-struct-vector footer (fb-root footer) slot 24) '())))

(defun %ipc-read-block (reader octets file-block header-type)
  "Apply the message at FILE-BLOCK to READER (%IPC-READ-MESSAGE); its
   header must be HEADER-TYPE (2 DictionaryBatch, 3 RecordBatch). The
   message prefix is the continuation marker and the length, or the
   length alone (pre-1.0 files); metadata-length covers prefix and padding."
  (destructuring-bind (offset meta-len body-len) file-block
    (unless (and (>= offset 8) (>= meta-len 8) (>= body-len 0)
                 (<= (+ offset meta-len body-len) (length octets)))
      (error 'arrow-decode-error :message "IPC file block out of range"))
    (let* ((legacy (/= (%u32le octets offset) +ipc-continuation+))
           (fb-start (+ offset (if legacy 4 8)))
           (fb-end (+ fb-start (%u32le octets (if legacy offset (+ offset 4))))))
      (unless (<= fb-end (+ offset meta-len))
        (error 'arrow-decode-error :message "IPC file block metadata overruns its length"))
      (let* ((meta (subseq octets fb-start fb-end))
             (msg-type (fb-u8-field meta (fb-root meta) 1 0)))
        (unless (= header-type msg-type)
          (error 'arrow-decode-error
                 :message (format nil "IPC file block at ~D: message type ~D, expected ~D"
                                  offset msg-type header-type)))
        (%ipc-read-message reader meta octets (+ offset meta-len))))))

(defun %decode-ipc-file (octets)
  "IPC file OCTETS → table, read through the footer."
  (let* ((footer (%ipc-file-footer octets))
         (schema-table (or (fb-indirect footer (fb-root footer) 1)
                           (error 'arrow-decode-error :message "IPC file missing schema")))
         (reader (%make-ipc-reader)))
    (multiple-value-bind (schema wires dictionary-fields) (%read-schema footer schema-table)
      (setf (%ipc-reader-schema reader) schema
            (%ipc-reader-wires reader) wires
            (%ipc-reader-dictionary-fields reader) dictionary-fields))
    (dolist (blk (%ipc-file-blocks footer 2))
      (%ipc-read-block reader octets blk 2))
    (%make-table :schema (%ipc-reader-schema reader)
                 :batches (loop for blk in (%ipc-file-blocks footer 3)
                                collect (%ipc-read-block reader octets blk 3)))))

(defun decode-ipc (octets)
  (when (< (length octets) 6)
    (error 'arrow-decode-error :message "truncated IPC"))
  (let ((octets (if (typep octets 'octets) octets (coerce octets 'octets))))
    (if (and (>= (length octets) 8)
             (equalp (subseq octets 0 6) +arrow-magic+))
        (%decode-ipc-file octets)
        (multiple-value-bind (schema batches) (%parse-messages octets)
          (unless schema
            (error 'arrow-decode-error :message "IPC stream missing schema"))
          (%make-table :schema schema :batches batches)))))

(defun encode-ipc (table &key (format :file) key-value-metadata)
  "FORMAT :FILE or :STREAM. KEY-VALUE-METADATA goes into the footer of a file;
a stream has none."
  (ecase format
    (:file (encode-ipc-file table key-value-metadata))
    (:stream (when key-value-metadata
               (error 'arrow-encode-error
                      :message "an IPC stream has no file metadata; use the schema's"))
             (encode-ipc-stream table))))

(defun ipc-key-value-metadata (octets)
  "The footer metadata of the IPC file OCTETS as (key . value) conses; no data is decoded."
  (let ((footer (%ipc-file-footer octets)))
    (%read-metadata footer (fb-root footer) 4)))
