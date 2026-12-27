(in-package #:arrow-protocol)

;;; Dremel shred / unshred for Parquet LIST / MAP / STRUCT.

(defstruct (pq-node (:constructor %make-pq-node))
  name
  type                ; physical parquet type keyword or nil for group
  repetition          ; :required :optional :repeated
  converted           ; converted-type keyword or nil
  logical             ; logical-type plist or nil
  children
  max-def
  max-rep
  path
  type-length
  precision
  scale
  arrow-type          ; the Arrow type the column is stored as
  source-type)        ; the Arrow type of the values written, when it differs

(defun %bump-def (rep max-def)
  (if (eq rep :required) max-def (1+ max-def)))

(defun %bump-rep (rep max-rep)
  (if (eq rep :repeated) (1+ max-rep) max-rep))

(defun %annotate-levels (node parent-def parent-rep path)
  (let ((max-def (%bump-def (pq-node-repetition node) parent-def))
        (max-rep (%bump-rep (pq-node-repetition node) parent-rep)))
    (setf (pq-node-max-def node) max-def
          (pq-node-max-rep node) max-rep
          (pq-node-path node) (append path (list (pq-node-name node))))
    (dolist (ch (pq-node-children node))
      (%annotate-levels ch max-def max-rep (pq-node-path node)))
    node))

(defun %parquet-storage-type (spec)
  "The Arrow type a column of SPEC is stored as in Parquet, which has no
   time32 seconds, timestamp seconds or date64 (as Arrow C++ does: times
   and timestamps in seconds become milliseconds, date64 becomes date32).
   ARROW:schema keeps SPEC; the reader converts back."
  (let ((args (type-args spec)))
    (case (type-head spec)
      (:time32 (if (eq (first args) :s) '(:time32 :ms) spec))
      (:timestamp (if (eq (first args) :s) (list* :timestamp :ms (rest args)) spec))
      (:date64 :date32)
      (t spec))))

(defun %temporal-convert (value from to)
  "VALUE of temporal type FROM as a value of TO (same kind, another unit), or
   VALUE when the two store the same numbers."
  (if (eq value :null)
      value
      (let ((f (%temporal-scale from)) (g (%temporal-scale to)))
        (if (and f g (/= f g))
            (let ((x (/ (* value f) g)))
              (if (integerp x)
                  x
                  (error 'arrow-type-error
                         :message (format nil "~S ~S is not a whole ~S" value from to))))
            value))))

(defun %temporal-scale (spec)
  "Nanoseconds per unit of temporal SPEC, or NIL."
  (let ((unit-ns '((:s . 1000000000) (:ms . 1000000) (:us . 1000) (:ns . 1))))
    (case (type-head spec)
      (:date32 86400000000000)
      (:date64 1000000)
      ((:time32 :time64 :timestamp :duration)
       (cdr (assoc (first (type-args spec)) unit-ns)))
      (t nil))))

(defun %physical-for-arrow (spec)
  (let ((head (type-head spec)))
    (case head
      (:bool :boolean)
      ((:int8 :int16 :int32 :uint8 :uint16 :uint32 :date32 :time32) :int32)
      ((:int64 :uint64 :date64 :time64 :timestamp :duration) :int64)
      (:float32 :float)
      (:float64 :double)
      ((:utf8 :binary) :byte-array)
      (:decimal
       (let ((p (or (decimal-precision spec) 38)))
         (cond ((<= p 9) :int32)
               ((<= p 18) :int64)
               (t :fixed-len-byte-array))))
      ((:fixed-size-binary :float16) :fixed-len-byte-array)
      (:null :int32)
      (t nil))))

(defun %converted-for-arrow (spec)
  (let ((head (type-head spec)))
    (case head
      (:utf8 :utf8)
      (:date32 :date)
      (:time32 :time-millis)
      (:time64 :time-micros)
      (:timestamp
       (case (or (first (type-args spec)) :us)
         (:ms :timestamp-millis)
         (:us :timestamp-micros)
         (t nil)))
      ((:int8) :int-8) ((:int16) :int-16) ((:int32) :int-32) ((:int64) :int-64)
      ((:uint8) :uint-8) ((:uint16) :uint-16) ((:uint32) :uint-32) ((:uint64) :uint-64)
      (:decimal :decimal)
      (:list :list)
      (:map :map)
      (t nil))))

(defun arrow-field-to-pq-node (field &key (repetition :optional))
  (let* ((spec (arrow-field-type field))
         (head (type-head spec))
         (rep (if (eq repetition :repeated)
                  :repeated
                  (if (arrow-field-nullable field) :optional :required))))
    (declare (ignore rep))
    (case head
      (:list
       (let* ((inner (or (first (type-args spec)) :null))
              (elem (make-arrow-field :name "element" :type inner))
              (list-group (%make-pq-node
                           :name "list" :repetition :repeated
                           :children (list (arrow-field-to-pq-node elem))))
              (node (%make-pq-node
                     :name (arrow-field-name field)
                     :repetition (if (arrow-field-nullable field) :optional :required)
                     :converted :list :logical '(:list)
                     :children (list list-group)
                     :arrow-type spec)))
         node))
      (:map
       (let* ((kt (or (first (type-args spec)) :utf8))
              (vt (or (second (type-args spec)) :null))
              (key (arrow-field-to-pq-node
                    (make-arrow-field :name "key" :type kt :nullable nil)
                    :repetition :required))
              (val (arrow-field-to-pq-node
                    (make-arrow-field :name "value" :type vt)))
              (kv (%make-pq-node :name "key_value" :repetition :repeated
                                 :converted :map-key-value
                                 :children (list key val)))
              (node (%make-pq-node
                     :name (arrow-field-name field)
                     :repetition (if (arrow-field-nullable field) :optional :required)
                     :converted :map :logical '(:map)
                     :children (list kv)
                     :arrow-type spec)))
         node))
      (:struct
       (%make-pq-node
        :name (arrow-field-name field)
        :repetition (if (arrow-field-nullable field) :optional :required)
        :children (mapcar #'arrow-field-to-pq-node (type-args spec))
        :arrow-type spec))
      (t
       (unless (%physical-for-arrow (%parquet-storage-type spec))
         (error 'arrow-unsupported-type :feature head :message "Parquet encode"))
       (let* ((source spec)
              (spec (%parquet-storage-type spec))
              (node (%make-pq-node
                    :name (arrow-field-name field)
                    :type (%physical-for-arrow spec)
                    :repetition (if (arrow-field-nullable field) :optional :required)
                    :converted (%converted-for-arrow spec)
                    :arrow-type spec
                    :source-type (unless (equal source spec) source)
                    :type-length (case head
                                   (:decimal
                                    (let ((p (or (decimal-precision spec) 38)))
                                      (when (> p 18) (if (<= p 38) 16 32))))
                                   (:fixed-size-binary (or (first (type-args spec)) 16))
                                   (:float16 2))
                    :precision (when (eq head :decimal) (decimal-precision spec))
                    :scale (when (eq head :decimal) (decimal-scale spec)))))
         node)))))

(defun arrow-schema-to-pq-tree (schema)
  (let ((root (%make-pq-node
               :name "schema" :repetition :required
               :children (mapcar #'arrow-field-to-pq-node (arrow-schema-fields schema)))))
    (%annotate-levels root 0 0 nil)
    root))

(defun pq-leaves (node)
  (if (pq-node-children node)
      (mapcan #'pq-leaves (pq-node-children node))
      (list node)))

(defun %as-seq (v)
  (cond
    ((eq v :null) nil)
    ((vectorp v) v)
    ((listp v) v)
    (t (list v))))

(defun shred-array (array node)
  "→ (values alist-of (leaf . (values defs reps))) for this subtree.
   Actually returns a hash path-string → (list values defs reps)."
  (let ((out (make-hash-table :test #'equal)))
    (%shred-into array node out)
    out))

(defun %path-key (node)
  (format nil "~{~A~^.~}" (pq-node-path node)))

(defun %ensure-leaf (table node)
  (or (gethash (%path-key node) table)
      (setf (gethash (%path-key node) table)
            (list (make-array 0 :adjustable t :fill-pointer 0)
                  (make-array 0 :adjustable t :fill-pointer 0)
                  (make-array 0 :adjustable t :fill-pointer 0)))))

(defun %push-leaf (slot value def rep)
  (vector-push-extend value (first slot))
  (vector-push-extend def (second slot))
  (vector-push-extend rep (third slot)))

(defun %shred-null-branch (node table parent-def parent-rep)
  (if (null (pq-node-children node))
      (%push-leaf (%ensure-leaf table node) :null parent-def parent-rep)
      (dolist (ch (pq-node-children node))
        (%shred-null-branch ch table parent-def parent-rep))))

(defun %shred-into (array node table)
  (let ((n (arrow-array-length array)))
    (if (and (eq (arrow-array-kind array) :varlen) (null (pq-node-children node)))
        ;; flat utf8 / binary leaf: octet slices, no string round trip
        (let ((slot (%ensure-leaf table node))
              (max-def (pq-node-max-def node)))
          (dotimes (i n)
            (multiple-value-bind (octets start end) (array-value-octets array i)
              (if octets
                  (%push-leaf slot (subseq octets start end) max-def 0)
                  (%push-leaf slot :null 0 0)))))
        (loop for i from 0 below n
              do (%shred-value (array-ref array i) node table 0 0)))))

(defun %shred-value (value node table parent-def parent-rep)
  (let ((max-def (pq-node-max-def node))
        (rep (pq-node-repetition node)))
    (cond
      ((eq value :null)
       (%shred-null-branch node table parent-def parent-rep))
      ((pq-node-children node)
       (case (pq-node-converted node)
         (:list
          (let* ((list-group (first (pq-node-children node)))
                 (elem (first (pq-node-children list-group)))
                 (seq (%as-seq value)))
            (if (zerop (length seq))
                (%shred-null-branch list-group table max-def parent-rep)
                (loop for j from 0 below (length seq)
                      for e = (elt seq j)
                      for r = (if (zerop j) parent-rep (pq-node-max-rep list-group))
                      do (%shred-value e elem table (pq-node-max-def list-group) r)))))
         (:map
          (let* ((kv (first (pq-node-children node)))
                 (key-n (first (pq-node-children kv)))
                 (val-n (second (pq-node-children kv)))
                 (pairs (if (hash-table-p value)
                            (let ((acc '()))
                              (maphash (lambda (k v) (push (cons k v) acc)) value)
                              (nreverse acc))
                            (coerce value 'list))))
            (if (null pairs)
                (%shred-null-branch kv table max-def parent-rep)
                (loop for j from 0
                      for pair in pairs
                      for r = (if (zerop j) parent-rep (pq-node-max-rep kv))
                      do (%shred-value (car pair) key-n table (pq-node-max-def kv) r)
                         (%shred-value (if (consp (cdr pair)) (cdr pair) (cdr pair))
                                       val-n table (pq-node-max-def kv) r)))))
         (t
          ;; struct
          (dolist (ch (pq-node-children node))
            (let ((child-v (if (eq value :null)
                               :null
                               (%row-get value (pq-node-name ch)))))
              (%shred-value child-v ch table max-def parent-rep))))))
      (t
       (%push-leaf (%ensure-leaf table node) (%leaf-physical-value value node)
                   max-def parent-rep)))))

(defun %leaf-physical-value (value node)
  "VALUE as its Parquet leaf stores it: a decimal's unscaled integer, a
   time or timestamp in seconds in milliseconds, a date64 in days."
  (let ((type (pq-node-arrow-type node))
        (source (pq-node-source-type node)))
    (cond ((eq value :null) value)
          ((and (consp type) (eq (type-head type) :decimal))
           (%decimal-wire-unscaled value type (%flba-width type)))
          (source (let ((x (/ (* value (%temporal-scale source)) (%temporal-scale type))))
                    (if (integerp x) x (floor x))))
          (t value))))

(defun unshred-leaf (node values defs reps)
  "Reconstruct an arrow-array for a single flat leaf (no children)."
  (declare (ignore reps))
  (let* ((n (length values))
         (type (or (pq-node-arrow-type node) :null))
         ;; uint32 / uint64 travel as Parquet INT32 / INT64 (two's complement)
         (unsigned-bits (case (type-head type) (:uint32 32) (:uint64 64)))
         ;; decimals travel as their unscaled integer
         (scale (when (eq (type-head type) :decimal) (or (decimal-scale type) 0)))
         (b (make-column-builder type n))
         (*check-decimal-precision* nil))
    (loop for i from 0 below n
          for v = (aref values i)
          for d = (aref defs i)
          do (column-builder-push
              b (cond ((< d (pq-node-max-def node)) :null)
                      ((and unsigned-bits (integerp v)) (ldb (byte unsigned-bits 0) v))
                      ((and scale (integerp v)) (decimal-to-rational v scale))
                      (t v))))
    (column-builder-finish b)))

(defun unshred-column (node values defs reps)
  "Unshred one leaf or a nested subtree. VALUES/DEFS/REPS are parallel
   only at the leaves; for groups, VALUES is a hash of child results."
  (if (null (pq-node-children node))
      (unshred-leaf node values defs reps)
      (error 'arrow-decode-error :message "use unshred-tree for groups")))

(defun unshred-tree (root leaf-table)
  "LEAF-TABLE maps path-key → (values defs reps). → list of arrow-arrays
   for each top-level field of ROOT."
  (mapcar (lambda (ch) (%unshred-node ch leaf-table))
          (pq-node-children root)))

(defun %leaf-slot (node table)
  (or (gethash (%path-key node) table)
      (list #() #() #())))

(defun %unshred-node (node table)
  (if (null (pq-node-children node))
      (destructuring-bind (vals defs reps) (%leaf-slot node table)
        (unshred-leaf node vals defs reps))
      (%assemble-nested node table)))

;;; Record assembly (Dremel), #18. Each leaf under a nested field keeps a
;;; cursor into its (values defs reps) stream. A value is read top-down: the
;;; first leaf's definition level says whether the node is null or an empty
;;; list / map, and its repetition level says whether the next slot is one
;;; more element of the list being read (rep >= that list's max-rep) or
;;; belongs to an outer one. A null or empty node takes exactly one slot from
;;; every leaf under it. Lists nested in lists, maps or structs come out
;;; right; before, inner arrays were indexed per outer row.

(defstruct (%leaf-cursor (:constructor %make-leaf-cursor (array defs reps)))
  array defs reps (pos 0))

(defun %assemble-nested (node table)
  "The arrow-array of the nested field NODE (list, map or struct)."
  (let ((cursors (make-hash-table :test #'eq))
        (firsts (make-hash-table :test #'eq)))
    (dolist (leaf (pq-leaves node))
      (destructuring-bind (vals defs reps) (%leaf-slot leaf table)
        (setf (gethash leaf cursors)
              (%make-leaf-cursor (unshred-leaf leaf vals defs reps) defs reps))))
    (labels ((first-cursor (n)
               (gethash (or (gethash n firsts)
                            (setf (gethash n firsts) (first (pq-leaves n))))
                        cursors))
             (peek-def (n)
               (let ((c (first-cursor n)))
                 (aref (%leaf-cursor-defs c) (%leaf-cursor-pos c))))
             (more-p (n max-rep)
               ;; the next slot of N's first leaf continues the repeated
               ;; group whose max-rep is MAX-REP
               (let ((c (first-cursor n)))
                 (and (< (%leaf-cursor-pos c) (length (%leaf-cursor-reps c)))
                      (>= (aref (%leaf-cursor-reps c) (%leaf-cursor-pos c)) max-rep))))
             (skip (n)
               ;; N is null or empty here: one slot from each leaf under it
               (dolist (leaf (pq-leaves n))
                 (incf (%leaf-cursor-pos (gethash leaf cursors)))))
             (leaf-value (n)
               (let* ((c (gethash n cursors))
                      (i (%leaf-cursor-pos c)))
                 (incf (%leaf-cursor-pos c))
                 (if (< (aref (%leaf-cursor-defs c) i) (pq-node-max-def n))
                     :null
                     (array-ref (%leaf-cursor-array c) i))))
             (value (n)
               (cond
                 ((null (pq-node-children n)) (leaf-value n))
                 ((and (not (eq (pq-node-repetition n) :required))
                       (< (peek-def n) (pq-node-max-def n)))
                  (skip n)
                  :null)
                 ((eq (pq-node-converted n) :list) (list-value n))
                 ((eq (pq-node-converted n) :map) (map-value n))
                 (t (struct-value n))))
             (list-value (n)
               (let* ((group (first (pq-node-children n)))
                      ;; 3-level: LIST → repeated list → element;
                      ;; 2-level (Spark): LIST → repeated element
                      (elem (or (first (pq-node-children group)) group))
                      (max-rep (pq-node-max-rep group)))
                 (if (<= (peek-def n) (pq-node-max-def n))
                     (progn (skip n) #())
                     (let ((items (make-array 0 :adjustable t :fill-pointer 0)))
                       (loop do (vector-push-extend (if (eq elem group)
                                                        (element-of-group group)
                                                        (value elem))
                                                    items)
                             while (more-p n max-rep))
                       (coerce items 'simple-vector)))))
             (element-of-group (group)
               ;; a 2-level list's repeated element itself
               (if (null (pq-node-children group))
                   (leaf-value group)
                   (struct-value group)))
             (map-value (n)
               (let* ((kv (first (pq-node-children n)))
                      (key-n (first (pq-node-children kv)))
                      (val-n (second (pq-node-children kv)))
                      (max-rep (pq-node-max-rep kv))
                      (ht (make-hash-table :test #'equal)))
                 (if (<= (peek-def n) (pq-node-max-def n))
                     (skip n)
                     (loop do (let* ((k (value key-n))
                                     (v (if val-n (value val-n) :null)))
                                (setf (gethash k ht) v))
                           while (more-p n max-rep)))
                 ht))
             (struct-value (n)
               (let ((ht (make-hash-table :test #'equal)))
                 (dolist (ch (pq-node-children n) ht)
                   (setf (gethash (pq-node-name ch) ht) (value ch))))))
      (let* ((first-reps (%leaf-cursor-reps (first-cursor node)))
             (rows (count 0 first-reps))
             (values (loop repeat rows collect (value node))))
        (make-arrow-array (or (pq-node-arrow-type node) (%nested-arrow-type node))
                          values)))))

(defun %nested-arrow-type (node)
  "The Arrow type of NODE from the Parquet tree alone (no ARROW:schema)."
  (if (null (pq-node-children node))
      (or (pq-node-arrow-type node) :null)
      (or (pq-node-arrow-type node)
          (case (pq-node-converted node)
            (:list (let ((group (first (pq-node-children node))))
                     (list :list (%nested-arrow-type
                                  (or (first (pq-node-children group)) group)))))
            (:map (let ((kv (first (pq-node-children node))))
                    (list :map
                          (%nested-arrow-type (first (pq-node-children kv)))
                          (if (second (pq-node-children kv))
                              (%nested-arrow-type (second (pq-node-children kv)))
                              :null))))
            (t (cons :struct
                     (mapcar (lambda (ch)
                               (make-arrow-field :name (pq-node-name ch)
                                                 :type (%nested-arrow-type ch)))
                             (pq-node-children node))))))))

(defun pq-schema-elements (root)
  "Depth-first SchemaElement list for Thrift FileMetaData (root first)."
  (let ((acc '()))
    (labels ((walk (n)
               (push n acc)
               (dolist (ch (pq-node-children n)) (walk ch))))
      (walk root))
    (nreverse acc)))
