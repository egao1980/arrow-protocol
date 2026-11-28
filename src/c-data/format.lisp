(in-package #:arrow-protocol/c-data)

;;; Format strings ⇄ arrow-protocol type specs, and C-FIELD: one schema node
;;; as Lisp sees it — the arrow-protocol type plus the physical LAYOUT its
;;; C array uses (which can differ: large offsets, string views, decimal
;;; widths, dictionaries).
;;;
;;; Layouts: :NULL, :FIXED (ARG = buffer-protocol element type), :BOOL,
;;; :VARLEN, :LARGE-VARLEN, :VIEW, :DECIMAL (ARG = octets per value),
;;; :FIXED-BINARY (ARG = width), :FLOAT16, :LIST, :LARGE-LIST,
;;; :FIXED-LIST (ARG = list size), :STRUCT, :MAP.

(defstruct (c-field (:constructor %make-c-field))
  name type (nullable t) metadata layout arg children dictionary)

(defun %unsupported (format what)
  (error 'arrow:arrow-unsupported-type :feature format
                                       :message (format nil "C Data format ~S (~A)" format what)))

(defun %parse-int (format string)
  (or (parse-integer string :junk-allowed t)
      (error 'arrow-c-data-error :message (format nil "bad format string ~S" format))))

(defun %time-unit (format char)
  (case char (#\s :s) (#\m :ms) (#\u :us) (#\n :ns)
    (t (error 'arrow-c-data-error :message (format nil "bad time unit in ~S" format)))))

(defun %parse-format (format)
  "(values type layout arg) for FORMAT. Nested types come back as their head
   (:LIST, :STRUCT, :MAP); their children are separate schemas."
  (let ((n (length format)))
    (flet ((leaf (type et) (values type :fixed et))
           (prefixp (p) (and (>= n (length p)) (string= p format :end2 (length p)))))
      (cond
        ((= n 1)
         (case (char format 0)
           (#\n (values :null :null nil))
           (#\b (values :bool :bool nil))
           (#\c (leaf :int8 :i8)) (#\C (leaf :uint8 :u8))
           (#\s (leaf :int16 :i16)) (#\S (leaf :uint16 :u16))
           (#\i (leaf :int32 :i32)) (#\I (leaf :uint32 :u32))
           (#\l (leaf :int64 :i64)) (#\L (leaf :uint64 :u64))
           (#\e (values :float16 :float16 nil))
           (#\f (leaf :float32 :f32)) (#\g (leaf :float64 :f64))
           (#\z (values :binary :varlen nil)) (#\u (values :utf8 :varlen nil))
           (#\Z (values :binary :large-varlen nil)) (#\U (values :utf8 :large-varlen nil))
           (t (%unsupported format "unknown"))))
        ((string= format "vu") (values :utf8 :view nil))
        ((string= format "vz") (values :binary :view nil))
        ((prefixp "d:")
         (let* ((parts (uiop:split-string (subseq format 2) :separator ","))
                (p (%parse-int format (first parts)))
                (s (%parse-int format (second parts)))
                (bits (if (third parts) (%parse-int format (third parts)) 128)))
           (unless (member bits '(32 64 128 256))
             (%unsupported format "decimal bit width"))
           (values (arrow:normalize-arrow-type (list :decimal p s bits)) :decimal (/ bits 8))))
        ((prefixp "w:")
         (let ((w (%parse-int format (subseq format 2))))
           (values (list :fixed-size-binary w) :fixed-binary w)))
        ((string= format "tdD") (leaf :date32 :i32))
        ((string= format "tdm") (leaf :date64 :i64))
        ((and (= n 3) (prefixp "tt"))
         (let ((unit (%time-unit format (char format 2))))
           (if (member unit '(:s :ms))
               (leaf (list :time32 unit) :i32)
               (leaf (list :time64 unit) :i64))))
        ((and (>= n 4) (prefixp "ts") (char= (char format 3) #\:))
         (let ((unit (%time-unit format (char format 2)))
               (tz (subseq format 4)))
           (leaf (if (plusp (length tz)) (list :timestamp unit tz) (list :timestamp unit)) :i64)))
        ((and (= n 3) (prefixp "tD"))
         (leaf (list :duration (%time-unit format (char format 2))) :i64))
        ((prefixp "ti") (%unsupported format "interval"))
        ((string= format "+l") (values :list :list nil))
        ((string= format "+L") (values :list :large-list nil))
        ((prefixp "+w:") (values :list :fixed-list (%parse-int format (subseq format 3))))
        ((string= format "+s") (values :struct :struct nil))
        ((string= format "+m") (values :map :map nil))
        ((prefixp "+u") (%unsupported format "union"))
        ((string= format "+r") (%unsupported format "run-end encoded"))
        ((prefixp "+v") (%unsupported format "list view"))
        (t (%unsupported format "unknown"))))))

(defun format-to-type (format)
  "The arrow-protocol type spec for C Data FORMAT (nested types: just the head)."
  (values (%parse-format format)))

(defun %unit-char (unit)
  (ecase unit (:s #\s) (:ms #\m) (:us #\u) (:ns #\n)))

(defun type-to-format (type)
  "The C Data format string of arrow-protocol TYPE."
  (let* ((spec (arrow:normalize-arrow-type type))
         (args (if (consp spec) (rest spec) nil)))
    (ecase (arrow:type-head spec)
      (:null "n") (:bool "b")
      (:int8 "c") (:uint8 "C") (:int16 "s") (:uint16 "S")
      (:int32 "i") (:uint32 "I") (:int64 "l") (:uint64 "L")
      (:float16 "e") (:float32 "f") (:float64 "g")
      (:binary "z") (:utf8 "u")
      (:decimal (let ((bits (* 8 (arrow:decimal-byte-width spec))))
                  (format nil "d:~D,~D~:[,~D~;~]" (first args) (second args) (= bits 128) bits)))
      (:fixed-size-binary (format nil "w:~D" (first args)))
      (:date32 "tdD") (:date64 "tdm")
      ((:time32 :time64) (format nil "tt~C" (%unit-char (first args))))
      (:timestamp (format nil "ts~C:~@[~A~]" (%unit-char (first args)) (second args)))
      (:duration (format nil "tD~C" (%unit-char (first args))))
      (:list "+l") (:struct "+s") (:map "+m"))))

;;; Metadata: int32 count, then (int32 length, key bytes, int32 length,
;;; value bytes) per pair, native-endian.

(defun %decode-metadata (pointer)
  (unless (cffi:null-pointer-p pointer)
    (let ((pos 0))
      (labels ((i32 () (prog1 (cffi:mem-ref pointer :int32 pos) (incf pos 4)))
               (str () (let ((len (i32)))
                         (prog1 (cffi:foreign-string-to-lisp (cffi:inc-pointer pointer pos)
                                                             :count len :encoding :utf-8)
                           (incf pos len)))))
        (loop repeat (i32) collect (let ((k (str))) (cons k (str))))))))

(defun %metadata-alist (metadata)
  (cond ((hash-table-p metadata)
         (loop for k being the hash-keys of metadata using (hash-value v) collect (cons k v)))
        (t metadata)))

(defun %encode-metadata (metadata)
  "Foreign block with METADATA (alist or hash table of strings), or a null pointer."
  (let ((pairs (%metadata-alist metadata)))
    (if (null pairs)
        (cffi:null-pointer)
        (let* ((octets (mapcar (lambda (p)
                                 (cons (babel:string-to-octets (princ-to-string (car p)) :encoding :utf-8)
                                       (babel:string-to-octets (princ-to-string (cdr p)) :encoding :utf-8)))
                               pairs))
               (size (+ 4 (loop for (k . v) in octets sum (+ 8 (length k) (length v)))))
               (p (cffi:foreign-alloc :uint8 :count size))
               (pos 0))
          (flet ((i32 (x) (setf (cffi:mem-ref p :int32 pos) x) (incf pos 4))
                 (bytes (v) (loop for b across v do (setf (cffi:mem-aref p :uint8 pos) b) (incf pos))))
            (i32 (length octets))
            (loop for (k . v) in octets do (i32 (length k)) (bytes k) (i32 (length v)) (bytes v)))
          p))))

;;; Schema trees

(defun %schema-c-field (pointer)
  "The C-FIELD tree of the ArrowSchema at POINTER (not released)."
  (let* ((format (%c-string (%slot pointer c-arrow-schema format)))
         (dict-ptr (%slot pointer c-arrow-schema dictionary))
         (n (%slot pointer c-arrow-schema n-children))
         (children-ptr (%slot pointer c-arrow-schema children))
         (children (loop for i below n
                         collect (%schema-c-field (cffi:mem-aref children-ptr :pointer i))))
         (dictionary (unless (cffi:null-pointer-p dict-ptr) (%schema-c-field dict-ptr))))
    (multiple-value-bind (type layout arg)
        (handler-case (%parse-format format)
          ;; Kept as a node so its siblings stay importable (IMPORT-ARROW-COLUMNS
          ;; :SELECT); importing this one re-signals.
          (arrow:arrow-unsupported-type (c) (values nil :unsupported c)))
      (when (eq layout :unsupported)
        (return-from %schema-c-field
          (%make-c-field :name (or (%c-string (%slot pointer c-arrow-schema name)) "")
                         :layout :unsupported :arg arg)))
      (when dictionary
        (unless (eq layout :fixed)
          (error 'arrow-c-data-error
                 :message (format nil "dictionary index format ~S is not an integer" format))))
      (%make-c-field
       :name (or (%c-string (%slot pointer c-arrow-schema name)) "")
       :nullable (logtest +flag-nullable+ (%slot pointer c-arrow-schema flags))
       :metadata (%decode-metadata (%slot pointer c-arrow-schema metadata))
       :layout layout :arg arg :children children :dictionary dictionary
       :type (cond ((and (eq layout :struct) (find :unsupported children :key #'c-field-layout))
                    ;; a record batch keeps its other columns; importing this
                    ;; struct as a column signals for the unsupported child
                    nil)
                   ((find :unsupported children :key #'c-field-layout)
                    (let ((bad (find :unsupported children :key #'c-field-layout)))
                      (return-from %schema-c-field
                        (%make-c-field :name (or (%c-string (%slot pointer c-arrow-schema name)) "")
                                       :layout :unsupported :arg (c-field-arg bad)))))
                   ((and dictionary (eq (c-field-layout dictionary) :unsupported))
                    (return-from %schema-c-field
                      (%make-c-field :name (or (%c-string (%slot pointer c-arrow-schema name)) "")
                                     :layout :unsupported :arg (c-field-arg dictionary))))
                   (dictionary (c-field-type dictionary))
                   (t (ecase layout
                        ((:list :large-list :fixed-list)
                         (list :list (c-field-type (first children))))
                        (:struct
                         (cons :struct (mapcar #'%c-field-arrow-field children)))
                        (:map
                         (let ((entries (c-field-children (first children))))
                           (list :map (c-field-type (first entries))
                                 (c-field-type (second entries)))))
                        ((:null :fixed :bool :varlen :large-varlen :view :decimal
                          :fixed-binary :float16)
                         type))))))))

(defun %c-field-arrow-field (cf)
  (when (eq (c-field-layout cf) :unsupported)
    (error (c-field-arg cf)))
  (unless (c-field-type cf)              ; a struct with an unsupported child
    (mapc #'%c-field-arrow-field (c-field-children cf)))
  (arrow:make-arrow-field :name (c-field-name cf) :type (c-field-type cf)
                          :nullable (c-field-nullable cf) :metadata (c-field-metadata cf)))

(defun %type-c-field (type &key (name "") (nullable t) metadata)
  "The C-FIELD that EXPORT-* produces for arrow-protocol TYPE."
  (let ((spec (arrow:normalize-arrow-type type)))
    (multiple-value-bind (head layout arg) (%parse-format (type-to-format spec))
      (declare (ignore head))
      (%make-c-field
       :name name :type spec :nullable nullable :metadata metadata :layout layout :arg arg
       :children (case (arrow:type-head spec)
                   (:list (list (%type-c-field (second spec) :name "item")))
                   (:struct (mapcar (lambda (f)
                                      (%type-c-field (arrow:arrow-field-type f)
                                                     :name (arrow:arrow-field-name f)
                                                     :nullable (arrow:arrow-field-nullable f)
                                                     :metadata (arrow:arrow-field-metadata f)))
                                    (rest spec)))
                   (:map (list (%type-c-field (%map-entries-type spec) :name "entries"
                                                                       :nullable nil))))))))

(defun %map-entries-type (map-spec)
  (list :struct
        (arrow:make-arrow-field :name "key" :type (second map-spec) :nullable nil)
        (arrow:make-arrow-field :name "value" :type (third map-spec))))

(defun %as-c-field (schema)
  "SCHEMA as a C-FIELD: a C-FIELD, an ArrowSchema pointer, an arrow-field,
   an arrow-schema (a struct) or a type spec."
  (cond ((c-field-p schema) schema)
        ((cffi:pointerp schema) (%schema-c-field schema))
        ((arrow:arrow-field-p schema)
         (%type-c-field (arrow:arrow-field-type schema) :name (arrow:arrow-field-name schema)
                                                        :nullable (arrow:arrow-field-nullable schema)
                                                        :metadata (arrow:arrow-field-metadata schema)))
        ((arrow:arrow-schema-p schema)
         (%type-c-field (cons :struct (arrow:arrow-schema-fields schema)) :nullable nil
                                                                          :metadata (arrow:arrow-schema-metadata schema)))
        (t (%type-c-field schema))))

(defun parse-c-schema (schema)
  "SCHEMA (an ArrowSchema pointer, not released; an arrow-schema; an
   arrow-field; a type spec) parsed once into an object every SCHEMA
   argument of this package accepts: cheaper than passing it to each import
   of a stream of arrays."
  (%as-c-field schema))
