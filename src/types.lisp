(in-package #:arrow-protocol)

(declaim (notinline arrow-field-p))

(defun type-head (spec)
  (if (consp spec) (first spec) spec))

(defun type-args (spec)
  (if (consp spec) (rest spec) nil))

(defun normalize-arrow-type (spec)
  "Canonicalize a type specifier."
  (let ((head (type-head spec)))
    (case head
      ((:int :integer) :int64)
      ((:float) :float32)
      ((:double) :float64)
      ((:string :str) :utf8)
      ((:bytes) :binary)
      ((:boolean) :bool)
      ((:list)
       (list :list (normalize-arrow-type (or (first (type-args spec)) :null))))
      ((:struct)
       (cons :struct
             (mapcar (lambda (f)
                       (if (arrow-field-p f)
                           f
                           (destructuring-bind (name type &optional (nullable t))
                               (if (consp f) f (list f :null))
                             (make-arrow-field :name (string name)
                                               :type (normalize-arrow-type type)
                                               :nullable nullable))))
                     (type-args spec))))
      ((:map)
       (let ((args (type-args spec)))
         (list :map
               (normalize-arrow-type (or (first args) :utf8))
               (normalize-arrow-type (or (second args) :null)))))
      ((:timestamp)
       (let ((unit (or (first (type-args spec)) :us))
             (tz (second (type-args spec))))
         (if tz (list :timestamp unit tz) (list :timestamp unit))))
      ((:duration)
       (list :duration (or (first (type-args spec)) :ms)))
      ((:time32)
       (list :time32 (or (first (type-args spec)) :ms)))
      ((:time64)
       (list :time64 (or (first (type-args spec)) :us)))
      ((:decimal)
       ;; (:decimal precision scale [bit-width]); the bit width (32, 64,
       ;; 128, 256) is kept only when it is not the default for the
       ;; precision (128 up to 38 digits, else 256)
       (let* ((p (or (first (type-args spec)) 38))
              (s (or (second (type-args spec)) 0))
              (w (third (type-args spec)))
              (default (if (<= p 38) 128 256)))
         (when w
           (unless (and (member w '(32 64 128 256))
                        (<= p (ecase w (32 9) (64 18) (128 38) (256 76))))
             (error 'arrow-type-error
                    :message (format nil "decimal(~D, ~D) does not fit ~D bits" p s w))))
         (if (and w (/= w default))
             (list :decimal p s w)
             (list :decimal p s))))
      ((:fixed-size-binary)
       (list :fixed-size-binary (or (first (type-args spec)) 16)))
      (t spec))))

(defun type-bit-width (spec)
  (ecase (type-head (normalize-arrow-type spec))
    (:null 0)
    (:bool 1)
    ((:int8 :uint8) 8)
    ((:int16 :uint16 :float16) 16)
    ((:int32 :uint32 :float32 :date32 :time32) 32)
    ((:int64 :uint64 :float64 :date64 :time64 :timestamp :duration) 64)
    ((:utf8 :binary :list :struct :map :decimal) nil)
    (:fixed-size-binary (* 8 (or (first (type-args (normalize-arrow-type spec))) 0)))))

(defun type-fixed-width-p (spec)
  (let ((w (type-bit-width spec)))
    (and w (plusp w) (not (eql w 1)))))

(defun type-signed-int-p (spec)
  (member (type-head (normalize-arrow-type spec)) '(:int8 :int16 :int32 :int64)))

(defun type-unsigned-int-p (spec)
  (member (type-head (normalize-arrow-type spec)) '(:uint8 :uint16 :uint32 :uint64)))

(defun type-integer-p (spec)
  (or (type-signed-int-p spec) (type-unsigned-int-p spec)))

(defun type-float-p (spec)
  (member (type-head (normalize-arrow-type spec)) '(:float16 :float32 :float64)))

(defun decimal-precision (spec)
  (first (type-args (normalize-arrow-type spec))))

(defun decimal-scale (spec)
  (second (type-args (normalize-arrow-type spec))))

;;; Decimals. The Lisp value of a decimal(P, S) cell is the decimal's
;;; value as an exact rational: 12.34 at scale 2 is 617/50, 3.00 is 3.
;;; The encoded form is the unscaled integer VALUE * 10^S (Arrow: two's
;;; complement little-endian, 16 octets for P <= 38, else 32; Parquet:
;;; INT32 / INT64 or big-endian FIXED_LEN_BYTE_ARRAY). A value with digits
;;; past S, or more than P digits, signals DECIMAL-NOT-REPRESENTABLE —
;;; nothing is rounded silently. Floats are read with RATIONALIZE (12.34d0
;;; → 617/50), the shortest rational the float stands for.

(defun %reserved-key-p (key field)
  "True for a key only the library writes. The extension keys belong on a field."
  (or (string= key "ARROW:schema")
      (and (not field) (eql 0 (search "ARROW:extension:" key)))))

(defun %metadata-alist (metadata &key field)
  "METADATA (an alist or a hash table) as a fresh alist with string keys and
values that are strings or octets. Anything else, or a reserved key, is an
ARROW-SCHEMA-ERROR."
  (flet ((bad (control &rest args)
           (error 'arrow-schema-error :message (apply #'format nil control args))))
    (loop for pair in (if (hash-table-p metadata)
                          (loop for k being the hash-keys of metadata using (hash-value v)
                                collect (cons k v))
                          metadata)
          for (key . value) = (if (consp pair) pair (bad "metadata entry ~S is not a (key . value) pair" pair))
          do (unless (stringp key) (bad "metadata key ~S is not a string" key))
             (when (%reserved-key-p key field) (bad "metadata key ~S is reserved" key))
          collect (cons key
                        (typecase value
                          (string value)
                          (vector (if (every (lambda (o) (typep o '(unsigned-byte 8))) value)
                                      (coerce value '(simple-array (unsigned-byte 8) (*)))
                                      (bad "metadata value of ~S is neither a string nor octets" key)))
                          (t (bad "metadata value of ~S is neither a string nor octets" key)))))))

(defun decimal-byte-width (spec)
  "Octets per value of decimal SPEC in Arrow: its bit width / 8; by default
   16 (decimal128) up to 38 digits, else 32 (decimal256)."
  (let* ((spec (normalize-arrow-type spec))
         (p (or (decimal-precision spec) 38))
         (w (third (type-args spec))))
    (cond (w (/ w 8))
          ((<= p 38) 16)
          ((<= p 76) 32)
          (t (error 'arrow-unsupported-type
                    :feature :decimal
                    :message (format nil "precision ~D > 76" p))))))

(defun %simplest-rational-between (a b)
  "The rational with the smallest denominator strictly between A and B
   (0 <= A < B; B NIL is infinity)."
  (let ((fl (floor a)))
    (if (or (null b) (< (1+ fl) b))
        (1+ fl)
        (+ fl (/ (%simplest-rational-between (/ (- b fl))
                                             (if (= a fl) nil (/ (- a fl)))))))))

(defun %float-rational (x)
  "The simplest rational that reads back as float X: 12.34d0 → 617/50.
   CL:RATIONALIZE may return the exact binary value (ABCL does), so decimals
   go through this one on every Lisp."
  (multiple-value-bind (frac expo sign) (integer-decode-float x)
    (if (or (zerop frac) (>= expo 0))
        (rational x)
        (let ((den (ash 1 (- 1 expo))))
          (* sign (%simplest-rational-between (/ (1- (* 2 frac)) den)
                                              (/ (1+ (* 2 frac)) den)))))))

(defun decimal-unscaled (value scale &optional precision)
  "The unscaled integer of decimal VALUE (a real: the decimal's value) at
   SCALE: VALUE * 10^SCALE. Signals DECIMAL-NOT-REPRESENTABLE when that is
   not an integer, or, given PRECISION, has more than PRECISION digits."
  (loop
    (restart-case
        (flet ((fail (reason)
                 (error 'decimal-not-representable
                        :value value :precision precision :scale scale :reason reason)))
          (unless (realp value) (fail :not-a-number))
          (let ((u (* (if (floatp value) (%float-rational value) value) (expt 10 scale))))
            (unless (integerp u) (fail :scale))
            (when (and precision (>= (abs u) (expt 10 precision))) (fail :precision))
            (return u)))
      (use-value (v)
        :report "Supply another decimal value."
        :interactive (lambda () (list (eval (read *query-io*))))
        (setf value v))
      (round-to-scale ()
        :report "Round the value half to even at the scale."
        :test (lambda (c) (or (null c)
                              (not (typep c 'decimal-not-representable))
                              (eq (decimal-not-representable-reason c) :scale)))
        (setf value (/ (round (* (if (floatp value) (%float-rational value) value)
                                 (expt 10 scale)))
                       (expt 10 scale)))))))

(defun decimal-to-rational (unscaled scale)
  "The value of the decimal whose unscaled integer is UNSCALED at SCALE."
  (/ unscaled (expt 10 scale)))

(defvar *check-decimal-precision* t
  "True: decimal cells built from Lisp values must fit their precision.
   Bind it to NIL to build arrays of data that already lives in a decimal
   column of some store (its declared precision is a label). Decoders bind
   it to NIL: as in Arrow C++, values read from IPC, C Data
   or Parquet are not checked against the precision, only their storage
   width bounds them (DuckDB exports HUGEINT, up to 39 digits, as
   decimal(38, 0)).")

(defun decimal-value (value spec)
  "VALUE as the exact rational a decimal SPEC cell holds (see DECIMAL-UNSCALED)."
  (let ((scale (or (decimal-scale spec) 0)))
    (decimal-to-rational (decimal-unscaled value scale (and *check-decimal-precision*
                                                            (decimal-precision spec)))
                         scale)))

(defun %decimal-wire-unscaled (value spec octets)
  "The unscaled integer of decimal cell VALUE of SPEC, stored in OCTETS
   two's complement octets. Encoders check the scale and the storage width,
   not the precision (cells were checked when built)."
  (let* ((scale (or (decimal-scale spec) 0))
         (u (decimal-unscaled value scale)))
    (if (typep u `(signed-byte ,(* 8 octets)))
        u
        (error 'decimal-not-representable :value value :precision (decimal-precision spec)
                                          :scale scale :reason :width))))

(defstruct (arrow-field (:constructor %make-arrow-field))
  name type (nullable t) metadata)

(defun make-arrow-field (&key name type (nullable t) metadata)
  "METADATA: an alist (or hash table) of strings; a value may also be octets.
The key ARROW:schema is refused."
  (%make-arrow-field :name (if (stringp name) name (string-downcase (string name)))
                     :type (normalize-arrow-type type)
                     :nullable nullable
                     :metadata (%metadata-alist metadata :field t)))

(defstruct (arrow-schema (:constructor %make-arrow-schema))
  fields metadata)

(defun make-arrow-schema (fields &key metadata)
  "METADATA as for MAKE-ARROW-FIELD; the ARROW:extension:* keys are refused too."
  (%make-arrow-schema
   :fields (map 'list
                (lambda (f)
                  (if (arrow-field-p f)
                      f
                      (make-arrow-field :name (car f)
                                        :type (if (consp f) (second f) :null)
                                        :nullable (if (and (consp f) (> (length f) 2))
                                                      (third f)
                                                      t))))
                fields)
   :metadata (%metadata-alist metadata)))

(defun %with-read-metadata (object metadata)
  "OBJECT, a new field or schema, with METADATA as a reader found it: a foreign
file may hold any key."
  (when metadata
    (etypecase object
      (arrow-field (setf (arrow-field-metadata object) metadata))
      (arrow-schema (setf (arrow-schema-metadata object) metadata))))
  object)

(defun schema-field-named (schema name)
  (find (string name) (arrow-schema-fields schema)
        :key #'arrow-field-name :test #'string=))

(defun coerce-cell (value spec)
  "Coerce VALUE to SPEC. Offers USE-VALUE on mismatch."
  (when (eq value :null)
    (return-from coerce-cell :null))
  (restart-case
      (let ((head (type-head spec)))
        (cond
          ((and (member head '(:int8 :int16 :int32 :int64
                               :uint8 :uint16 :uint32 :uint64
                               :date32 :date64 :time32 :time64
                               :timestamp :duration :decimal))
                (realp value))
           (if (eq head :decimal) (decimal-value value spec) (round value)))
          ((and (eq head :float32) (realp value)) (float value 1.0f0))
          ((and (eq head :float64) (realp value)) (float value 1.0d0))
          ((and (eq head :utf8) (or (stringp value) (symbolp value)))
           (if (stringp value) value (string value)))
          ((and (eq head :bool) (or (eq value t) (null value))) value)
          ((and (eq head :binary) (vectorp value) (not (stringp value))) value)
          ((and (eq head :fixed-size-binary) (vectorp value)) value)
          ((member head '(:list :struct :map)) value)
          ((eq head :null) :null)
          (t (error 'arrow-type-error
                    :message (format nil "cannot coerce ~S to ~S" value spec)))))
    (use-value (v)
      :report "Supply a replacement cell value"
      v)))
