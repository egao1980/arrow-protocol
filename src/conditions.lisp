(in-package #:arrow-protocol)

(define-condition arrow-error (error)
  ((message :initarg :message :reader arrow-error-message :initform nil))
  (:report (lambda (c s)
             (format s "Arrow error~@[: ~A~]" (arrow-error-message c)))))

(define-condition arrow-encode-error (arrow-error) ())
(define-condition arrow-decode-error (arrow-error) ())
(define-condition arrow-schema-error (arrow-error) ())
(define-condition arrow-type-error (arrow-error) ())

(define-condition arrow-unsupported-type (arrow-error)
  ((feature :initarg :feature :reader arrow-unsupported-type-feature :initform nil))
  (:report (lambda (c s)
             (format s "Unsupported Arrow/Parquet feature ~S~@[: ~A~]"
                     (arrow-unsupported-type-feature c)
                     (arrow-error-message c)))))

(define-condition decimal-not-representable (arrow-type-error)
  ((value :initarg :value :reader decimal-not-representable-value)
   (precision :initarg :precision :initform nil :reader decimal-not-representable-precision)
   (scale :initarg :scale :reader decimal-not-representable-scale)
   (reason :initarg :reason :reader decimal-not-representable-reason
           :documentation ":NOT-A-NUMBER, :SCALE (digits past SCALE), :PRECISION (more
   than PRECISION digits) or :WIDTH (encoding: the unscaled integer does
   not fit the 4, 8, 16 or 32 octets it is stored in)."))
  (:documentation "VALUE does not fit decimal(PRECISION, SCALE) exactly.
   Restarts: USE-VALUE (another value), ROUND-TO-SCALE (round half to even
   at SCALE; only for :SCALE).")
  (:report (lambda (c s)
             (format s "~S is not a decimal(~@[~D~], ~D) value: ~A"
                     (decimal-not-representable-value c)
                     (decimal-not-representable-precision c)
                     (decimal-not-representable-scale c)
                     (ecase (decimal-not-representable-reason c)
                       (:not-a-number "not a real number")
                       (:scale "it has digits past the scale")
                       (:precision "it has more digits than the precision")
                       (:width "it does not fit the storage width"))))))
