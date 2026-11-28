(defpackage #:arrow-protocol/c-data
  (:use #:cl)
  (:nicknames #:stack-arrow-c)
  (:local-nicknames (#:arrow #:arrow-protocol) (#:buf #:buffer-protocol))
  (:export
   ;; C structs (cffi: '(:struct c-arrow-array) ...)
   #:c-arrow-schema #:c-arrow-array #:c-arrow-array-stream
   #:+flag-dictionary-ordered+ #:+flag-nullable+ #:+flag-map-keys-sorted+
   ;; format strings
   #:format-to-type #:type-to-format #:parse-c-schema #:release-c-struct
   #:c-field #:c-field-name #:c-field-type #:c-field-layout #:c-field-children #:c-field-dictionary
   ;; import
   #:import-arrow-schema #:import-arrow-field
   #:import-arrow-array #:import-record-batch #:import-arrow-columns
   #:import-arrow-stream #:map-arrow-stream #:do-arrow-stream
   #:with-imported-arrow #:import-release-count
   ;; export
   #:export-arrow-schema #:export-arrow-array #:export-record-batch #:export-arrow-stream
   #:export-live-count #:export-release-count
   ;; conditions
   #:arrow-c-data-error #:arrow-c-data-error-code))

(in-package #:arrow-protocol/c-data)

(define-condition arrow-c-data-error (arrow:arrow-error)
  ((code :initarg :code :initform nil :reader arrow-c-data-error-code
         :documentation "errno-style code a C Data stream callback returned, or NIL."))
  (:report (lambda (c s)
             (format s "Arrow C Data error~@[ (code ~D)~]~@[: ~A~]"
                     (arrow-c-data-error-code c) (arrow:arrow-error-message c)))))
