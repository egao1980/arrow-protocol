(in-package #:arrow-protocol/c-data)

;;; The Arrow C Data and C Stream Interface structs, byte for byte
;;; (https://arrow.apache.org/docs/format/CDataInterface.html). Only
;;; pointers and int64_t: no by-value structs, so plain CFFI binds them.

(cffi:defcstruct c-arrow-schema
  (format :pointer)
  (name :pointer)
  (metadata :pointer)
  (flags :int64)
  (n-children :int64)
  (children :pointer)
  (dictionary :pointer)
  (release :pointer)
  (private-data :pointer))

(cffi:defcstruct c-arrow-array
  (length :int64)
  (null-count :int64)
  (offset :int64)
  (n-buffers :int64)
  (n-children :int64)
  (buffers :pointer)
  (children :pointer)
  (dictionary :pointer)
  (release :pointer)
  (private-data :pointer))

(cffi:defcstruct c-arrow-array-stream
  (get-schema :pointer)
  (get-next :pointer)
  (get-last-error :pointer)
  (release :pointer)
  (private-data :pointer))

(defconstant +flag-dictionary-ordered+ 1)
(defconstant +flag-nullable+ 2)
(defconstant +flag-map-keys-sorted+ 4)

(defmacro %slot (pointer struct slot)
  `(cffi:foreign-slot-value ,pointer '(:struct ,struct) ',slot))

(defmacro %stream-fn (stream slot)
  "Slot SLOT (a quoted symbol) of the ArrowArrayStream at STREAM; SETF-able."
  `(cffi:foreign-slot-value ,stream '(:struct c-arrow-array-stream) ,slot))

(defun %struct-size (struct) (cffi:foreign-type-size (list :struct struct)))

(defun %released-p (pointer struct)
  (cffi:null-pointer-p (cffi:foreign-slot-value pointer (list :struct struct) 'release)))

(defun %move (source struct)
  "Move the C struct at SOURCE into fresh foreign memory (a bitwise copy) and
   mark SOURCE released, as the spec allows: the producer's memory may then go."
  (when (%released-p source struct)
    (error 'arrow-c-data-error
           :message (format nil "the ~(~A~) at ~A is already released" struct source)))
  (let* ((size (%struct-size struct))
         (moved (cffi:foreign-alloc :uint8 :count size)))
    (buf:memcpy moved source size)
    (setf (cffi:foreign-slot-value source (list :struct struct) 'release) (cffi:null-pointer))
    moved))

(defun %call-release (pointer struct)
  "Call the producer's release of the struct at POINTER, unless released."
  (let ((release (cffi:foreign-slot-value pointer (list :struct struct) 'release)))
    (unless (cffi:null-pointer-p release)
      (cffi:foreign-funcall-pointer release () :pointer pointer :void))))

(defun %c-string (pointer)
  (if (cffi:null-pointer-p pointer)
      nil
      (cffi:foreign-string-to-lisp pointer :encoding :utf-8)))

(defun release-c-struct (pointer type)
  "Call the release callback of the C Data struct at POINTER, unless it is
   released. TYPE: 'C-ARROW-SCHEMA, 'C-ARROW-ARRAY or 'C-ARROW-ARRAY-STREAM."
  (%call-release pointer type))
