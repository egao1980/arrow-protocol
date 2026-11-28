(in-package #:arrow-protocol)

;;; Copying and releasing foreign-backed storage (see array.lisp).
;;; COPY-ARROW-ARRAY moves an array's buffers into Lisp vectors or into
;;; 64-byte-aligned foreign memory with one bulk copy per buffer; only
;;; utf8 / binary offsets that do not start at 0 and bitmaps that do not
;;; start on an octet boundary take a per-element (per-octet) pass.

(defun %bitmap-octets (bitmap start n)
  "A fresh octet vector with the N bits of BITMAP (octets or a :U8 buffer)
   from bit START, re-based to bit 0."
  (let* ((first (ash start -3))
         (span (- (ceiling (+ start n) 8) first))
         (src (cond ((zerop span) (make-array 0 :element-type '(unsigned-byte 8)))
                    ((%bufferp bitmap)
                     (stack-buffer:foreign-to-vector (%storage-pointer bitmap first) span))
                    (t (subseq bitmap first (+ first span))))))
    (if (zerop (logand start 7))
        src
        (%copy-bits (make-array (ceiling n 8) :element-type '(unsigned-byte 8) :initial-element 0)
                    0 src (logand start 7) n))))

(defun %region-vector (storage element-type start count)
  "Elements [START, START + COUNT) of STORAGE as a Lisp vector (STORAGE itself
   when it is a Lisp vector holding exactly them)."
  (cond ((%bufferp storage)
         (if (zerop count)
             (%make-element-vector 0 element-type)
             (stack-buffer:foreign-to-vector
              (%storage-pointer storage (* start (stack-buffer:element-size element-type)))
              count :element-type element-type)))
        ((and (zerop start) (= count (length storage))) storage)
        (t (subseq storage start (+ start count)))))

(defun %region-foreign (storage element-type start count)
  "Elements [START, START + COUNT) of STORAGE copied into a fresh
   64-byte-aligned :FOREIGN buffer (one memcpy)."
  (let ((b (stack-buffer:make-buffer count :element-type element-type :kind :foreign
                                           :alignment 64 :initialize nil))
        (size (stack-buffer:element-size element-type)))
    (when (plusp count)
      (if (%bufferp storage)
          (stack-buffer:memcpy (stack-buffer:buffer-pointer b)
                               (%storage-pointer storage (* start size)) (* count size))
          (stack-buffer:vector-to-foreign storage (stack-buffer:buffer-pointer b)
                                          :start start :end (+ start count)
                                          :element-type element-type)))
    b))

(defun %rebased-offsets (array)
  "(values offsets base): ARRAY's LENGTH + 1 utf8 / binary offsets as a Lisp
   (signed-byte 32) vector starting at 0, and the data position they started at."
  (let* ((n (arrow-array-length array))
         (offsets (%region-vector (arrow-array-offsets array) :i32 (arrow-array-offset array) (1+ n)))
         (base (aref offsets 0)))
    (unless (zerop base)
      (setf offsets (copy-seq offsets))
      (dotimes (i (1+ n)) (decf (aref offsets i) base)))
    (values offsets base)))

(defun %copy-storage (array foreign)
  (let* ((n (arrow-array-length array))
         (off (arrow-array-offset array))
         (kind (arrow-array-kind array))
         (spec (arrow-array-type array))
         (nulls (arrow-array-null-count array)))
    (flet ((region (storage et start count)
             (if foreign
                 (%region-foreign storage et start count)
                 (%region-vector storage et start count)))
           (bitmap (storage)
             (let ((octets (if (and (zerop off) (not (%bufferp storage)))
                               storage
                               (%bitmap-octets storage off n))))
               (if foreign (%region-foreign octets :u8 0 (ceiling n 8)) octets))))
      (let ((validity (when (plusp nulls) (bitmap (arrow-array-validity array)))))
        (ecase kind
          (:fixed
           (%%make-arrow-array :type spec :kind kind :length n :null-count nulls :validity validity
                               :data (region (arrow-array-data array) (%type-element spec) off n)))
          (:bool
           (%%make-arrow-array :type spec :kind kind :length n :null-count nulls :validity validity
                               :data (bitmap (arrow-array-data array))))
          (:varlen
           (multiple-value-bind (offsets base) (%rebased-offsets array)
             (%%make-arrow-array :type spec :kind kind :length n :null-count nulls :validity validity
                                 :offsets (if foreign (%region-foreign offsets :i32 0 (1+ n)) offsets)
                                 :data (region (arrow-array-data array) :u8 base (aref offsets n))))))))))

(defun copy-arrow-array (array &key (storage :lisp))
  "ARRAY with its storage copied, one bulk copy per buffer.
   STORAGE :LISP: Lisp vectors (ARRAY itself when it already has Lisp storage),
   independent of any foreign owner. :FOREIGN: 64-byte-aligned foreign
   buffers, ready for zero-copy C Data export; release them with
   RELEASE-ARROW. Boxed arrays (nested, decimal, ...) have no buffers:
   :LISP returns them as they are, :FOREIGN signals ARROW-TYPE-ERROR."
  (ecase storage
    (:lisp (if (arrow-array-foreign-p array) (%copy-storage array nil) array))
    (:foreign
     (when (eq (arrow-array-kind array) :boxed)
       (error 'arrow-type-error
              :message (format nil "~S has no buffer storage to copy" (arrow-array-type array))))
     (%copy-storage array t))))

(defun copy-arrow (object &key (storage :lisp))
  "COPY-ARROW-ARRAY over an array, a record batch or a table."
  (etypecase object
    (arrow-array (copy-arrow-array object :storage storage))
    (arrow-record-batch
     (%make-record-batch :schema (arrow-record-batch-schema object)
                         :columns (mapcar (lambda (c) (copy-arrow-array c :storage storage))
                                          (arrow-record-batch-columns object))))
    (arrow-table
     (%make-table :schema (arrow-table-schema object)
                  :batches (mapcar (lambda (b) (copy-arrow b :storage storage))
                                   (arrow-table-batches object))))))

(defun %array-buffers (array)
  (remove-if-not #'%bufferp (list (arrow-array-validity array) (arrow-array-data array)
                                  (arrow-array-offsets array))))

(defun release-arrow (object)
  "Drop the buffer references held by OBJECT (an array, record batch, table
   or a list of them). The last reference to an imported array's buffers
   calls its producer's release. Arrays with Lisp storage are unaffected;
   releasing twice is harmless. Accessing a released array's values signals
   STACK-BUFFER:BUFFER-RELEASED-ERROR."
  (etypecase object
    (arrow-array
     (dolist (b (%array-buffers object))
       (unless (stack-buffer:buffer-released-p b)
         (stack-buffer:release b))))
    (arrow-record-batch (mapc #'release-arrow (arrow-record-batch-columns object)))
    (arrow-table (mapc #'release-arrow (arrow-table-batches object)))
    (list (mapc #'release-arrow object)))
  (values))

(defun arrow-released-p (object)
  "True when some buffer of OBJECT (array, batch or table) was released."
  (etypecase object
    (arrow-array (some #'stack-buffer:buffer-released-p (%array-buffers object)))
    (arrow-record-batch (some #'arrow-released-p (arrow-record-batch-columns object)))
    (arrow-table (some #'arrow-released-p (arrow-table-batches object)))))

(defmacro with-arrow-storage ((var form) &body body)
  "Bind VAR to the array, batch or table FORM returns; RELEASE-ARROW it when
   BODY exits, normally or not."
  `(let ((,var ,form))
     (unwind-protect (progn ,@body)
       (release-arrow ,var))))
