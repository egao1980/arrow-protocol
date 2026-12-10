(in-package #:arrow-protocol)

;;; Copying, concatenating and releasing foreign-backed storage (see
;;; array.lisp). COPY-ARROW-ARRAY moves an array's buffers into Lisp vectors,
;;; static vectors or 64-byte-aligned foreign memory with one bulk copy per
;;; buffer; only utf8 / binary offsets that do not start at 0 and bitmaps
;;; that do not start on an octet boundary take a per-element (per-octet)
;;; pass. %CONCAT-ARRAYS (COMBINE-BATCHES, TABLE-COLUMN) reads the source
;;; buffers in place: one bulk copy per batch and buffer into the result.

(defun %new-buffer (storage element-type count)
  "A fresh COUNT-element buffer: :FOREIGN 64-byte aligned and uninitialized,
   :STATIC a static vector, 64-byte aligned where the Lisp supports it."
  (ecase storage
    (:foreign (stack-buffer:make-buffer count :element-type element-type :kind :foreign
                                              :alignment 64 :initialize nil))
    (:static (if (stack-buffer:static-alignment-supported-p 64)
                 (stack-buffer:make-buffer count :element-type element-type :kind :static
                                                 :alignment 64)
                 (stack-buffer:make-buffer count :element-type element-type :kind :static)))))

(defun %foreign-into-vector (vector start pointer count element-type)
  "Read COUNT ELEMENT-TYPE elements at POINTER into VECTOR from START."
  (let ((size (stack-buffer:element-size element-type)))
    (if (and (typep vector '(simple-array * (*)))
             (eq (stack-buffer:element-type-of-vector vector) element-type))
        (cffi:with-pointer-to-vector-data (p vector)
          (stack-buffer:memcpy (cffi:inc-pointer p (* start size)) pointer (* count size)))
        (let ((ctype (stack-buffer:element-cffi-type element-type)))
          (dotimes (i count)
            (setf (aref vector (+ start i)) (cffi:mem-aref pointer ctype i)))))))

(defun %copy-elements (dst dst-start src src-start count element-type)
  "Copy COUNT elements of SRC from SRC-START to DST at DST-START; each a Lisp
   vector or a buffer. One memcpy (a REPLACE for Lisp to Lisp)."
  (when (plusp count)
    (let ((size (stack-buffer:element-size element-type)))
      (cond ((and (%bufferp dst) (%bufferp src))
             (stack-buffer:memcpy (%storage-pointer dst (* dst-start size))
                                  (%storage-pointer src (* src-start size)) (* count size)))
            ((%bufferp dst)
             (stack-buffer:vector-to-foreign src (%storage-pointer dst (* dst-start size))
                                             :start src-start :end (+ src-start count)
                                             :element-type element-type))
            ((%bufferp src)
             (%foreign-into-vector dst dst-start (%storage-pointer src (* src-start size))
                                   count element-type))
            (t (replace dst src :start1 dst-start :start2 src-start :end2 (+ src-start count))))))
  dst)

(defun %copy-bits-from (dst dst-start src src-start n)
  "%COPY-BITS from SRC, an octet vector or a :U8 buffer, into the octet vector DST."
  (when (plusp n)
    (if (%bufferp src)
        (let* ((first (ash src-start -3))
               (span (- (ceiling (+ src-start n) 8) first)))
          (%copy-bits dst dst-start
                      (stack-buffer:foreign-to-vector (%storage-pointer src first) span)
                      (logand src-start 7) n))
        (%copy-bits dst dst-start src src-start n)))
  dst)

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

(defun %region-foreign (storage element-type start count &optional (kind :foreign))
  "Elements [START, START + COUNT) of STORAGE copied into a fresh buffer of
   KIND (:FOREIGN, 64-byte aligned, or :STATIC), one memcpy."
  (%copy-elements (%new-buffer kind element-type count) 0 storage start count element-type))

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

(defun %copy-storage (array storage)
  (let* ((n (arrow-array-length array))
         (off (arrow-array-offset array))
         (kind (arrow-array-kind array))
         (spec (arrow-array-type array))
         (nulls (arrow-array-null-count array))
         (lisp (eq storage :lisp)))
    (flet ((region (src et start count)
             (if lisp
                 (%region-vector src et start count)
                 (%region-foreign src et start count storage)))
           (bitmap (src)
             (let ((octets (if (and (zerop off) (not (%bufferp src)))
                               src
                               (%bitmap-octets src off n))))
               (if lisp octets (%region-foreign octets :u8 0 (ceiling n 8) storage)))))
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
                                 :offsets (if lisp offsets (%region-foreign offsets :i32 0 (1+ n) storage))
                                 :data (region (arrow-array-data array) :u8 base (aref offsets n))))))))))

(defun copy-arrow-array (array &key (storage :lisp))
  "ARRAY with its storage copied, one bulk copy per buffer.
   STORAGE :LISP: Lisp vectors (ARRAY itself when it already has Lisp storage),
   independent of any foreign owner. :FOREIGN: 64-byte-aligned foreign
   buffers, ready for zero-copy C Data export. :STATIC: static vectors
   (stable address, AREF-able through STACK-BUFFER:BUFFER-VECTOR). The copy
   owns its :FOREIGN / :STATIC buffers: free them with RELEASE-ARROW (or
   WITH-ARROW-STORAGE). Boxed arrays (nested, decimal, ...) have no buffers:
   :LISP returns them as they are, :FOREIGN / :STATIC signal ARROW-TYPE-ERROR."
  (check-type storage arrow-storage)
  (cond ((eq storage :lisp)
         (if (arrow-array-foreign-p array) (%copy-storage array :lisp) array))
        ((eq (arrow-array-kind array) :boxed)
         (error 'arrow-type-error
                :message (format nil "~S has no buffer storage to copy" (arrow-array-type array))))
        (t (%copy-storage array storage))))

;;; Concatenation

(defun %concat-validity (arrays n)
  "The merged validity bitmap (Lisp octets) of ARRAYS, N values in all."
  (let ((v (make-array (ceiling n 8) :element-type '(unsigned-byte 8) :initial-element #xff))
        (pos 0))
    (dolist (a arrays v)
      (let ((src (arrow-array-validity a))
            (m (arrow-array-length a)))
        (when (and src (plusp (arrow-array-null-count a)))
          (%copy-bits-from v pos src (arrow-array-offset a) m))
        (incf pos m)))))

(defun %concat-boxed (spec arrays n storage)
  (let ((vals (make-array n)) (pos 0))
    (dolist (a arrays)
      (replace vals (arrow-array-values a) :start1 pos)
      (incf pos (arrow-array-length a)))
    (let ((a (make-arrow-array spec vals)))
      (if (or (eq storage :lisp) (eq (arrow-array-kind a) :boxed))
          a
          (%copy-storage a storage)))))

(defun %concat-arrays (type arrays &optional (storage :lisp))
  "One ARROW-ARRAY of TYPE holding ARRAYS' values in order, its buffers of
   STORAGE (boxed columns stay Lisp values). Reads each source's buffers in
   place, at its offset: one bulk copy per array and buffer."
  (let* ((spec (normalize-arrow-type type))
         (kind (%storage-kind spec))
         (n (loop for a in arrays sum (arrow-array-length a)))
         (nulls (loop for a in arrays sum (arrow-array-null-count a)))
         (lisp (eq storage :lisp))
         (done nil)
         (owned '()))
    (when (or (eq kind :boxed)
              (notevery (lambda (a) (eq (arrow-array-kind a) kind)) arrays))
      (return-from %concat-arrays (%concat-boxed spec arrays n storage)))
    (flet ((out (src et count)
             ;; SRC (a Lisp vector) as the result's storage.
             (if lisp src (car (push (%region-foreign src et 0 count storage) owned))))
           (alloc (et count)
             (if lisp
                 (%make-element-vector count et)
                 (car (push (%new-buffer storage et count) owned)))))
      (unwind-protect
           (let* ((validity (when (plusp nulls)
                              (out (%concat-validity arrays n) :u8 (ceiling n 8))))
                  (result
                    (ecase kind
                      (:fixed
                       (let* ((et (%type-element spec))
                              (data (alloc et n))
                              (pos 0))
                         (dolist (a arrays)
                           (%copy-elements data pos (arrow-array-data a) (arrow-array-offset a)
                                           (arrow-array-length a) et)
                           (incf pos (arrow-array-length a)))
                         (%%make-arrow-array :type spec :kind kind :length n :null-count nulls
                                             :validity validity :data data)))
                      (:bool
                       (let ((bits (make-array (ceiling n 8) :element-type '(unsigned-byte 8)
                                                             :initial-element 0))
                             (pos 0))
                         (dolist (a arrays)
                           (%copy-bits-from bits pos (arrow-array-data a) (arrow-array-offset a)
                                            (arrow-array-length a))
                           (incf pos (arrow-array-length a)))
                         (%%make-arrow-array :type spec :kind kind :length n :null-count nulls
                                             :validity validity :data (out bits :u8 (ceiling n 8)))))
                      (:varlen
                       (let* ((parts (mapcar (lambda (a) (multiple-value-list (%rebased-offsets a)))
                                             arrays))
                              (total (loop for (offs) in parts sum (aref offs (1- (length offs))))))
                         (unless (typep total '(signed-byte 32))
                           (error 'arrow-encode-error
                                  :message "utf8 / binary column larger than 2 GiB (needs large-utf8)"))
                         (let ((data (alloc :u8 total))
                               (offsets (make-array (1+ n) :element-type '(signed-byte 32)
                                                           :initial-element 0))
                               (pos 0) (base 0))
                           (loop for a in arrays
                                 for (offs start) in parts
                                 do (let* ((m (arrow-array-length a))
                                           (size (aref offs m)))
                                      (%copy-elements data base (arrow-array-data a) start size :u8)
                                      (loop for k from 1 to m
                                            do (setf (aref offsets (+ pos k)) (+ base (aref offs k))))
                                      (incf pos m)
                                      (incf base size)))
                           (%%make-arrow-array :type spec :kind kind :length n :null-count nulls
                                               :validity validity :data data
                                               :offsets (out offsets :i32 (1+ n)))))))))
             (setf done t)
             result)
        (unless done
          (mapc #'stack-buffer:release owned))))))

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
