(in-package #:arrow-protocol/tests)

;;; Metadata at file, schema and field level (#22). The fixtures are
;;; pyarrow 26.0.1's (gen-metadata.py); the values are written out here.

(defun text (control &rest codes)
  "CONTROL with each ~C replaced by the character of a code."
  (apply #'format nil control (mapcar #'code-char codes)))

(defparameter *title* (text "Wetter ~C ~C~C" #x2013 #x6C17 #x6E29))
(defparameter *origin* (text "~C 7" #x7AD9))
(defparameter *celsius* (text "Temperatur in ~CC" #xB0))
(defparameter *city* (text "~C~C" #x90FD #x5E02))

(defun metadata-of (schema)
  "SCHEMA's metadata, then each field's, then the first child's of the second field."
  (let ((fields (arrow-schema-fields schema)))
    (list (arrow-schema-metadata schema)
          (mapcar #'arrow-field-metadata fields)
          (arrow-field-metadata (second (arrow-field-type (second fields)))))))

(defun expected-metadata ()
  (list `(("title" . ,*title*) ("empty" . ""))
        `((("description" . ,*celsius*) ("raw" . ,(octs 255 0 1))) nil nil)
        `(("description" . ,*city*))))

(defun metadata-table (&optional (schema-metadata (first (expected-metadata))))
  (destructuring-bind (fields child) (rest (expected-metadata))
    (make-table (make-arrow-schema
                 (list (make-arrow-field :name "temp" :type :float64 :metadata (first fields))
                       (make-arrow-field
                        :name "place"
                        :type (list :struct (make-arrow-field :name "city" :type :utf8 :metadata child)))
                       (make-arrow-field :name "plain" :type :int32))
                 :metadata schema-metadata)
                :rows '((("temp" . 1.5d0) ("place" . (("city" . "Bern"))) ("plain" . 1))
                        (("temp" . :null) ("place" . (("city" . "Oslo"))) ("plain" . 2))))))

(defun without-arrow-schema (kv)
  (remove "ARROW:schema" kv :key #'car :test #'string=))

(deftest metadata-of-pyarrow-files
  (flet ((octets (name) (read-octets-file (fixture-path name))))
    (dolist (name '("metadata.arrow" "metadata.arrows"))
      (ok (equalp (expected-metadata)
                  (metadata-of (arrow-table-schema (decode (octets name) :format :arrow))))
          name))
    (ok (equalp (expected-metadata)
                (metadata-of (arrow-table-schema (decode (octets "metadata.parquet") :format :parquet))))
        "metadata.parquet")
    (ok (equalp (expected-metadata) (metadata-of (parquet-schema (octets "metadata.parquet"))))
        "metadata.parquet, footer only")
    (ok (equal `(("origin" . ,*origin*)) (ipc-key-value-metadata (octets "metadata.arrow"))))
    ;; pyarrow keeps no order here
    (let ((kv (parquet-key-value-metadata (octets "metadata.parquet"))))
      (ok (equal '("ARROW:schema" "empty" "origin" "title") (sort (mapcar #'car kv) #'string<)))
      (loop for (key . value) in `(("title" . ,*title*) ("empty" . "") ("origin" . ,*origin*))
            do (ok (equal value (cdr (assoc key kv :test #'string=))) key)))))

(deftest metadata-round-trips
  (let ((table (metadata-table))
        (given `(("origin" . ,*origin*))))
    (dolist (format '(:file :stream))
      (ok (equalp (expected-metadata)
                  (metadata-of (arrow-table-schema (decode-ipc (encode-ipc table :format format)))))
          (format nil "IPC ~(~A~)" format)))
    (ok (equal given (ipc-key-value-metadata
                      (encode table :format :arrow :key-value-metadata given))))
    (ok (null (ipc-key-value-metadata (encode table :format :arrow))))
    (let ((octets (encode table :format :parquet :compression :uncompressed :key-value-metadata given)))
      (ok (equalp (expected-metadata) (metadata-of (arrow-table-schema (decode octets :format :parquet)))))
      (ok (equal `(("title" . ,*title*) ("empty" . "") ("origin" . ,*origin*))
                 (without-arrow-schema (parquet-key-value-metadata octets)))
          "the schema's metadata is in the footer too, as pyarrow writes it")
      (let ((one (arrow-table-schema (decode-parquet octets :columns '("temp")))))
        (ok (equalp (first (expected-metadata)) (arrow-schema-metadata one)) "selected columns")
        (ok (equalp (first (second (expected-metadata)))
                    (arrow-field-metadata (first (arrow-schema-fields one)))))))))

(deftest metadata-survives-table-functions
  (let* ((table (metadata-table))
         (schema (arrow-table-schema table))
         (rows (table-to-rows table))
         (two (make-table schema :batches (append (arrow-table-batches table) (arrow-table-batches table)))))
    (ok (equalp (expected-metadata)
                (metadata-of (arrow-table-schema (table-from-rows rows :schema schema)))))
    (ok (equalp (expected-metadata)
                (metadata-of (arrow-record-batch-schema (combine-batches two)))))
    (ok (equalp (expected-metadata)
                (metadata-of (arrow-table-schema (copy-arrow table)))))))

(deftest metadata-through-the-c-interface
  (cffi:with-foreign-object (s '(:struct stack-arrow-c:c-arrow-schema))
    (stack-arrow-c:export-arrow-schema (arrow-table-schema (metadata-table)) s)
    (ok (equalp (expected-metadata) (metadata-of (stack-arrow-c:import-arrow-schema s)))))
  (cffi:with-foreign-object (st '(:struct stack-arrow-c:c-arrow-array-stream))
    (stack-arrow-c:export-arrow-stream (metadata-table) st)
    (stack-arrow-c:with-imported-arrow (back (stack-arrow-c:import-arrow-stream st))
      (ok (equalp (expected-metadata) (metadata-of (arrow-table-schema back))) "stream"))))

(deftest parquet-footer-metadata-rules
  (flet ((footer (table &rest keys)
           (apply #'encode table :format :parquet :compression :uncompressed keys)))
    (ok (equal '(("a" . "/wAB") ("b" . "given"))
               (without-arrow-schema
                (parquet-key-value-metadata
                 (footer (metadata-table `(("a" . ,(octs 255 0 1)) ("b" . "schema")))
                         :key-value-metadata '(("b" . "given"))))))
        "octets as base64; the list given wins")
    (let ((octets (footer (metadata-table) :store-schema nil :key-value-metadata '(("k" . "v")))))
      (ok (equal `(("title" . ,*title*) ("empty" . "") ("k" . "v"))
                 (arrow-schema-metadata (parquet-schema octets)))
          "no ARROW:schema: the footer's list is the schema's metadata"))))

(deftest metadata-refusals
  (ok (signals (make-arrow-schema '(("a" :int32)) :metadata '(("ARROW:schema" . "x"))) 'arrow-schema-error))
  (ok (signals (make-arrow-schema '(("a" :int32)) :metadata '(("ARROW:extension:name" . "x")))
               'arrow-schema-error))
  (ok (signals (make-arrow-field :name "a" :type :int32 :metadata '(("ARROW:schema" . "x")))
               'arrow-schema-error))
  (ok (signals (make-arrow-field :name "a" :type :int32 :metadata '(("n" . 7))) 'arrow-schema-error))
  (ok (signals (make-arrow-field :name "a" :type :int32 :metadata '((:n . "7"))) 'arrow-schema-error))
  (ok (signals (make-arrow-field :name "a" :type :int32 :metadata '("n")) 'arrow-schema-error))
  (dolist (key '("ARROW:schema" "ARROW:extension:name"))
    (dolist (format '(:parquet :arrow))
      (ok (signals (encode (metadata-table) :format format :key-value-metadata (list (cons key "x")))
                   'arrow-schema-error)
          (format nil "~A, ~(~A~)" key format))))
  (ok (signals (encode-ipc (metadata-table) :format :stream :key-value-metadata '(("a" . "b")))
               'arrow-encode-error)
      "a stream has no footer")
  (let ((table (make-hash-table :test #'equal)))
    (setf (gethash "a" table) "b")
    (ok (equal '(("a" . "b")) (arrow-schema-metadata (make-arrow-schema '(("a" :int32)) :metadata table)))
        "a hash table is read as an alist")))

(deftest large-metadata-value
  (let* ((value (make-string (* 1024 1024) :initial-element (code-char #xE9)))
         (table (metadata-table `(("big" . ,value)))))
    (dolist (format '(:arrow :parquet))
      (ok (string= value
                   (cdr (first (arrow-schema-metadata
                                (arrow-table-schema (decode (encode table :format format) :format format))))))
          (format nil "~(~A~)" format)))))

(deftest metadata-in-an-encrypted-footer
  (if (null (find-package '#:crypto-backend-ironclad))
      (skip "no crypto backend loaded")
      (let* ((key (octs 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15))
             (needle (map 'vector #'char-code "visible-in-clear"))
             (table (metadata-table '(("note" . "visible-in-clear"))))
             (clear (encode table :format :parquet :compression :uncompressed))
             (sealed (encode table :format :parquet :compression :uncompressed :footer-key key)))
        (ok (search needle clear))
        (ok (null (search needle sealed)) "not readable without the key")
        (ok (equal "visible-in-clear"
                   (cdr (assoc "note" (parquet-key-value-metadata sealed :footer-key key) :test #'string=)))))))
