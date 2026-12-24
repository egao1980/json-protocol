(in-package #:json-backend-yason)

(defclass yason-backend (json-backend) ())

(defun make-yason-backend ()
  (make-instance 'yason-backend))

(defun use-yason-backend ()
  (prog1 (setf *json-backend* (make-yason-backend))
    (install-serdes-json-hooks)))

(defun %resolve (value)
  "VALUE, or for one outside the mapping what restart USE-VALUE of
UNSUPPORTED-VALUE gives in its place."
  (loop until (json-kind value)
        do (setf value (unsupported-value value)))
  value)

(defun %compound-p (value)
  (member (json-kind value) '(:object :array)))

(defmacro %yason (form)
  "Run FORM, a call into yason. Yason signals plain errors for input it
cannot handle; only those signalled inside FORM become JSON-ENCODE-ERRORs."
  `(with-json-translation (json-encode-error :prefix "yason encode failed" :types (error))
     ,form))

(defstruct (%json-text (:constructor %raw-string (string)))
  "A string yason encodes through WRITE-JSON-STRING, so text is the same
bytes as on every backend: yason itself escapes characters past U+FFFF as
surrogate pairs (#79)."
  (string "" :type string))

(defmethod yason:encode ((text %json-text) &optional (stream *standard-output*))
  (write-json-string (%json-text-string text) stream :hex-case :upper)
  text)

(defun %scalar (value)
  "VALUE as yason encodes a JSON scalar: NIL -> false, :NULL -> null. A value
outside the mapping signals JSON-ENCODE-ERROR."
  (ecase (json-kind value)
    (:null :null)
    (:true t)
    (:false 'yason:false)
    (:string (%raw-string value))
    (:number
     (when (and (floatp value) (float-special value))
       (error 'json-encode-error
              :message (format nil "JSON has no ~(~a~): ~a" (float-special value) value)))
     value)
    ((nil) (%scalar (%resolve value)))))

(defun %emit-compound (value)
  "Write compound VALUE in the current yason:with-output context."
  (if (eq (json-kind value) :object)
      (yason:with-object ()
        (do-json-members (key raw value)
          (let ((v (%resolve raw)))
            (if (%compound-p v)
                (yason:with-object-element ((%raw-string key)) (%emit-compound v))
                (%yason (yason:encode-object-element (%raw-string key) (%scalar v)))))))
      (yason:with-array ()
        (map nil (lambda (raw)
                   (let ((x (%resolve raw)))
                     (if (%compound-p x)
                         (%emit-compound x)
                         (%yason (yason:encode-array-element (%scalar x))))))
             value))))

(defun %encode-value (value stream)
  "Encode VALUE to STREAM. Objects and arrays go through yason's streaming
encoder, so alist order is kept and nested alists stay objects."
  (let ((yason:*symbol-key-encoder* #'yason:encode-symbol-as-lowercase))
    (let ((value (%resolve value)))
      (if (%compound-p value)
          (yason:with-output (stream) (%emit-compound value))
          (%yason (yason:encode (%scalar value) stream))))))

(defmethod backend-encode ((backend yason-backend) value &key stream)
  (with-json-translation (json-encode-error :prefix "yason encode failed")
    (if stream
        (progn (%encode-value value stream) (values))
        (with-output-to-string (out)
          (%encode-value value out)))))

(defun %json-whitespace-p (char)
  (member char '(#\Space #\Tab #\Linefeed #\Return)))

(defun %from-pairs (value policy max-string-length)
  "Yason alists keep all members in order. Symbolic booleans leave NIL for {}."
  (labels ((checked (string)
             (check-decode-limits string :max-string-length max-string-length))
           (convert (v)
             (cond ((eq v 'yason:false) nil)
                   ((eq v 'yason:true) t)
                   ((stringp v) (checked v))
                   ((vectorp v) (map 'vector #'convert v))
                   ((listp v)
                    (let ((object (make-hash-table :test #'equal)))
                      (loop for (key . raw) in v
                            do (store-member object (checked key) (convert raw) policy))
                      object))
                   (t v))))
    (convert value)))

(defun %parse-one-document (text)
  "Parse TEXT as one JSON value: yason stops after the first value, so only
JSON whitespace may follow it (#35)."
  (with-input-from-string (in text)
    (prog1 (with-json-translation (json-parse-error :prefix "yason parse failed" :types (error))
             (yason:parse in
                          :object-as :alist
                          :json-booleans-as-symbols t
                          :json-arrays-as-vectors t
                          :json-nulls-as-keyword t))
      (loop for char = (read-char in nil nil)
            while char
            unless (%json-whitespace-p char)
              do (error 'json-parse-error
                        :message (format nil "trailing content after the JSON value: ~S"
                                         char))))))

(defmethod backend-decode ((backend yason-backend) source
                           &key max-string-length max-depth
                             (duplicate-keys *json-duplicate-keys*))
  "One path for every policy: yason parses to alists, which keep every
member, and repeated names go through STORE-MEMBER. :BACKEND is yason's own
rule, which rejects a repeated name (:ERROR)."
  (let ((*read-default-float-format* 'double-float)
        (text (source-text source)))
    ;; Direct callers can bypass DECODE's depth preflight. Yason recurses
    ;; and a discarded member could hide excess depth.
    (when max-depth
      (check-source-limits text :max-depth max-depth))
    (%from-pairs (%parse-one-document text)
                 (if (eq duplicate-keys :backend) :error duplicate-keys)
                 max-string-length)))
