(in-package #:json-backend-yason)

(defclass yason-backend (json-backend) ())

(defun make-yason-backend ()
  (make-instance 'yason-backend))

(defun use-yason-backend ()
  (prog1 (setf *json-backend* (make-yason-backend))
    (install-serdes-json-hooks)))

(defun %object-key (key)
  "JSON member name for an alist or hash-table KEY: a string as is, a symbol
downcased (:foo-bar → \"foo-bar\")."
  (if (stringp key) key (string-downcase (string key))))

(defun %alist-object-p (value)
  "True when VALUE is a non-empty alist whose keys are strings or symbols."
  (and (consp value)
       (every (lambda (c)
                (and (consp c) (or (stringp (car c)) (symbolp (car c)))))
              value)))

(defun %compound-p (value)
  (and (not (stringp value))
       (or (hash-table-p value) (consp value) (vectorp value))))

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
  "VALUE as yason encodes a JSON scalar: NIL → false, :NULL → null."
  (cond ((eq value :null) :null)
        ((null value) 'yason:false)
        ((and (floatp value) (float-special value))
         (error 'json-encode-error
                :message (format nil "JSON has no ~(~a~): ~a" (float-special value) value)))
        ((stringp value) (%raw-string value))
        (t value)))

(defun %sorted-members (table)
  "Members of hash-table TABLE as (key-string . value), sorted by code point
on the key strings (CODE-POINT<), so output never depends on MAPHASH order or
on the Lisp's string representation. Two keys naming the same member (:a and
\"a\") signal JSON-ENCODE-ERROR."
  (let ((members '()))
    (maphash (lambda (k v) (push (cons (%object-key k) v) members)) table)
    (setf members (sort members #'code-point< :key #'car))
    (loop for (a b) on members
          when (and b (string= (car a) (car b)))
            do (error 'json-encode-error
                      :message (format nil "hash-table keys collide on member ~s"
                                       (car a))))
    members))

(defun %members (value fn)
  "Call FN with each (key value) of object VALUE: an alist in alist order,
first occurrence of a key wins; a hash-table in sorted key order (STRING<)."
  (if (hash-table-p value)
      (loop for (key . v) in (%sorted-members value)
            do (funcall fn key v))
      (let ((seen (make-hash-table :test #'equal)))
        (loop for (k . v) in value
              for key = (%object-key k)
              unless (gethash key seen)
                do (setf (gethash key seen) t)
                   (funcall fn key v)))))

(defun %emit-compound (value)
  "Write compound VALUE in the current yason:with-output context."
  (if (or (hash-table-p value) (%alist-object-p value))
      (yason:with-object ()
        (%members value
                  (lambda (key v)
                    (if (%compound-p v)
                        (yason:with-object-element ((%raw-string key)) (%emit-compound v))
                        (%yason (yason:encode-object-element (%raw-string key) (%scalar v)))))))
      (yason:with-array ()
        (map nil (lambda (x)
                   (if (%compound-p x)
                       (%emit-compound x)
                       (%yason (yason:encode-array-element (%scalar x)))))
             value))))

(defun %encode-value (value stream)
  "Encode VALUE to STREAM. Objects and arrays go through yason's streaming
encoder, so alist order is kept and nested alists stay objects."
  (let ((yason:*symbol-key-encoder* #'yason:encode-symbol-as-lowercase))
    (if (%compound-p value)
        (yason:with-output (stream) (%emit-compound value))
        (%yason (yason:encode (%scalar value) stream)))))

(defmethod backend-encode ((backend yason-backend) value &key stream)
  (with-json-translation (json-encode-error :prefix "yason encode failed")
    (if stream
        (progn (%encode-value value stream) (values))
        (with-output-to-string (out)
          (%encode-value value out)))))

(defun %from-yason (value)
  (cond
    ((eq value :null) :null)
    ((eq value 'null) :null)
    ((null value) nil) ; JSON false — before LISTP (NIL is a list)
    ((stringp value) value) ; before vectorp — strings are vectors
    ((hash-table-p value)
     (let ((out (make-hash-table :test #'equal)))
       (maphash (lambda (k v) (setf (gethash k out) (%from-yason v))) value)
       out))
    ((vectorp value)
     (map 'vector #'%from-yason value))
    ((consp value)
     ;; yason may return lists for arrays depending on options
     (map 'vector #'%from-yason value))
    (t value)))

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
                            for name = (checked key)
                            for child = (convert raw)
                            for present = (nth-value 1 (gethash name object))
                            do (when (and present (eq policy :error))
                                 (error 'json-parse-error
                                        :message (format nil "Duplicate JSON name ~A" name)))
                               (unless (and present (eq policy :first))
                                 (setf (gethash name object) child)))
                      object))
                   (t v))))
    (convert value)))

(defun %parse-one-document (text &key pairs)
  "Parse TEXT as one JSON value: yason stops after the first value, so only
JSON whitespace may follow it (#35)."
  (with-input-from-string (in text)
    (prog1 (with-json-translation (json-parse-error :prefix "yason parse failed" :types (error))
             (yason:parse in
                          :object-as (if pairs :alist :hash-table)
                          :json-booleans-as-symbols pairs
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
  (let ((*read-default-float-format* 'double-float)
        (text (source-text source)))
    (if (eq duplicate-keys :backend)
        (check-decode-limits (%from-yason (%parse-one-document text))
                             :max-string-length max-string-length
                             :max-depth max-depth)
        (progn
          ;; Direct callers can bypass DECODE's depth preflight. Yason
          ;; recurses and a discarded member could hide excess depth.
          (when max-depth
            (check-source-limits text :max-depth max-depth))
          (%from-pairs (%parse-one-document text :pairs t)
                       duplicate-keys max-string-length)))))
