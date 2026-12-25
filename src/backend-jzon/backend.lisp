(in-package #:json-backend-jzon)

(defclass jzon-backend (json-backend) ())

(defun make-jzon-backend ()
  (make-instance 'jzon-backend))

(defun use-jzon-backend ()
  "Bind *JSON-BACKEND* to a fresh jzon backend. Returns the backend."
  (prog1 (setf *json-backend* (make-jzon-backend))
    (install-serdes-json-hooks)))

(defun %write (writer value)
  "Write VALUE with jzon WRITER per the json-protocol mapping (JSON-KIND,
JSON-MEMBERS, JSON-VALUE): an alist in alist order (first occurrence of a key
wins), a hash-table in code point order of its keys. Nothing goes through an
intermediate hash-table, and nothing outside the mapping reaches jzon."
  (with-json-value (value value)
    (ecase (json-kind value)
      (:null (com.inuoe.jzon:write-value writer 'null))
      (:true (com.inuoe.jzon:write-value writer t))
      (:false (com.inuoe.jzon:write-value writer nil))
      (:string (com.inuoe.jzon:write-value writer value))
      (:number
       (when (and (floatp value) (float-special value))
         (error 'json-encode-error
                :message (format nil "JSON has no ~(~a~): ~a" (float-special value) value)))
       (com.inuoe.jzon:write-value writer value))
      (:object
       (com.inuoe.jzon:with-object writer
         (do-json-members (key v value)
           (com.inuoe.jzon:write-key writer key)
           (%write writer v))))
      (:array
       (com.inuoe.jzon:with-array writer
         (map nil (lambda (x) (%write writer x)) value))))))

(defun %stringify (value stream)
  ;; No jzon depth cap (its default is 128): *JSON-MAX-DEPTH* bounds every
  ;; writer in CALL-WITH-JSON-VALUE (#103).
  (com.inuoe.jzon:with-writer (writer :stream stream :max-depth nil)
    (%write writer value)))

(declaim (inline %jzon-scalar))

(defun %jzon-scalar (value)
  "Normalize JSON null and reject non-finite results of numeric overflow."
  (cond ((eq value 'null) :null)
        ;; ECL can return an infinity for 1e400 without signalling overflow.
        ((and (floatp value)
              (not (<= most-negative-long-float value most-positive-long-float)))
         (error 'json-parse-error :message "JSON number outside the floating-point range"))
        (t value)))

(defmethod backend-encode ((backend jzon-backend) value &key stream)
  (with-json-translation (json-encode-error :prefix "jzon encode failed"
                                            :types (com.inuoe.jzon:json-error))
    (if stream
        (progn (%stringify value stream) (values))
        (with-output-to-string (out)
          (%stringify value out)))))

(defun %jzon-max-string-length (n)
  "jzon :max-string-length for protocol limit N (NIL: none). jzon's own
default is 1 MiB, so NIL must be passed explicitly (#25)."
  (cond ((null n) nil)
        ((< n 1) 1) ; jzon needs >= 1; a limit of 0 is checked after parsing
        (t (min n (1- array-dimension-limit)))))

(defmacro %with-jzon-errors ((&key (limit '(values :max-string-length nil))) &body body)
  "Run BODY, jzon's conditions and foreign errors translated to
JSON-PARSE-ERROR. jzon names no limit in its limit condition, so the caller
says which one tripped: LIMIT is evaluated after a jzon limit error is
signalled and returns the limit's kind and value."
  (let ((e (gensym "E")) (kind (gensym "KIND")) (value (gensym "VALUE")))
    `(with-json-translation (json-parse-error :prefix "jzon parse failed"
                                              :types (com.inuoe.jzon:json-error))
       (handler-bind ((com.inuoe.jzon:json-parse-limit-error
                        (lambda (,e)
                          (multiple-value-bind (,kind ,value) ,limit
                            (translate-json-error ,e 'json-parse-limit-error
                                                  :prefix "jzon parse failed"
                                                  :limit ,kind :value ,value)))))
         ,@body))))

(defun %build-value (next-event policy)
  "One value from the events NEXT-EVENT returns as (values EVENT VALUE), with
jzon's event names and scalars already converted. Members are stored through
STORE-MEMBER under :DUPLICATE-KEYS POLICY. :EOF at the end of input, or when
an end event closes no open container. The one value builder of DECODE and
PARSE-NEXT-ELEMENT (#104)."
  ;; STACK: open containers, innermost first, as (:array . reversed elements)
  ;; or (object . pending name).
  (let ((stack nil))
    (loop
      (multiple-value-bind (event value) (funcall next-event)
        (flet ((add (v)
                 (let ((top (first stack)))
                   (cond ((null top) (return v))
                         ((eq (car top) :array) (push v (cdr top)))
                         (t (store-member (car top) (cdr top) v policy))))))
          (ecase event
            ((nil) (return :eof))
            (:value (add value))
            (:begin-array (push (cons :array nil) stack))
            (:begin-object (push (cons (make-hash-table :test #'equal) nil) stack))
            (:object-key
             (unless stack
               (error 'json-parse-error :message "no JSON value at an object name"))
             (setf (cdr (first stack)) value))
            ((:end-array :end-object)
             (let ((top (pop stack)))
               (cond ((null top) (return :eof))
                     ((eq (car top) :array) (add (coerce (nreverse (cdr top)) 'vector)))
                     (t (add (car top))))))))))))

(defun %parse-members (text policy max-string-length max-depth)
  "Build one value from Jzon events, before a hash table collapses repeated names."
  (let ((depth 0)
        (limit (min (or max-depth #xffff) #xffff)))
    (%with-jzon-errors (:limit (values :max-string-length max-string-length))
      (com.inuoe.jzon:with-parser
          (parser text :max-string-length (%jzon-max-string-length max-string-length))
        (flet ((next ()
                 (multiple-value-bind (event value) (com.inuoe.jzon:parse-next parser)
                   (when (and (eql max-string-length 0) (stringp value))
                     (check-decode-limits value :max-string-length 0))
                   (case event
                     ((:begin-object :begin-array)
                      (when (> (incf depth) limit)
                        (error 'json-parse-limit-error
                               :limit :max-depth :value limit
                               :message (format nil "max-depth ~D exceeded" limit))))
                     ((:end-object :end-array) (decf depth))
                     (:value (setf value (%jzon-scalar value))))
                   (values event value))))
          (let ((root (%build-value #'next policy)))
            (when (next)
              (error 'json-parse-error :message "text after the JSON value"))
            root))))))

(defmethod backend-decode ((backend jzon-backend) source
                           &key max-string-length max-depth
                             (duplicate-keys *json-duplicate-keys*))
  "One path for every policy: values are built from jzon's events, and
repeated names go through STORE-MEMBER. :BACKEND keeps the last value, as
jzon:parse does."
  (let ((*read-default-float-format* 'double-float))
    (%parse-members (source-text source) duplicate-keys max-string-length max-depth)))

;; The stack default: loading selects jzon only when no backend is selected,
;; so load order never replaces a caller's choice (#64).
(unless *json-backend* (use-jzon-backend))
