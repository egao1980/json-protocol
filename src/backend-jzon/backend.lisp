(in-package #:json-backend-jzon)

(defclass jzon-backend (json-backend) ())

(defun make-jzon-backend ()
  (make-instance 'jzon-backend))

(defun use-jzon-backend ()
  "Bind *JSON-BACKEND* to a fresh jzon backend. Returns the backend."
  (prog1 (setf *json-backend* (make-jzon-backend))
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

(defun %write (writer value)
  "Write VALUE with jzon WRITER per the json-protocol mapping. An alist is
written as an object in alist order (first occurrence of a key wins); a
hash-table in code point order of its keys (CODE-POINT<). Nothing goes
through an intermediate hash-table."
  (cond
    ((eq value :null) (com.inuoe.jzon:write-value writer 'null))
    ((null value) (com.inuoe.jzon:write-value writer nil))
    ((stringp value) (com.inuoe.jzon:write-value writer value)) ; strings are vectors
    ((hash-table-p value)
     (com.inuoe.jzon:with-object writer
       (loop for (key . v) in (%sorted-members value)
             do (com.inuoe.jzon:write-key writer key)
                (%write writer v))))
    ((%alist-object-p value)
     (let ((seen (make-hash-table :test #'equal)))
       (com.inuoe.jzon:with-object writer
         (loop for (k . v) in value
               for key = (%object-key k)
               unless (gethash key seen)
                 do (setf (gethash key seen) t)
                    (com.inuoe.jzon:write-key writer key)
                    (%write writer v)))))
    ((or (consp value) (vectorp value))
     (com.inuoe.jzon:with-array writer
       (map nil (lambda (x) (%write writer x)) value)))
    (t
     (when (and (floatp value) (float-special value))
       (error 'json-encode-error
              :message (format nil "JSON has no ~(~a~): ~a" (float-special value) value)))
     (com.inuoe.jzon:write-value writer value))))

(defun %stringify (value stream)
  (com.inuoe.jzon:with-writer (writer :stream stream)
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

(defun %from-jzon (value)
  "Copy jzon's VALUE with CL:NULL mapped to :null. Iterative: depth costs no
stack, so jzon's own cap (65535) is safe here (#52)."
  (flet ((container-p (v)
           (or (hash-table-p v) (and (vectorp v) (not (stringp v)))))
         (shell (v)
           (if (hash-table-p v)
               (make-hash-table :test #'equal :size (hash-table-count v))
               (make-array (length v)))))
    (if (not (container-p value))
        (%jzon-scalar value)
        (let* ((root (shell value))
               (work (list (cons value root))))
          (loop while work do
            (destructuring-bind (from . to) (pop work)
              (flet ((convert (v)
                       (if (container-p v)
                           (let ((copy (shell v)))
                             (push (cons v copy) work)
                             copy)
                           (%jzon-scalar v))))
                (if (hash-table-p from)
                    (maphash (lambda (k v) (setf (gethash k to) (convert v))) from)
                    (loop for v across from
                          for i from 0
                          do (setf (svref to i) (convert v)))))))
          root))))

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

(defun %jzon-max-depth (n)
  "jzon :max-depth for protocol limit N. jzon's default is 128; NIL gives its
cap, 65535."
  (cond ((null n) nil)
        ((< n 1) 1)
        (t (min n #xFFFF))))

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

(defun %native-limit (text max-string-length max-depth)
  "The limit jzon:parse of TEXT tripped, as kind and value: depth when no
string limit was given or TEXT nests past MAX-DEPTH (NIL: jzon's cap), else
string length."
  (let ((depth (or (%jzon-max-depth max-depth) #xFFFF)))
    (if (or (null max-string-length)
            (handler-case (progn (check-source-limits text :max-depth depth) nil)
              (json-parse-limit-error () t)))
        (values :max-depth depth)
        (values :max-string-length max-string-length))))

(defun %parse-members (text policy max-string-length max-depth)
  "Build one value from Jzon events, before a hash table collapses repeated names."
  ;; The stack holds objects and reversed lists of array elements. A pending
  ;; name sits immediately above its object until its entire value is read.
  (let ((stack nil) (root nil) (depth 0)
        (limit (min (or max-depth #xffff) #xffff)))
    (flet ((attach (value)
             (cond ((null stack) (setf root value))
                   ((stringp (first stack))
                    (let* ((name (pop stack))
                           (object (first stack))
                           (present (nth-value 1 (gethash name object))))
                      (when (and present (eq policy :error))
                        (error 'json-parse-error
                               :message (format nil "Duplicate JSON name ~A" name)))
                      (unless (and present (eq policy :first))
                        (setf (gethash name object) value))))
                   (t (push value (first stack))))))
      (%with-jzon-errors (:limit (values :max-string-length max-string-length))
        (com.inuoe.jzon:with-parser
            (parser text :max-string-length (%jzon-max-string-length max-string-length))
          (loop
            (multiple-value-bind (event value) (com.inuoe.jzon:parse-next parser)
              (when (and (eql max-string-length 0) (stringp value))
                (check-decode-limits value :max-string-length 0))
              (ecase event
                ((nil) (return root))
                ((:begin-object :begin-array)
                 (when (> (incf depth) limit)
                   (error 'json-parse-limit-error
                          :limit :max-depth :value limit
                          :message (format nil "max-depth ~D exceeded" limit)))
                 (push (when (eq event :begin-object) (make-hash-table :test #'equal)) stack))
                (:object-key (push value stack))
                (:value (attach (%jzon-scalar value)))
                (:end-object (decf depth) (attach (pop stack)))
                (:end-array (decf depth) (attach (coerce (nreverse (pop stack)) 'vector)))))))))))

(defmethod backend-decode ((backend jzon-backend) source
                           &key max-string-length max-depth
                             (duplicate-keys *json-duplicate-keys*))
  (let ((*read-default-float-format* 'double-float)
        (text (source-text source)))
    ;; Native parsing keeps the last value. At string limit zero it
    ;; could overwrite a one-character string before we check it.
    (if (or (member duplicate-keys '(:first :error))
            (eql max-string-length 0) (eql max-depth 0))
        (%parse-members text duplicate-keys max-string-length max-depth)
        (%with-jzon-errors (:limit (%native-limit text max-string-length max-depth))
          (%from-jzon
           (com.inuoe.jzon:parse
            text
            :max-string-length (%jzon-max-string-length max-string-length)
            :max-depth (%jzon-max-depth max-depth)))))))

;; The stack default: loading selects jzon only when no backend is selected,
;; so load order never replaces a caller's choice (#64).
(unless *json-backend* (use-jzon-backend))
