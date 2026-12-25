(in-package #:json-protocol)

(define-condition json-error (error)
  ((message :initarg :message :reader %json-error-message :initform nil)
   (cause :initarg :cause :reader json-error-cause :initform nil
          :documentation "The backend or encoding condition behind this one, or NIL."))
  (:report (lambda (c s)
             (format s "JSON error~@[: ~a~]" (%json-error-message c)))))

(defun json-error-message (condition)
  "The text of CONDITION, a JSON-ERROR: the :MESSAGE it was made with, else
its report. Handlers that need the name, the value or the limit read the
condition's slots (JSON-DUPLICATE-NAME-ERROR-NAME, JSON-ERROR-DATUM,
JSON-LIMIT-ERROR-LIMIT), not this text."
  (or (%json-error-message condition)
      (let ((*print-escape* nil)) (princ-to-string condition))))

(define-condition json-parse-error (json-error) ())
(define-condition json-encode-error (json-error) ())
(define-condition json-limit-error (json-error)
  ((limit :initarg :limit :reader json-limit-error-limit :initform nil
          :documentation ":MAX-STRING-LENGTH, :MAX-DEPTH or :MAX-NUMBER-LENGTH.")
   (value :initarg :value :reader json-limit-error-value :initform nil
          :documentation "The limit in force."))
  (:documentation "Input or output passes a limit."))

(define-condition json-parse-limit-error (json-parse-error json-limit-error) ()
  (:documentation "DECODE input exceeds a limit (see *JSON-MAX-STRING-LENGTH*,
*JSON-MAX-DEPTH* and *JSON-MAX-NUMBER-LENGTH*). A JSON-PARSE-ERROR, so
callers that map parse failures (JSON-RPC -32700) keep working, and a
JSON-LIMIT-ERROR."))

(define-condition json-encode-limit-error (json-encode-error json-limit-error) ()
  (:documentation "ENCODE met arrays and objects nested deeper than *JSON-MAX-DEPTH*
(limit :MAX-DEPTH), on every backend and style."))

(define-condition json-duplicate-name-error (json-parse-error)
  ((name :initarg :name :reader json-duplicate-name-error-name
         :documentation "The member name, after decoding escapes."))
  (:report (lambda (c s)
             (format s "Duplicate JSON name ~a" (json-duplicate-name-error-name c))))
  (:documentation "An object repeats a member name under :DUPLICATE-KEYS :ERROR."))

(define-condition json-syntax-error (json-parse-error serdes-protocol:serdes-syntax-error) ()
  (:report (lambda (c s)
             (format s "JSON syntax error at position ~d (line ~d, column ~d)~:[~;, end of input~]~@[: ~a~]"
                     (serdes-protocol:serdes-parse-error-position c)
                     (serdes-protocol:serdes-parse-error-line c)
                     (serdes-protocol:serdes-parse-error-column c)
                     (serdes-protocol:serdes-syntax-error-eof-p c)
                     (%json-error-message c))))
  (:documentation "Malformed JSON text (#93): DECODE and DECODE-OCTETS signal it on every
backend. Readers are serdes-protocol's: SERDES-PARSE-ERROR-POSITION (0-based
characters into the decoded text), -LINE (1-based), -COLUMN (0-based),
SERDES-SYNTAX-ERROR-EOF-P. JSON-ERROR-CAUSE and SERDES-ERROR-CAUSE give the
backend's own condition, or NIL when the backend signalled none. Strict DECODE
offers SERDES-PROTOCOL:CLOSE-DOCUMENT with it when a value began."))

(define-condition json-datum-error (json-encode-error)
  ((datum :initarg :datum :reader json-error-datum
          :documentation "The value or key ENCODE could not write."))
  (:documentation "ENCODE met a value or key it cannot write."))

(define-condition json-unsupported-value-error (json-datum-error) ()
  (:report (lambda (c s) (format s "cannot encode ~s as JSON" (json-error-datum c))))
  (:documentation "A value with no mapping: JSON-KIND is NIL and no JSON-VALUE
method gives a value in its place."))

(define-condition json-key-error (json-datum-error)
  ((collision :initarg :collision :initform nil :reader json-key-error-collision-p
              :documentation "True when DATUM, a member name, is named by two keys."))
  (:report (lambda (c s)
             (if (json-key-error-collision-p c)
                 (format s "hash-table keys collide on member ~s" (json-error-datum c))
                 (format s "object key ~s is not a string, symbol or integer"
                         (json-error-datum c)))))
  (:documentation "An object key that names no member, or two keys of one
hash-table that name the same member (:a and \"a\")."))

(define-condition json-circular-value-error (json-unsupported-value-error) ()
  (:report (lambda (c s) (format s "~s contains itself; JSON cannot encode it"
                                 (json-error-datum c))))
  (:documentation "ENCODE reached a value again while writing its own members: an
array, object, structure or other object that contains itself. DATUM is that
value; restart USE-VALUE writes another value where the cycle closes."))

(defun unsupported-value (datum &key (class 'json-unsupported-value-error))
  "Signal CLASS, a JSON-UNSUPPORTED-VALUE-ERROR, for DATUM. Restart USE-VALUE
returns the value to write in its place. The default JSON-VALUE method calls
it for a value that has no mapping."
  (restart-case (error class :datum datum)
    (use-value (replacement)
      :report "Write another value in its place."
      :interactive (lambda ()
                     (format *query-io* "~&Value to write: ")
                     (list (eval (read *query-io*))))
      replacement)))

(defun store-member (object name value policy)
  "Store VALUE under NAME in hash-table OBJECT, a decoded JSON object, as
:DUPLICATE-KEYS POLICY says when NAME is already there: :FIRST keeps the
stored value, :ERROR signals JSON-DUPLICATE-NAME-ERROR, anything else
stores VALUE. Under :ERROR, restart CONTINUE keeps the stored value and
USE-VALUE stores the value given. Returns the value stored."
  (multiple-value-bind (old present) (gethash name object)
    (setf (gethash name object)
          (cond ((not present) value)
                ((eq policy :first) old)
                ((eq policy :error)
                 (restart-case (error 'json-duplicate-name-error :name name)
                   (continue ()
                     :report "Keep the first value."
                     old)
                   (use-value (replacement)
                     :report "Store another value."
                     replacement)))
                (t value)))))

(deftype json-foreign-error ()
  "Conditions a backend's input or output can raise below the JSON library:
reader and arithmetic errors (1e400), stream errors and invalid text.
WITH-JSON-TRANSLATION translates these; a TYPE-ERROR, an unbound slot or
any other programming error is not one."
  '(or reader-error arithmetic-error stream-error encoding-protocol:encoding-error))

(defun translate-json-error (condition class &rest initargs &key prefix &allow-other-keys)
  "Signal CLASS, a JSON-ERROR, for foreign CONDITION, with CONDITION as its
cause and its text, after PREFIX, as the message. INITARGS go to CLASS.
Call it from a HANDLER-BIND handler: the stack is not unwound, so restarts
established where CONDITION was signalled stay available to the caller."
  (let ((initargs (loop for (key value) on initargs by #'cddr
                        unless (eq key :prefix) collect key and collect value)))
    (apply #'error class
           :cause condition
           :message (format nil "~@[~a: ~]~a" prefix condition)
           initargs)))

(defmacro with-json-translation ((class &key prefix types) &body body)
  "Run BODY. A JSON-FOREIGN-ERROR, or a condition of one of TYPES (not
evaluated: a backend library's own condition types), signalled in BODY
signals CLASS through TRANSLATE-JSON-ERROR, inside the dynamic extent of the
original signal. A JSON-ERROR passes through untouched, as does any other
condition."
  (let ((c (gensym "CONDITION")) (fn (gensym "TRANSLATE")))
    `(flet ((,fn (,c)
              (unless (typep ,c 'json-error)
                (translate-json-error ,c ',class :prefix ,prefix))))
       (handler-bind ((json-foreign-error #',fn)
                      ,@(mapcar (lambda (type) `(,type #',fn)) types))
         ,@body))))
