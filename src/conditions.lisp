(in-package #:json-protocol)

(define-condition json-error (error)
  ((message :initarg :message :reader json-error-message :initform nil)
   (cause :initarg :cause :reader json-error-cause :initform nil
          :documentation "The backend or encoding condition behind this one, or NIL."))
  (:report (lambda (c s)
             (format s "JSON error~@[: ~a~]" (json-error-message c)))))

(define-condition json-parse-error (json-error) ())
(define-condition json-encode-error (json-error) ())
(define-condition json-limit-error (json-error) ())

(define-condition json-parse-limit-error (json-parse-error json-limit-error)
  ((limit :initarg :limit :reader json-limit-error-limit :initform nil
          :documentation ":MAX-STRING-LENGTH, :MAX-DEPTH or :MAX-NUMBER-LENGTH.")
   (value :initarg :value :reader json-limit-error-value :initform nil
          :documentation "The limit in force."))
  (:documentation "DECODE input exceeds a limit (see *JSON-MAX-STRING-LENGTH*,
*JSON-MAX-DEPTH* and *JSON-MAX-NUMBER-LENGTH*). A JSON-PARSE-ERROR, so
callers that map parse failures (JSON-RPC -32700) keep working, and a
JSON-LIMIT-ERROR."))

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
