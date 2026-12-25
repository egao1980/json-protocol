(in-package #:json-protocol)

;;; The Lisp -> JSON mapping, once, for every writer: the compact backends
;;; and WRITE-PYTHON-JSON ask JSON-KIND what a value is and JSON-MEMBERS for
;;; an object's members, and keep only how they write them (#68).

(defun %proper-list-p (value)
  "True when VALUE is a proper list; a circular list is not (#103)."
  (loop for slow = value then (cdr slow)
        for fast = value then (cddr fast)
        for started = nil then t
        do (cond ((null fast) (return t))
                 ((atom fast) (return nil))
                 ((null (cdr fast)) (return t))
                 ((atom (cdr fast)) (return nil))
                 ((and started (eq fast slow)) (return nil)))))

(defun %alist-p (value)
  "True when VALUE is a non-empty proper list of conses whose cars are
strings or symbols."
  (and (consp value)
       (%proper-list-p value)
       (every (lambda (c)
                (and (consp c) (or (stringp (car c)) (symbolp (car c)))))
              value)))

(defun json-kind (value)
  "What VALUE is in the Lisp -> JSON mapping: :NULL (the keyword :NULL), :TRUE
(T), :FALSE (NIL), :STRING, :NUMBER (a real: integer, float or ratio),
:OBJECT (a hash-table, or a non-empty alist whose keys are strings or
symbols), :ARRAY (any other proper list, or a vector), or NIL for a value
outside the mapping (other symbols, characters, complex numbers, dotted
lists, structures and other objects): writers write JSON-VALUE of those.
Tested in this order: NIL before lists, strings before vectors, alists
before lists."
  (cond ((eq value :null) :null)
        ((eq value t) :true)
        ((null value) :false)
        ((stringp value) :string)
        ((realp value) :number)
        ((hash-table-p value) :object)
        ((consp value)
         (cond ((%alist-p value) :object)
               ((%proper-list-p value) :array)))
        ((vectorp value) :array)))

(defun json-member-name (key)
  "JSON member name for an object KEY: a string as is, a symbol downcased
(:foo-bar -> \"foo-bar\"), an integer in decimal (as json.dumps writes int
keys of a dict). Any other key signals JSON-ENCODE-ERROR."
  (typecase key
    (string key)
    (symbol (string-downcase (symbol-name key)))
    (integer (format nil "~D" key))
    (t (error 'json-key-error :datum key))))

(defun code-point< (a b)
  "STRING< by code point, as Python sorts str and JSON objects sort their
members on every backend. Where strings are UTF-16 (ABCL) a surrogate pair
counts as its code point, so it sorts after U+E000-U+FFFF."
  (if (> char-code-limit #x10000)
      (and (string< a b) t)
      (let ((x (encoding-protocol:string-code-points a))
            (y (encoding-protocol:string-code-points b)))
        (loop
          (cond ((null x) (return (not (null y))))
                ((null y) (return nil))
                ((/= (car x) (car y)) (return (< (car x) (car y)))))
          (pop x)
          (pop y)))))

(defun json-members (object &key sort-keys)
  "Members of OBJECT (JSON-KIND :OBJECT) as a fresh list of (name . value),
names from JSON-MEMBER-NAME. An alist keeps its order and the first
occurrence of a name; with SORT-KEYS it is then sorted by code point
(CODE-POINT<), stably. A hash-table is always sorted by code point, never in
MAPHASH order; two keys naming the same member (:a and \"a\") signal
JSON-ENCODE-ERROR."
  (if (hash-table-p object)
      (let ((members '()))
        (maphash (lambda (k v) (push (cons (json-member-name k) v) members)) object)
        (setf members (sort members #'code-point< :key #'car))
        (loop for (a b) on members
              when (and b (string= (car a) (car b)))
                do (error 'json-key-error :datum (car a) :collision t))
        members)
      (let ((seen (make-hash-table :test #'equal))
            (members '()))
        (loop for (k . v) in object
              for name = (json-member-name k)
              unless (gethash name seen)
                do (setf (gethash name seen) t)
                   (push (cons name v) members))
        (setf members (nreverse members))
        (if sort-keys
            (stable-sort members #'code-point< :key #'car)
            members))))

(defmacro do-json-members ((name value object &key sort-keys) &body body)
  "Run BODY with NAME and VALUE bound to each member of OBJECT in turn, in
the order JSON-MEMBERS gives them. Returns NIL."
  (let ((member (gensym "MEMBER")))
    `(dolist (,member (json-members ,object :sort-keys ,sort-keys))
       (let ((,name (car ,member)) (,value (cdr ,member)))
         ,@body))))

;;; Values outside the mapping (#83). jzon's output for them is the
;;; default; JSON-VALUE holds it for every writer, and callers specialise it.

(defgeneric json-value (object)
  (:documentation "The value to write in place of OBJECT, which JSON-KIND does
not cover. Every writer (each backend, both styles) calls it and writes what
it returns; that may again be a value outside the mapping, which goes
through JSON-VALUE in turn. Specialise it for your own classes, or to change
a default below. Default methods (jzon's output):
- CL:NULL -> :NULL (null).
- other symbols -> SYMBOL-NAME, package dropped, case kept (:foo -> \"FOO\").
- characters -> a one-character string.
- pathnames -> the native namestring.
- arrays of rank /= 1 -> nested vectors (rank 0: the element).
- structures and standard objects -> an object of their bound slots, in
  CLOSER-MOP:CLASS-SLOTS order, named like jzon: the slot name downcased
  unless it has a lower-case letter. A slot holding NIL writes false when
  its type is BOOLEAN, [] when LIST, else null. No bound slots: {}.
- complex numbers -> JSON-COMPLEX-VALUE, which has no default method.
- anything else (dotted lists, functions, ...) signals
  JSON-UNSUPPORTED-VALUE-ERROR via UNSUPPORTED-VALUE; restart USE-VALUE
  gives the value to write instead.
A method that returns OBJECT itself maps it to nothing (the same error)."))

(defmethod json-value (object)
  (unsupported-value object))

(defgeneric json-complex-value (number)
  (:documentation "The value to write in place of complex NUMBER; JSON-VALUE
calls it for every complex number. There is no default method: JSON has no
form for a complex number, so you choose one by defining a method, e.g.

  (defmethod json-complex-value ((n complex))
    (vector (realpart n) (imagpart n)))      ; #c(1 2) -> [1,2]

With no applicable method it signals JSON-UNSUPPORTED-VALUE-ERROR (restart
USE-VALUE), the same on every writer."))

(defmethod no-applicable-method ((function (eql #'json-complex-value)) &rest arguments)
  (unsupported-value (first arguments)))

(defmethod json-value ((object complex))
  (json-complex-value object))

(defmethod json-value ((object symbol))
  (if (eq object 'null) :null (symbol-name object)))

(defmethod json-value ((object character))
  (string object))

(defmethod json-value ((object pathname))
  (uiop:native-namestring object))

(defmethod json-value ((object array))
  (labels ((build (dimensions subscripts)
             (if (null dimensions)
                 (apply #'aref object (reverse subscripts))
                 (let ((v (make-array (first dimensions))))
                   (dotimes (i (first dimensions) v)
                     (setf (svref v i) (build (rest dimensions) (cons i subscripts))))))))
    (build (array-dimensions object) '())))

(defun %slot-member-name (name)
  "jzon's member name for slot NAME: the symbol name, downcased unless it has
a lower-case letter."
  (let ((s (symbol-name name)))
    (if (some #'lower-case-p s) s (string-downcase s))))

(defun %slot-nil (type)
  "What a slot of TYPE holding NIL writes: NIL (false) for BOOLEAN, an empty
vector ([]) for LIST, else :NULL."
  (flet ((same-type-p (a b) (and (subtypep a b) (subtypep b a))))
    (cond ((same-type-p type 'boolean) nil)
          ((same-type-p type 'list) #())
          (t :null))))

(defun %slot-members (object)
  "OBJECT's bound slots as an alist of (name . value), or an empty hash-table
when none is bound."
  (let ((class (class-of object)))
    (closer-mop:ensure-finalized class)
    (or (loop for slot in (closer-mop:class-slots class)
              for name = (closer-mop:slot-definition-name slot)
              when (slot-boundp object name)
                collect (cons (%slot-member-name name)
                              (or (slot-value object name)
                                  (%slot-nil (closer-mop:slot-definition-type slot)))))
        (make-hash-table :test #'equal))))

(defmethod json-value ((object structure-object))
  (%slot-members object))

(defmethod json-value ((object standard-object))
  (%slot-members object))

(defvar *json-max-depth* 512
  "Deepest array/object nesting DECODE accepts and ENCODE writes, or NIL for
no limit. The default, 512, stops hostile input before any recursion; with
NIL a backend may still have a cap (jzon's is 65535), and a recursive parser
or writer may exhaust the stack on very deep values. ENCODE signals
JSON-ENCODE-LIMIT-ERROR past it; a value that contains itself signals
JSON-CIRCULAR-VALUE-ERROR with or without a limit.")

(defvar *json-value-path* '()
  "Values being written whose members are being written, innermost first:
arrays, objects and values outside the mapping. A value met again inside
itself is circular.")

(defvar *json-encode-depth* 0
  "Arrays and objects open around the value being written.")

(defun %encode-depth-error (max-depth)
  (error 'json-encode-limit-error
         :limit :max-depth :value max-depth
         :message (format nil "max-depth ~d exceeded" max-depth)))

(defun call-with-json-value (function value)
  "Call FUNCTION with VALUE when JSON-KIND covers it, else with what
JSON-VALUE gives in its place, repeated until JSON-KIND covers it. Writers
call it on every value and write the members of the result inside FUNCTION.
An array or object, or a value outside the mapping, met again inside itself
signals JSON-CIRCULAR-VALUE-ERROR (restart USE-VALUE) instead of recursing
forever; arrays and objects nested deeper than *JSON-MAX-DEPTH* signal
JSON-ENCODE-LIMIT-ERROR (#103). Returns FUNCTION's values."
  (let ((path *json-value-path*))
    (loop
      (let ((kind (json-kind value)))
        (cond ((member kind '(:null :true :false :string :number))
               (return (if (eq path *json-value-path*)
                           (funcall function value)
                           (let ((*json-value-path* path))
                             (funcall function value)))))
              ((member value path :test #'eq)
               (setf value (unsupported-value value :class 'json-circular-value-error)))
              (kind
               (let ((max-depth *json-max-depth*))
                 (when (and max-depth (>= *json-encode-depth* max-depth))
                   (%encode-depth-error max-depth)))
               (return (let ((*json-value-path* (cons value path))
                             (*json-encode-depth* (1+ *json-encode-depth*)))
                         (funcall function value))))
              (t
               (let ((next (json-value value)))
                 (push value path)
                 (setf value (if (eq next value) (unsupported-value value) next)))))))))

(defmacro with-json-value ((var value) &body body)
  "Run BODY with VAR bound to VALUE as CALL-WITH-JSON-VALUE gives it: a value
JSON-KIND covers."
  `(call-with-json-value (lambda (,var) ,@body) ,value))
