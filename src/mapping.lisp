(in-package #:json-protocol)

;;; The Lisp -> JSON mapping, once, for every writer: the compact backends
;;; and WRITE-PYTHON-JSON ask JSON-KIND what a value is and JSON-MEMBERS for
;;; an object's members, and keep only how they write them (#68).

(defun %proper-list-p (value)
  (loop for tail = value then (cdr tail)
        while (consp tail)
        finally (return (null tail))))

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
lists, structures and other objects). Tested in this order: NIL before
lists, strings before vectors, alists before lists."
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
    (t (error 'json-encode-error
              :message (format nil "object key ~s is not a string, symbol or integer"
                               key)))))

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
                do (error 'json-encode-error
                          :message (format nil "hash-table keys collide on member ~s"
                                           (car a))))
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
