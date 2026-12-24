(in-package #:json-protocol/tests)

;;;; #83: values outside the base mapping (JSON-KIND NIL). What jzon wrote
;;;; for them on 2026-12-24 (com.inuoe.jzon 1.1.4.4, SBCL 2.6.11) is the
;;;; specification. The protocol generic JSON-VALUE holds it, so jzon, yason
;;;; and :STYLE :PYTHON write the same bytes, and callers can change it.

(defstruct %pt x y)
(defstruct (%pt3 (:include %pt)) z)
(defstruct %node next)

(defclass %person ()
  ((name :initarg :name)
   (age :initarg :age)
   (tags :initarg :tags :type list)
   (admin :initarg :admin :type boolean)
   (|camelCase| :initarg :cc)))

(defclass %sub-person (%person) ((extra :initarg :extra)))

(defclass %empty () ())

(defun %write-with (writer value)
  "VALUE encoded by WRITER: :JZON, :YASON or :BUILTIN (compact style), or :PYTHON."
  (ecase writer
    ((:jzon :yason :builtin) (with-backend (writer) (encode value)))
    (:python (encode value :style :python))))

(defun %mapping-cases ()
  "(name value compact python): the frozen jzon output and its Python-style form."
  (let ((table (make-hash-table)))
    (setf (gethash :b table) 1 (gethash :a table) 2)
    `(("keyword" :foo "\"FOO\"" "\"FOO\"")
      ("symbol, package dropped" bar "\"BAR\"" "\"BAR\"")
      ("symbol name case kept" |MixedCase| "\"MixedCase\"" "\"MixedCase\"")
      ("empty name" :|| "\"\"" "\"\"")
      ("cl:null is null" null "null" "null")
      ("symbol in an array" (1 :foo) "[1,\"FOO\"]" "[1, \"FOO\"]")
      ("character" #\a "\"a\"" "\"a\"")
      ("character escaped" #\" "\"\\\"\"" "\"\\\"\"")
      ("character past U+FFFF" ,(code-char #x1F600)
       ,(format nil "\"~c\"" (code-char #x1F600)) "\"\\ud83d\\ude00\"")
      ("structure" ,(make-%pt :x 1 :y nil) "{\"x\":1,\"y\":null}" "{\"x\": 1, \"y\": null}")
      ("structure, included slots first, alist slot is an object"
       ,(make-%pt3 :x 1 :y 2 :z '((:k . "v")))
       "{\"x\":1,\"y\":2,\"z\":{\"k\":\"v\"}}" "{\"x\": 1, \"y\": 2, \"z\": {\"k\": \"v\"}}")
      ("CLOS object, NIL by slot type"
       ,(make-instance '%person :name "Ann" :age nil :tags nil :admin nil :cc 1)
       "{\"name\":\"Ann\",\"age\":null,\"tags\":[],\"admin\":false,\"camelCase\":1}"
       "{\"name\": \"Ann\", \"age\": null, \"tags\": [], \"admin\": false, \"camelCase\": 1}")
      ("unbound slots left out" ,(make-instance '%person :name "Bob")
       "{\"name\":\"Bob\"}" "{\"name\": \"Bob\"}")
      ("inherited slots first" ,(make-instance '%sub-person :name "C" :extra :x)
       "{\"name\":\"C\",\"extra\":\"X\"}" "{\"name\": \"C\", \"extra\": \"X\"}")
      ("object without slots" ,(make-instance '%empty) "{}" "{}")
      ("nested, hash-table slot sorted" (:x ,(make-%pt :x #\c :y table))
       "[\"X\",{\"x\":\"c\",\"y\":{\"a\":2,\"b\":1}}]"
       "[\"X\", {\"x\": \"c\", \"y\": {\"a\": 2, \"b\": 1}}]")
      ("pathname" ,(make-pathname :name "a b" :type "txt") "\"a b.txt\"" "\"a b.txt\"")
      ("2-d array" ,(make-array '(2 2) :initial-contents '((1 2) (3 4)))
       "[[1,2],[3,4]]" "[[1, 2], [3, 4]]")
      ("0-d array" ,(make-array '() :initial-element 5) "5" "5"))))

(deftest-parametrize jzon-mapping-is-the-default
    ((writer) :ids ("jzon" "yason" "builtin" "python") (:jzon) (:yason) (:builtin) (:python))
  (loop for (name value compact python) in (%mapping-cases)
        for expected = (if (eq writer :python) python compact)
        for got = (handler-case (%write-with writer value)
                    (error (e) (format nil "~a: ~a" (type-of e) e)))
        do (ok (equal expected got) (format nil "~a: ~s, got ~s" name expected got))))

(defun %rejected-values ()
  (list #c(1 2) '(1 . 2) '(1 2 . 3) #'car))

(deftest-parametrize no-mapping-is-an-error-with-use-value
    ((writer) :ids ("jzon" "yason" "builtin" "python") (:jzon) (:yason) (:builtin) (:python))
  ;; jzon itself wrote {} for these (complex, functions) or failed with a
  ;; TYPE-ERROR (dotted lists): they have no mapping (#83).
  (dolist (value (%rejected-values))
    (let ((e (handler-case (%write-with writer value)
               (json-unsupported-value-error (e) e))))
      (ok (typep e 'json-encode-error) (format nil "~s rejected" value))
      (ok (and (typep e 'json-unsupported-value-error) (eq value (json-error-datum e)))
          (format nil "~s is the datum" value)))
    (ok (equal (if (eq writer :python) "[1, null]" "[1,null]")
               (handler-bind ((json-unsupported-value-error
                                (lambda (c) (declare (ignore c)) (use-value :null))))
                 (%write-with writer (list 1 value))))
        (format nil "use-value replaces ~s" value))))

(deftest-parametrize circular-objects
    ((writer) :ids ("jzon" "yason" "builtin" "python") (:jzon) (:yason) (:builtin) (:python))
  (let ((node (make-%node)))
    (setf (%node-next node) node)
    (let ((e (handler-case (%write-with writer node)
               (json-encode-error (e) e))))
      (ok (typep e 'json-circular-value-error))
      (ok (typep e 'json-unsupported-value-error))
      (ok (eq node (json-error-datum e))))
    (ok (equal (if (eq writer :python) "{\"next\": null}" "{\"next\":null}")
               (handler-bind ((json-circular-value-error
                                (lambda (c) (declare (ignore c)) (use-value :null))))
                 (%write-with writer node))))))

;;; Caller methods: own classes and an override of a built-in kind.

(defclass %money () ((cents :initarg :cents :reader %cents)))

(defmethod json-value ((m %money))
  `(("amount" . ,(format nil "~d.~2,'0d" (floor (%cents m) 100) (mod (%cents m) 100)))
    ("currency" . "EUR")))

(defclass %stubborn () ())

(defmethod json-value ((s %stubborn))
  s)

(defvar *%chars-as-codes* nil)

(defmethod json-value :around ((c character))
  (if *%chars-as-codes* (char-code c) (call-next-method)))

(deftest-parametrize caller-methods-same-bytes-everywhere
    ((writer) :ids ("jzon" "yason" "builtin" "python") (:jzon) (:yason) (:builtin) (:python))
  (ok (typep #'json-value 'generic-function))
  (ok (equal (if (eq writer :python)
                 "[{\"amount\": \"12.05\", \"currency\": \"EUR\"}]"
                 "[{\"amount\":\"12.05\",\"currency\":\"EUR\"}]")
             (%write-with writer (list (make-instance '%money :cents 1205)))))
  (ok (equal (if (eq writer :python) "[97, \"b\"]" "[97,\"b\"]")
             (let ((*%chars-as-codes* t)) (%write-with writer (list #\a "b")))))
  (ok (equal "\"a\"" (%write-with writer #\a)) "override is dynamic here")
  ;; A method that returns the object itself maps it to nothing.
  (let ((s (make-instance '%stubborn)))
    (ok (eq s (json-error-datum (handler-case (%write-with writer s)
                                  (json-unsupported-value-error (e) e)))))))

(deftest json-value-is-the-mapping
  ;; The generic is callable on its own: one step of the mapping.
  (ok (equal "FOO" (json-value :foo)))
  (ok (equal "a" (json-value #\a)))
  (ok (eq :null (json-value 'null)))
  (ok (equal '(("x" . 1) ("y" . :null)) (json-value (make-%pt :x 1))))
  (ok (hash-table-p (json-value (make-instance '%empty))))
  (ok (signals (json-value #c(1 2)) 'json-unsupported-value-error))
  (ok (equal "FOO" (with-json-value (v :foo) v)))
  (ok (equal 1 (with-json-value (v 1) v))))

;;; #89: complex numbers go through their own generic, JSON-COMPLEX-VALUE,
;;; which has no default method.

(deftest-parametrize complex-without-a-method-is-an-error
    ((writer) :ids ("jzon" "yason" "builtin" "python") (:jzon) (:yason) (:builtin) (:python))
  (ok (typep #'json-complex-value 'generic-function))
  (ok (null (compute-applicable-methods #'json-complex-value (list #c(1 2))))
      "no default method")
  (dolist (value (list #c(1 2) #c(1.5d0 -2d0)))
    (let ((e (handler-case (%write-with writer value)
               (error (e) e))))
      (ok (typep e 'json-unsupported-value-error)
          (format nil "~s: ~a" value (type-of e)))
      (ok (eql value (and (typep e 'json-datum-error) (json-error-datum e))))))
  (ok (equal (if (eq writer :python) "[1, null]" "[1,null]")
             (handler-bind ((json-unsupported-value-error
                              (lambda (c) (declare (ignore c)) (use-value :null))))
               (%write-with writer (list 1 #c(1 2)))))))

(deftest complex-generic-called-directly
  (ok (signals (json-complex-value #c(1 2)) 'json-unsupported-value-error))
  (ok (signals (json-value #c(1 2)) 'json-unsupported-value-error))
  (ok (equal "x" (handler-bind ((json-unsupported-value-error
                                  (lambda (c) (declare (ignore c)) (use-value "x"))))
                   (json-value #c(1 2))))))

(deftest-parametrize complex-with-a-caller-method-same-bytes-everywhere
    ((writer) :ids ("jzon" "yason" "builtin" "python") (:jzon) (:yason) (:builtin) (:python))
  (let ((method (defmethod json-complex-value ((n complex))
                  (vector (realpart n) (imagpart n)))))
    (unwind-protect
         (progn
           (ok (equal (if (eq writer :python) "[1, 2]" "[1,2]")
                      (%write-with writer #c(1 2))))
           (ok (equal (if (eq writer :python)
                          "{\"z\": [3, -4]}"
                          "{\"z\":[3,-4]}")
                      (%write-with writer '(("z" . #c(3 -4)))))))
      (remove-method #'json-complex-value method)))
  (ok (null (compute-applicable-methods #'json-complex-value (list #c(1 2))))
      "method removed"))
