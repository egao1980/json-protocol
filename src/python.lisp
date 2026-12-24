(in-package #:json-protocol)

;;; Python json.dumps-compatible writer (ENCODE :STYLE :PYTHON).
;;;
;;; One writer in the protocol, shared by every backend, so the bytes never
;;; depend on the backend: Hugging Face chat templates replace Jinja's tojson
;;; with json.dumps and must render byte for byte. The data model is the
;;; protocol's (see protocol.lisp): alists in order (first duplicate wins),
;;; hash-tables in STRING< key order, :NULL / T / NIL, vectors and lists as
;;; arrays. Numbers and strings follow CPython: integers as is, floats as
;;; repr (shortest round trip, 1e-05, 1e+16, -0.0), NaN / Infinity when
;;; ALLOW-NAN, \uXXXX in lowercase hex with surrogate pairs above the BMP.

(defun %py-key (key)
  "JSON member name for KEY: a string as is, a symbol downcased, an integer
in decimal (as json.dumps does for int keys)."
  (typecase key
    (string key)
    (symbol (string-downcase (symbol-name key)))
    (integer (format nil "~D" key))
    (t (error 'json-encode-error
              :message (format nil "object key ~s is not a string, symbol or integer"
                               key)))))

(defun %py-alist-p (value)
  "True when VALUE is a non-empty alist whose keys are strings or symbols:
the same test the backends use to tell an object from an array."
  (and (consp value)
       (every (lambda (c)
                (and (consp c) (or (stringp (car c)) (symbolp (car c)))))
              value)))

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

(defun %py-members (value sort-keys)
  "Members of object VALUE as (key-string . value): an alist in order with
the first occurrence of a key kept, a hash-table in code point key order
(colliding keys signal JSON-ENCODE-ERROR). SORT-KEYS sorts by code point."
  (let ((members '()))
    (if (hash-table-p value)
        (progn
          (maphash (lambda (k v) (push (cons (%py-key k) v) members)) value)
          (setf members (sort members #'code-point< :key #'car))
          (loop for (a b) on members
                when (and b (string= (car a) (car b)))
                  do (error 'json-encode-error
                            :message (format nil "hash-table keys collide on member ~s"
                                             (car a)))))
        (let ((seen (make-hash-table :test #'equal)))
          (loop for (k . v) in value
                for key = (%py-key k)
                unless (gethash key seen)
                  do (setf (gethash key seen) t)
                     (push (cons key v) members))
          (setf members (nreverse members))
          (when sort-keys
            (setf members (stable-sort members #'code-point< :key #'car)))))
    members))

(defun float-special (x)
  "NIL for a finite float X, else :NAN, :INFINITY or :-INFINITY. JSON has
no text for the last three: backends signal JSON-ENCODE-ERROR for them."
  (flet ((nan-p (x)
           #+sbcl (sb-ext:float-nan-p x)
           #+ecl (ext:float-nan-p x)
           #-(or sbcl ecl) (/= x x))
         (infinity-p (x)
           ;; A comparison never overflows; (= x (* 2 x)) does on the
           ;; largest finite floats where float traps are enabled.
           (> (abs x) most-positive-long-float)))
    (cond ((nan-p x) :nan)
          ((infinity-p x) (if (plusp x) :infinity :-infinity)))))

(defun %py-shortest-digits (x format digits point)
  "Fewest leading digits of DIGITS / POINT, rounded half up, that read back
as X (a FORMAT float); DIGITS / POINT when none shorter does."
  (flet ((rounded (k)
           (let* ((n (parse-integer digits :end k))
                  (n (if (char>= (char digits k) #\5) (1+ n) n))
                  (s (format nil "~D" n))
                  (p (if (> (length s) k) (1+ point) point))
                  (end (1+ (or (position #\0 s :test-not #'char= :from-end t) -1))))
             (values (subseq s 0 end) p)))
         (reads-back-p (d p)
           (with-standard-io-syntax
               (let ((*read-eval* nil))
                 (eql x (handler-case
                            (read-from-string
                             (format nil "0.~A~A~D" d (if (eq format 'single-float) "f" "d") p))
                          ;; A rounding past the largest float does not read back.
                          ((or reader-error arithmetic-error) () nil)))))))
    (loop for k from 1 below (length digits)
          do (multiple-value-bind (d p) (rounded k)
               (when (reads-back-p d p)
                 (return-from %py-shortest-digits (values d p)))))
    (values digits point)))

(defun %py-float-digits (x)
  "Shortest round-trip decimal digits of positive finite non-zero float X:
DIGITS (no leading or trailing zeros) and POINT, with X = 0.DIGITS * 10^POINT.
Read off the printer, then shortened: printers are not always shortest
(ECL and SBCL 2.6.7 print denormals such as 5e-324 with 17 digits),
so the shortest rounding that reads back as X wins."
  (let* ((format (if (typep x 'single-float) 'single-float 'double-float))
         (text (with-standard-io-syntax
                   (let ((*read-default-float-format* format))
                     (prin1-to-string x))))
         (epos (position-if (lambda (c) (find c "eEdDfFsSlL")) text))
         (mantissa (subseq text 0 epos))
         (exponent (if epos (parse-integer text :start (1+ epos)) 0))
         (dot (position #\. mantissa))
         (int-part (if dot (subseq mantissa 0 dot) mantissa))
         (digits (concatenate 'string int-part (if dot (subseq mantissa (1+ dot)) "")))
         (point (+ (length int-part) exponent))
         (start (or (position #\0 digits :test-not #'char=) (length digits)))
         (end (1+ (or (position #\0 digits :test-not #'char= :from-end t) -1))))
    (%py-shortest-digits x format
                         (subseq digits start (max start end))
                         (- point start))))

(defun %py-write-float (x stream allow-nan)
  "Write float X as Python's repr: fixed notation for 1e-4 <= |X| < 1e16
(always with a fractional part), else d[.ddd]e±XX."
  (let ((special (float-special x)))
    (when special
      (unless allow-nan
        (error 'json-encode-error
               :message (format nil "out of range float values are not JSON compliant: ~a"
                                special)))
      (return-from %py-write-float
        (write-string (ecase special
                        (:nan "NaN") (:infinity "Infinity") (:-infinity "-Infinity"))
                      stream))))
  (unless (typep x '(or single-float double-float))
    (setf x (coerce x 'double-float)))
  (when (minusp (float-sign x))
    (write-char #\- stream))
  (when (zerop x)
    (return-from %py-write-float (write-string "0.0" stream)))
  (multiple-value-bind (digits point) (%py-float-digits (abs x))
    (let ((n (length digits)))
      (cond ((or (<= point -4) (> point 16))
             (write-char (char digits 0) stream)
             (when (> n 1)
               (write-char #\. stream)
               (write-string digits stream :start 1))
             (let ((e (1- point)))
               (format stream "e~:[+~;-~]~2,'0D" (minusp e) (abs e))))
            ((<= point 0)
             (write-string "0." stream)
             (loop repeat (- point) do (write-char #\0 stream))
             (write-string digits stream))
            ((>= point n)
             (write-string digits stream)
             (loop repeat (- point n) do (write-char #\0 stream))
             (write-string ".0" stream))
            (t
             (write-string digits stream :end point)
             (write-char #\. stream)
             (write-string digits stream :start point))))))

(defun write-json-string (string stream &key ensure-ascii (hex-case :lower))
  "Write STRING to STREAM as a JSON string, the form every compact backend and
json.dumps share: escape \", \\, the short escapes \\n \\r \\t \\b \\f and
other control characters as \\u00XX; with ENSURE-ASCII also everything past ~
(DEL included), as \\uXXXX or a surrogate pair. Without it a character past
U+FFFF is written as is, as JSON.stringify does. Always escape lone
surrogates. / is not escaped. HEX-CASE :LOWER (json.dumps, JSON.stringify) or
:UPPER (the compact backends) spells the \\uXXXX digits. Returns STRING."
  (flet ((u (code) (if (eq hex-case :upper)
                       (format stream "\\u~4,'0X" code)
                       (format stream "\\u~(~4,'0x~)" code))))
    (write-char #\" stream)
    (loop for i from 0 below (length string)
          for c = (char string i)
          for code = (char-code c)
          do (case code
               (#x22 (write-string "\\\"" stream))
               (#x5C (write-string "\\\\" stream))
               (#x0A (write-string "\\n" stream))
               (#x0D (write-string "\\r" stream))
               (#x09 (write-string "\\t" stream))
               (#x08 (write-string "\\b" stream))
               (#x0C (write-string "\\f" stream))
               (t (cond ((< code #x20) (u code))
                        ((and ensure-ascii (> code #x7E))
                         (if (> code #xFFFF)
                             (let ((v (- code #x10000)))
                               (u (+ #xD800 (ash v -10)))
                               (u (+ #xDC00 (logand v #x3FF))))
                             (u code)))
                        ;; On a UTF-16 Lisp, keep a valid pair together for UTF-8 output.
                        ((and (= char-code-limit #x10000)
                              (<= #xD800 code #xDBFF)
                              (< (1+ i) (length string))
                              (<= #xDC00 (char-code (char string (1+ i))) #xDFFF))
                         (write-string string stream :start i :end (+ i 2))
                         (incf i))
                        ((<= #xD800 code #xDFFF) (u code))
                        (t (write-char c stream))))))
    (write-char #\" stream)
    string))

(defun write-python-json (value stream &key indent item-separator (key-separator ": ")
                                         (ensure-ascii t) sort-keys (allow-nan t))
  "Write VALUE to STREAM in Python's json.dumps style.
Lone surrogates always use \\uXXXX escapes to keep the output valid UTF-8.
INDENT: NIL for one line, an integer N (N spaces) or a string per level;
containers then put each item on its own line and empty ones stay [] / {}.
ITEM-SEPARATOR defaults to \", \" on one line and \",\" with INDENT;
KEY-SEPARATOR to \": \". ENSURE-ASCII (default T) escapes non-ASCII as
\\uXXXX. SORT-KEYS sorts object members by code point (hash-tables are always
sorted). ALLOW-NAN (default T) writes NaN / Infinity / -Infinity, else they
signal JSON-ENCODE-ERROR. A value outside the data model signals
JSON-ENCODE-ERROR with a USE-VALUE restart to write another value instead."
  (check-type indent (or null (integer 0) string))
  (check-type item-separator (or null string))
  (check-type key-separator (or null string))
  (let ((indent-string (if (integerp indent)
                           (make-string indent :initial-element #\Space)
                           indent))
        (item-separator (or item-separator (if indent "," ", ")))
        (key-separator (or key-separator ": ")))
    (labels ((newline (level)
               (when indent-string
                 (write-char #\Newline stream)
                 (loop repeat level do (write-string indent-string stream))))
             (container (open close items level writer)
               (write-char open stream)
               (when items
                 (loop for (item . more) on items
                       do (newline (1+ level))
                          (funcall writer item)
                          (when more (write-string item-separator stream)))
                 (newline level))
               (write-char close stream))
             (unsupported (v)
               (restart-case
                   (error 'json-encode-error
                          :message (format nil "cannot encode ~s as JSON" v))
                 (use-value (replacement)
                   :report "Write another value in its place."
                   :interactive (lambda ()
                                  (format *query-io* "~&Value to write: ")
                                  (list (eval (read *query-io*))))
                   replacement)))
             (emit (v level)
               (cond ((eq v :null) (write-string "null" stream))
                     ((eq v t) (write-string "true" stream))
                     ((null v) (write-string "false" stream))
                     ((stringp v) (write-json-string v stream :ensure-ascii ensure-ascii))
                     ((integerp v) (format stream "~D" v))
                     ((floatp v) (%py-write-float v stream allow-nan))
                     ((rationalp v) (%py-write-float (coerce v 'double-float)
                                                     stream allow-nan))
                     ((or (hash-table-p v) (%py-alist-p v))
                      (container #\{ #\} (%py-members v sort-keys) level
                                 (lambda (member)
                                   (write-json-string (car member) stream :ensure-ascii ensure-ascii)
                                   (write-string key-separator stream)
                                   (emit (cdr member) (1+ level)))))
                     ((or (consp v) (vectorp v))
                      (container #\[ #\] (coerce v 'list) level
                                 (lambda (x) (emit x (1+ level)))))
                     (t (emit (unsupported v) level)))))
      (emit value 0)
      (values))))
