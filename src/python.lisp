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
  (multiple-value-bind (digits point) (%shortest-digits (abs x) :min-digits 1 :closest t)
    (%write-float-digits digits point stream
                         :fixed-low -3 :fixed-high 16 :exponent-style :python)))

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
signal JSON-ENCODE-ERROR. A value outside the mapping is written as its
JSON-VALUE, as on every backend; one with no mapping signals
JSON-UNSUPPORTED-VALUE-ERROR with a USE-VALUE restart."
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
             (emit (value level)
               (with-json-value (v value)
                 (ecase (json-kind v)
                   (:null (write-string "null" stream))
                   (:true (write-string "true" stream))
                   (:false (write-string "false" stream))
                   (:string (write-json-string v stream :ensure-ascii ensure-ascii))
                   (:number (if (integerp v)
                                (format stream "~D" v)
                                (%py-write-float (if (floatp v) v (coerce v 'double-float))
                                                 stream allow-nan)))
                   (:object
                    (container #\{ #\} (json-members v :sort-keys sort-keys) level
                               (lambda (member)
                                 (write-json-string (car member) stream :ensure-ascii ensure-ascii)
                                 (write-string key-separator stream)
                                 (emit (cdr member) (1+ level)))))
                   (:array
                    (container #\[ #\] (coerce v 'list) level
                               (lambda (x) (emit x (1+ level)))))))))
      (emit value 0)
      (values))))
