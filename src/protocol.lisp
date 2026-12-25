(in-package #:json-protocol)

;;; Normative Lisp ↔ JSON mapping (see cl-stack/docs/capabilities/json-protocol.md):
;;;   object → hash-table (equal), string keys
;;;   array  → vector
;;;   null   → :null
;;;   false  → nil    true → t
;;; Encode: nil → JSON false; :null → JSON null.
;;;
;;; Deterministic encoding (normative, every backend, every implementation):
;;; the same value always encodes to the same bytes, so output can feed
;;; content hashes, prompt-cache prefixes and golden files.
;;;   alist      → ordered input: members in alist order, nested alists too.
;;;                Keys are strings (as is) or symbols (downcased). On a
;;;                duplicate key the first occurrence wins and later ones are
;;;                dropped (ASSOC semantics).
;;;   hash-table → unordered input: members in code point order of the key
;;;                strings (CODE-POINT<), never MAPHASH order. Two keys that
;;;                name the same member (:a and "a") signal JSON-ENCODE-ERROR.
;;;   plist      → not an object: a plist is a list, so it encodes as an array.
;;; Output is compact: no whitespace between tokens. ENCODE :STYLE :PYTHON
;;; writes json.dumps output instead (python.lisp).
;;; Any other value (symbols, characters, structures, objects, ...) is
;;; written as its JSON-VALUE (mapping.lisp, #83): jzon's output is the
;;; default, the same on every backend and style; callers add methods.

(defvar *json-backend* nil
  "Current JSON backend object (satisfies BACKEND-ENCODE / BACKEND-DECODE).
NIL: ENCODE and DECODE use the built-in backend (BUILTIN-BACKEND) and leave
this variable NIL.")

(defvar *json-max-string-length* nil
  "Longest string (key or value, in characters) DECODE accepts, or NIL for no
limit (the default). JSON-RPC peers (ACP, MCP) carry whole files and tool
results, so the protocol sets no cap; bind this to cap untrusted input.")

(defvar *json-max-number-length* 4300
  "Longest number token (characters, sign and exponent included) DECODE
accepts, or NIL for no limit. The default is Python's int_max_str_digits:
long digit strings cost quadratic time to read.")

(defconstant +max-exponent+ 100000
  "Largest exponent magnitude DECODE reads. Far outside every float format;
larger ones would build a huge bignum first.")

(defclass json-backend () ()
  (:documentation "Base class for json-protocol backends."))

(defclass builtin-backend (json-backend) ()
  (:documentation "json-protocol's own JSON reader and writer, with no dependency. The
backend ENCODE and DECODE use while *JSON-BACKEND* is NIL. jzon is its
reference for every value, text and condition kind. No state."))

(defun make-builtin-backend ()
  "A fresh BUILTIN-BACKEND."
  (make-instance 'builtin-backend))

(defvar *builtin-backend* (make-builtin-backend)
  "The backend ENCODE and DECODE use while *JSON-BACKEND* is NIL.")

(declaim (inline %backend))
(defun %backend ()
  "The backend ENCODE and DECODE use: *JSON-BACKEND*, or the built-in one."
  (or *json-backend* *builtin-backend*))

(defgeneric backend-encode (backend value &key stream)
  (:documentation "Encode VALUE to JSON string, or write to STREAM when non-nil.
   Lisp NIL is JSON false, :NULL is JSON null.
   Methods must write alist members in alist order (first occurrence of a
   duplicate key wins), without passing them through a hash-table, write
   hash-table members sorted by CODE-POINT< on the key strings, and emit
   compact output. See ENCODE."))

(defvar *json-duplicate-keys* :backend
  "Default treatment of repeated object names in DECODE, DECODE-OCTETS,
BACKEND-DECODE and the event parser's PARSE-NEXT-ELEMENT. One of :BACKEND
(native behavior), :FIRST, :LAST or :ERROR.")

(defgeneric backend-decode (backend source &key max-string-length max-depth duplicate-keys)
  (:documentation "Decode SOURCE (string, octet-vector, or character stream) to Lisp.
   MAX-STRING-LENGTH / MAX-DEPTH: NIL means no limit. Input past a limit
   signals JSON-PARSE-LIMIT-ERROR. A backend without native limits calls
   CHECK-DECODE-LIMITS on its result. DUPLICATE-KEYS defaults to
   *JSON-DUPLICATE-KEYS* and follows DECODE."))

(defun %check-duplicate-keys (policy)
  (check-type policy (member :backend :first :last :error))
  policy)

(defun %decode-keys (duplicate-keys max-string-length max-depth max-number-length)
  "Check DECODE's options. Returns (values KEYS MAX-NUMBER-LENGTH), KEYS the
BACKEND-DECODE keyword arguments. The one copy for DECODE and DECODE-ALL (#110)."
  (%check-duplicate-keys duplicate-keys)
  (check-type max-string-length (or null (integer 0)))
  (check-type max-depth (or null (integer 0)))
  (check-type max-number-length (or null (integer 0)))
  (values (list :duplicate-keys duplicate-keys
                :max-string-length max-string-length :max-depth max-depth)
          max-number-length))

(defun %backend-decode-text (backend text keys max-number-length)
  "The one value BACKEND-DECODE on BACKEND gives for TEXT. A backend that reads
numbers itself takes MAX-NUMBER-LENGTH from *JSON-MAX-NUMBER-LENGTH*."
  (let ((*json-max-number-length* max-number-length))
    (values (apply #'backend-decode backend text keys))))

(defmethod backend-decode :before ((backend json-backend) source
                                   &key max-string-length max-depth
                                     (duplicate-keys *json-duplicate-keys*))
  (declare (ignore source max-string-length max-depth))
  (%check-duplicate-keys duplicate-keys))

(defun %limit-error (limit value)
  (error 'json-parse-limit-error
         :limit limit :value value
         :message (format nil "~(~a~) ~d exceeded" limit value)))

(defun check-decode-limits (value &key max-string-length max-depth)
  "Signal JSON-PARSE-LIMIT-ERROR when decoded VALUE holds a string (member
name or value) longer than MAX-STRING-LENGTH, or nests arrays/objects deeper
than MAX-DEPTH. NIL means no limit. Returns VALUE. For backends whose parser
has no limits of its own. Walks VALUE with a list of pending values, not
recursion, so a deep value needs no stack (#103)."
  (when (or max-string-length max-depth)
    (flet ((check-string (s)
             (when (and max-string-length (> (length s) max-string-length))
               (%limit-error :max-string-length max-string-length))))
      ;; PENDING holds (value . depth), depth counting the arrays and
      ;; objects around the value.
      (let ((pending (list (cons value 0))))
        (loop while pending
              do (destructuring-bind (v . depth) (pop pending)
                   (cond ((stringp v) (check-string v))
                         ((or (hash-table-p v) (vectorp v))
                          (when (and max-depth (> (1+ depth) max-depth))
                            (%limit-error :max-depth max-depth))
                          (if (hash-table-p v)
                              (maphash (lambda (k x)
                                         (when (stringp k) (check-string k))
                                         (push (cons x (1+ depth)) pending))
                                       v)
                              (loop for x across v
                                    do (push (cons x (1+ depth)) pending))))))))))
  value)

(defun %number-limit-error (limit)
  (%limit-error :max-number-length limit))

(defun %exponent-error ()
  (error 'json-parse-error
         :message (format nil "number exponent beyond ~d" +max-exponent+)))

(defstruct (%source-scan (:conc-name %scan-))
  "State of the one source scanner over a string (CHECK-SOURCE-LIMITS) or a
stream (MAKE-SOURCE-LIMITS-STREAM), one character or octet at a time. Only
ASCII matters: UTF-8 octets of other characters are never ASCII."
  (max-depth nil :type (or null fixnum))
  (max-number-length nil :type (or null fixnum))
  (depth 0 :type fixnum)
  (in-string nil :type boolean)
  (escape nil :type boolean)
  (in-number nil :type boolean)
  (in-exponent nil :type boolean)
  (number-length 0 :type fixnum)
  (exponent 0 :type fixnum))

(declaim (inline %scan-code))

(defun %scan-code (scan code)
  "Feed one character code or octet CODE to SCAN; signal as
CHECK-SOURCE-LIMITS does as soon as a limit is passed."
  (declare (type %source-scan scan) (type fixnum code))
  (macrolet ((is (char) `(= code ,(char-code char))))
    (cond
      ((%scan-in-string scan)
       (cond ((%scan-escape scan) (setf (%scan-escape scan) nil))
             ((is #\\) (setf (%scan-escape scan) t))
             ((is #\") (setf (%scan-in-string scan) nil)))
       (return-from %scan-code))
      ((%scan-in-number scan)
       (let ((digit (and (<= #.(char-code #\0) code #.(char-code #\9))
                         (- code #.(char-code #\0)))))
         (cond ((or digit (is #\e) (is #\E) (is #\+) (is #\-) (is #\.))
                (let ((limit (%scan-max-number-length scan)))
                  (when (and limit (> (incf (%scan-number-length scan)) limit))
                    (%number-limit-error limit)))
                (cond ((or (is #\e) (is #\E)) (setf (%scan-in-exponent scan) t))
                      ((and digit (%scan-in-exponent scan))
                       (when (> (setf (%scan-exponent scan)
                                      (+ (* 10 (%scan-exponent scan)) digit))
                                +max-exponent+)
                         (%exponent-error))))
                (return-from %scan-code))
               (t (setf (%scan-in-number scan) nil))))))
    (cond
      ((is #\") (setf (%scan-in-string scan) t))
      ((or (is #\[) (is #\{))
       (let ((limit (%scan-max-depth scan)))
         (when (and limit (> (incf (%scan-depth scan)) limit))
           (%limit-error :max-depth limit))))
      ((or (is #\]) (is #\}))
       (when (plusp (%scan-depth scan)) (decf (%scan-depth scan))))
      ((or (is #\-) (<= #.(char-code #\0) code #.(char-code #\9)))
       (setf (%scan-in-number scan) t
             (%scan-in-exponent scan) nil
             (%scan-number-length scan) 1
             (%scan-exponent scan) 0)
       (let ((limit (%scan-max-number-length scan)))
         (when (and limit (> 1 limit))
           (%number-limit-error limit)))))))

(defun %new-source-scan (max-depth max-number-length)
  "A fresh %SOURCE-SCAN for the limits as the callers take them (NIL: none)."
  (check-type max-depth (or null (integer 0)))
  (check-type max-number-length (or null (integer 0)))
  (make-%source-scan
   :max-depth (and max-depth (min max-depth most-positive-fixnum))
   :max-number-length (and max-number-length
                           (min max-number-length most-positive-fixnum))))

(defun check-source-limits (text &key max-depth max-number-length)
  "Scan JSON TEXT before it is parsed, in one pass and without recursion.
Signal JSON-PARSE-LIMIT-ERROR when arrays/objects nest deeper than MAX-DEPTH
or a number token is longer than MAX-NUMBER-LENGTH characters (NIL: no
limit), and JSON-PARSE-ERROR for a number whose exponent is beyond
+MAX-EXPONENT+ in magnitude. Strings are skipped; other malformed text is
left to the parser. The same scanner checks streams
(MAKE-SOURCE-LIMITS-STREAM). Returns TEXT."
  (check-type text string)
  (let ((scan (%new-source-scan max-depth max-number-length)))
    (macrolet ((scan-as (type)
                 `(let ((text text))
                    (declare (type ,type text) (optimize speed))
                    (loop for c across text
                          do (%scan-code scan (char-code c))))))
      (etypecase text
        ((simple-array character (*)) (scan-as (simple-array character (*))))
        (simple-base-string (scan-as simple-base-string))
        (string (scan-as string)))))
  text)

;;; #55: the same checks on a stream, as the parser reads it.

(defclass %limits-stream ()
  ((source :initarg :source :reader %limits-source)
   (scan :initarg :scan :reader %limits-scan)))

(defclass %limits-character-stream
    (%limits-stream trivial-gray-streams:fundamental-character-input-stream)
  ((unread :initform nil :accessor %limits-unread
           :documentation "True after UNREAD-CHAR: the next character was scanned.")))

(defclass %limits-binary-stream
    (%limits-stream trivial-gray-streams:fundamental-binary-input-stream)
  ())

(defmethod stream-element-type ((stream %limits-character-stream))
  'character)

(defmethod stream-element-type ((stream %limits-binary-stream))
  '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-read-char ((stream %limits-character-stream))
  (let ((char (read-char (%limits-source stream) nil :eof)))
    (cond ((not (characterp char)))
          ((%limits-unread stream) (setf (%limits-unread stream) nil))
          (t (%scan-code (%limits-scan stream) (char-code char))))
    char))

(defmethod trivial-gray-streams:stream-unread-char ((stream %limits-character-stream) char)
  (setf (%limits-unread stream) t)
  (unread-char char (%limits-source stream))
  nil)

(defmethod trivial-gray-streams:stream-peek-char ((stream %limits-character-stream))
  (peek-char nil (%limits-source stream) nil :eof))

(defmethod trivial-gray-streams:stream-listen ((stream %limits-character-stream))
  (listen (%limits-source stream)))

(defmethod trivial-gray-streams:stream-read-byte ((stream %limits-binary-stream))
  (let ((octet (read-byte (%limits-source stream) nil :eof)))
    (when (integerp octet)
      (%scan-code (%limits-scan stream) octet))
    octet))

(defun make-source-limits-stream (stream &key max-depth max-number-length)
  "An input stream that reads STREAM (characters, or UTF-8 octets) and checks
what passes as CHECK-SOURCE-LIMITS checks text: JSON-PARSE-LIMIT-ERROR past
MAX-DEPTH or MAX-NUMBER-LENGTH (NIL: no limit), JSON-PARSE-ERROR for an
exponent beyond +MAX-EXPONENT+, signalled from the read that passes the
limit, before a parser sees the rest of the token. Nothing is read ahead or
kept. For parsers that read a stream incrementally. Closing it leaves STREAM
open."
  (check-type stream stream)
  (let ((scan (%new-source-scan max-depth max-number-length)))
    (make-instance (if (subtypep (stream-element-type stream) 'character)
                       '%limits-character-stream
                       '%limits-binary-stream)
                   :source stream :scan scan)))

(defun %octets-text (octets)
  "OCTETS as UTF-8 text; invalid UTF-8 signals JSON-PARSE-ERROR."
  (with-json-translation (json-parse-error :prefix "invalid UTF-8")
    (encoding-protocol:decode octets :encoding :utf-8)))

(defun source-text (source)
  "SOURCE (string, UTF-8 octet vector or character stream) as a string, for
BACKEND-DECODE methods called with a source DECODE has not read yet. Invalid
UTF-8 and stream errors signal JSON-PARSE-ERROR."
  (with-json-translation (json-parse-error :prefix "JSON source")
    (etypecase source
      (string source)
      (vector (%octets-text source))
      (stream (uiop:slurp-stream-string source)))))

(defun null-p (object)
  (eq object :null))

(defun true-p (object)
  (eq object t))

(defun false-p (object)
  (and (null object) (not (eq object :null))))

(defparameter *python-options*
  '(:indent :item-separator :key-separator :ensure-ascii :sort-keys :allow-nan)
  "ENCODE options that belong to WRITE-PYTHON-JSON and select :STYLE :PYTHON.")

(defun %split-encode-options (options)
  "ENCODE's OPTIONS plist as (values PYTHON FORWARDED): the Python options
given, in order, and the plist without :STREAM and :STYLE, for
WRITE-PYTHON-JSON."
  (loop for (key value) on options by #'cddr
        when (member key *python-options*) collect key into python
        unless (member key '(:stream :style)) collect key into forwarded
          and collect value into forwarded
        finally (return (values python forwarded))))

(defun encode (value &rest options
               &key stream style indent item-separator key-separator
                 ensure-ascii sort-keys allow-nan)
  "Encode VALUE. Returns a string, or writes to STREAM and returns no values.
Encoding is deterministic on every backend and implementation: an alist
encodes as an object in alist order (first occurrence of a duplicate key
wins), nested alists included; a hash-table encodes in code point order of
its keys (CODE-POINT<), never MAPHASH order.

STYLE :COMPACT writes compact output via *JSON-BACKEND*, or the built-in
backend while it is NIL (no backend system needs loading). STYLE :PYTHON uses
WRITE-PYTHON-JSON on every backend. Lone surrogates are escaped even with
ENSURE-ASCII NIL. The Python options take json.dumps's defaults: INDENT,
ITEM-SEPARATOR / KEY-SEPARATOR (\", \" and \": \"; \",\" with INDENT),
ENSURE-ASCII (T), SORT-KEYS (NIL), ALLOW-NAN (T). With no STYLE, any of them
selects :PYTHON and none gives :COMPACT; with STYLE :COMPACT one of them
signals JSON-ENCODE-ERROR. transformers' tojson is
(encode x :ensure-ascii nil :indent indent)."
  (declare (ignore indent item-separator key-separator ensure-ascii sort-keys
                   allow-nan))
  (check-type style (member nil :compact :python))
  (multiple-value-bind (python forwarded) (%split-encode-options options)
    (when (and python (eq style :compact))
      (error 'json-encode-error
             :message (format nil "~s is a :style :python option, not :compact"
                              (first python))))
    (flet ((run (s)
             (if (or python (eq style :python))
                 (with-json-translation (json-encode-error :prefix "JSON encode failed")
                   (apply #'write-python-json value s forwarded))
                 (backend-encode (%backend) value :stream s))))
      (if stream
          (progn (run stream) (values))
          (with-output-to-string (s) (run s))))))

(defun decode (source &key (max-string-length *json-max-string-length*)
                        (max-depth *json-max-depth*)
                        (max-number-length *json-max-number-length*)
                        (duplicate-keys *json-duplicate-keys*)
                        partial)
  "Decode SOURCE (string, UTF-8 octet vector or character stream) via
*JSON-BACKEND*, or the built-in backend while it is NIL (no backend system
needs loading; *JSON-BACKEND* stays NIL). MAX-STRING-LENGTH, MAX-DEPTH and
MAX-NUMBER-LENGTH default to
*JSON-MAX-STRING-LENGTH* (NIL: no limit), *JSON-MAX-DEPTH* (512) and
*JSON-MAX-NUMBER-LENGTH* (4300); input past one signals
JSON-PARSE-LIMIT-ERROR. Depth and numbers are checked before the backend
parses. Malformed text signals JSON-SYNTAX-ERROR on every backend (#93):
position, line, column and eof-p of the cut, the backend's condition as
cause (NIL for the built-in backend); when a value began, restart
SERDES-PROTOCOL:CLOSE-DOCUMENT returns
the text closed at the cut (open strings and collections closed, a trailing
comma, a key with no value, a half literal or number dropped). Other parse
failures, including invalid UTF-8, signal JSON-PARSE-ERROR; octets cut
inside a UTF-8 sequence are a truncation. PARTIAL true: returns (values
VALUE INCOMPLETE), INCOMPLETE the closed JSON-SYNTAX-ERROR or NIL; limits,
duplicate names and text where nothing began still signal. PARTIAL NIL
(default): one value. DUPLICATE-KEYS defaults to *JSON-DUPLICATE-KEYS*.
For repeated names in the same object, :FIRST or :LAST keeps that value,
:ERROR signals JSON-DUPLICATE-NAME-ERROR and :BACKEND uses the parser's
default (:LAST for jzon and the built-in backend). Names are case sensitive
and compared after decoding escapes."
  (multiple-value-bind (keys max-number-length)
      (%decode-keys duplicate-keys max-string-length max-depth max-number-length)
    (multiple-value-bind (text truncated) (%partial-source-text source)
      (multiple-value-bind (closed incomplete)
          (%close-text text truncated keys
                       :max-depth max-depth :max-number-length max-number-length)
        (flet ((value (text)
                 (%backend-decode-text (%backend) text keys max-number-length)))
          (cond ((null incomplete) (if partial (values (value text) nil) (value text)))
                ((null closed) (error incomplete)) ; nothing began: no restart
                (partial (values (value closed) incomplete))
                (t (restart-case (error incomplete)
                     (serdes-protocol:close-document ()
                       :report "Close the open strings and collections at the cut; return what was read."
                       (value closed))))))))))

(defun encode-to-octets (value &rest options
                         &key style indent item-separator key-separator
                           ensure-ascii sort-keys allow-nan)
  "UTF-8 octets of (ENCODE VALUE ...), taking ENCODE's options but STREAM."
  (declare (ignore style indent item-separator key-separator
                   ensure-ascii sort-keys allow-nan))
  (encoding-protocol:encode (apply #'encode value options) :encoding :utf-8))

(defun decode-octets (octets &key (max-string-length *json-max-string-length*)
                               (max-depth *json-max-depth*)
                               (max-number-length *json-max-number-length*)
                               (duplicate-keys *json-duplicate-keys*)
                               partial)
  "DECODE UTF-8 OCTETS, a vector that is not a string (a string signals
TYPE-ERROR: use DECODE). Invalid UTF-8 signals JSON-PARSE-ERROR; octets that
end inside a UTF-8 sequence are a truncation (JSON-SYNTAX-ERROR, eof-p)."
  (check-type octets (and vector (not string)))
  (decode octets
          :duplicate-keys duplicate-keys
          :max-string-length max-string-length :max-depth max-depth
          :max-number-length max-number-length :partial partial))
