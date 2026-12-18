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
;;;   hash-table → unordered input: members in sorted key order (STRING< on
;;;                the key strings), never MAPHASH order. Two keys that name
;;;                the same member (:a and "a") signal JSON-ENCODE-ERROR.
;;;   plist      → not an object: a plist is a list, so it encodes as an array.
;;; Output is compact: no whitespace between tokens. ENCODE :STYLE :PYTHON
;;; writes json.dumps output instead (python.lisp).

(defvar *json-backend* nil
  "Current JSON backend object (satisfies BACKEND-ENCODE / BACKEND-DECODE).")

(defvar *json-max-string-length* nil
  "Longest string (key or value, in characters) DECODE accepts, or NIL for no
limit (the default). JSON-RPC peers (ACP, MCP) carry whole files and tool
results, so the protocol sets no cap; bind this to cap untrusted input.")

(defvar *json-max-depth* 512
  "Deepest array/object nesting DECODE accepts, or NIL for no limit. The
default, 512, stops hostile input before any recursion; with NIL a backend
may still have a cap (jzon's is 65535), and a recursive parser (yason) may
exhaust the stack on very deep input.")

(defvar *json-max-number-length* 4300
  "Longest number token (characters, sign and exponent included) DECODE
accepts, or NIL for no limit. The default is Python's int_max_str_digits:
long digit strings cost quadratic time to read.")

(defconstant +max-exponent+ 100000
  "Largest exponent magnitude DECODE reads. Far outside every float format;
larger ones would build a huge bignum first.")

(defclass json-backend () ()
  (:documentation "Base class for json-protocol backends."))

(defgeneric backend-encode (backend value &key stream false-nil)
  (:documentation "Encode VALUE to JSON string, or write to STREAM when non-nil.
   FALSE-NIL is reserved; default nil means Lisp NIL → JSON false.
   Methods must write alist members in alist order (first occurrence of a
   duplicate key wins), without passing them through a hash-table, write
   hash-table members sorted by STRING< on the key strings, and emit compact
   output. See ENCODE."))

(defvar *json-duplicate-keys* :backend
  "Default treatment of repeated object names in DECODE, DECODE-OCTETS and
BACKEND-DECODE. One of :BACKEND (native behavior), :FIRST, :LAST or :ERROR.")

(defgeneric backend-decode (backend source &key max-string-length max-depth duplicate-keys)
  (:documentation "Decode SOURCE (string, octet-vector, or character stream) to Lisp.
   MAX-STRING-LENGTH / MAX-DEPTH: NIL means no limit. Input past a limit
   signals JSON-PARSE-LIMIT-ERROR. A backend without native limits calls
   CHECK-DECODE-LIMITS on its result. DUPLICATE-KEYS defaults to
   *JSON-DUPLICATE-KEYS* and follows DECODE."))

(defun %check-duplicate-keys (policy)
  (unless (member policy '(:backend :first :last :error))
    (error 'type-error :datum policy :expected-type '(member :backend :first :last :error))))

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
has no limits of its own."
  (when (or max-string-length max-depth)
    (labels ((str (s)
               (when (and max-string-length (> (length s) max-string-length))
                 (%limit-error :max-string-length max-string-length)))
             (walk (v depth)
               (cond ((stringp v) (str v))
                     ((or (hash-table-p v) (vectorp v))
                      (when (and max-depth (> (1+ depth) max-depth))
                        (%limit-error :max-depth max-depth))
                      (if (hash-table-p v)
                          (maphash (lambda (k x)
                                     (when (stringp k) (str k))
                                     (walk x (1+ depth)))
                                   v)
                          (loop for x across v do (walk x (1+ depth))))))))
      (walk value 0)))
  value)

(defun %number-limit-error (limit)
  (%limit-error :max-number-length limit))

(defun %exponent-error ()
  (error 'json-parse-error
         :message (format nil "number exponent beyond ~d" +max-exponent+)))

(defmacro %scan-source (text type max-depth max-number-length)
  "Body of CHECK-SOURCE-LIMITS for TEXT declared as TYPE."
  `(let ((text ,text)
         (n (length ,text))
         (i 0)
         (depth 0))
     (declare (type ,type text)
              (type fixnum n i depth)
              (optimize speed))
     (loop while (< i n) do
       (let ((c (char text i)))
         (cond
           ((char= c #\")
            ;; Skip the string, escapes included; the parser checks it.
            (incf i)
            (loop while (< i n) do
              (let ((d (char text i)))
                (incf i)
                (cond ((char= d #\\) (incf i))
                      ((char= d #\") (return))))))
           ((or (char= c #\[) (char= c #\{))
            (incf depth)
            (when (and ,max-depth (> depth (the fixnum ,max-depth)))
              (%limit-error :max-depth ,max-depth))
            (incf i))
           ((or (char= c #\]) (char= c #\}))
            (when (plusp depth) (decf depth))
            (incf i))
           ((or (char= c #\-) (char<= #\0 c #\9))
            (let ((start i) (in-exponent nil) (exponent 0))
              (declare (type fixnum start exponent))
              (loop while (< i n) do
                (let ((d (char text i)))
                  (cond ((char<= #\0 d #\9)
                         (when (and in-exponent (<= exponent +max-exponent+))
                           (setf exponent (+ (* exponent 10)
                                             (- (char-code d) (char-code #\0))))))
                        ((or (char= d #\e) (char= d #\E)) (setf in-exponent t))
                        ((or (char= d #\+) (char= d #\-) (char= d #\.)))
                        (t (return)))
                  (incf i)))
              (when (and ,max-number-length
                         (> (- i start) (the fixnum ,max-number-length)))
                (%number-limit-error ,max-number-length))
              (when (> exponent +max-exponent+)
                (%exponent-error))))
           (t (incf i)))))))

(defun check-source-limits (text &key max-depth max-number-length)
  "Scan JSON TEXT before it is parsed, in one pass and without recursion.
Signal JSON-PARSE-LIMIT-ERROR when arrays/objects nest deeper than MAX-DEPTH
or a number token is longer than MAX-NUMBER-LENGTH characters (NIL: no
limit), and JSON-PARSE-ERROR for a number whose exponent is beyond
+MAX-EXPONENT+ in magnitude. Strings are skipped; other malformed text is
left to the parser. Returns TEXT."
  (check-type text string)
  (check-type max-depth (or null (integer 0)))
  (check-type max-number-length (or null (integer 0)))
  (let ((max-depth (and max-depth (min max-depth most-positive-fixnum)))
        (max-number-length (and max-number-length
                                (min max-number-length most-positive-fixnum))))
    (etypecase text
      ((simple-array character (*))
       (%scan-source text (simple-array character (*)) max-depth max-number-length))
      (simple-base-string
       (%scan-source text simple-base-string max-depth max-number-length))
      (string
       (%scan-source text string max-depth max-number-length))))
  text)

;;; #55: the same checks on a stream, as the parser reads it.

(defstruct (%source-scan (:conc-name %scan-))
  "State of CHECK-SOURCE-LIMITS over one stream, one character or octet at a
time. Only ASCII matters: UTF-8 octets of other characters are never ASCII."
  (max-depth nil :type (or null fixnum))
  (max-number-length nil :type (or null fixnum))
  (depth 0 :type fixnum)
  (in-string nil :type boolean)
  (escape nil :type boolean)
  (in-number nil :type boolean)
  (in-exponent nil :type boolean)
  (number-length 0 :type fixnum)
  (exponent 0 :type fixnum))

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
  (check-type max-depth (or null (integer 0)))
  (check-type max-number-length (or null (integer 0)))
  (let ((scan (make-%source-scan
               :max-depth (and max-depth (min max-depth most-positive-fixnum))
               :max-number-length (and max-number-length
                                       (min max-number-length most-positive-fixnum)))))
    (make-instance (if (subtypep (stream-element-type stream) 'character)
                       '%limits-character-stream
                       '%limits-binary-stream)
                   :source stream :scan scan)))

(defun %octets-text (octets)
  "OCTETS as UTF-8 text; invalid UTF-8 signals JSON-PARSE-ERROR."
  (handler-case (encoding-protocol:decode octets :encoding :utf-8)
    (encoding-protocol:encoding-error (e)
      (error 'json-parse-error
             :cause e
             :message (format nil "invalid UTF-8: ~a" e)))))

(defun %source-text (source)
  "SOURCE (string, octet vector or character stream) as a string."
  (etypecase source
    (string source)
    (vector (%octets-text source))
    (stream
     (with-output-to-string (o)
       (loop for c = (read-char source nil nil)
             while c do (write-char c o))))))

(defun null-p (object)
  (eq object :null))

(defun true-p (object)
  (eq object t))

(defun false-p (object)
  (and (null object) (not (eq object :null))))

(defun encode (value &key stream (false-nil nil) (style :compact)
                       (indent nil indent-p)
                       (item-separator nil item-separator-p)
                       (key-separator nil key-separator-p)
                       (ensure-ascii t ensure-ascii-p)
                       (sort-keys nil sort-keys-p)
                       (allow-nan t allow-nan-p))
  "Encode VALUE. Returns a string unless STREAM is given.
Encoding is deterministic on every backend and implementation: an alist
encodes as an object in alist order (first occurrence of a duplicate key
wins), nested alists included; a hash-table encodes in sorted key order
(STRING<), never MAPHASH order.

STYLE :COMPACT (the default) writes compact output via *JSON-BACKEND*.
STYLE :PYTHON uses WRITE-PYTHON-JSON on every backend. Lone surrogates
are escaped even with ENSURE-ASCII NIL. The options take
json.dumps's defaults and any of them selects :PYTHON: INDENT,
ITEM-SEPARATOR / KEY-SEPARATOR (\", \" and \": \"; \",\" with INDENT),
ENSURE-ASCII (T), SORT-KEYS (NIL), ALLOW-NAN (T). transformers' tojson is
(encode x :style :python :ensure-ascii nil :indent indent)."
  (check-type style (member :compact :python))
  (if (or (eq style :python) indent-p item-separator-p key-separator-p
          ensure-ascii-p sort-keys-p allow-nan-p)
      (flet ((run (s)
               (write-python-json value s
                                  :indent indent
                                  :item-separator item-separator
                                  :key-separator key-separator
                                  :ensure-ascii ensure-ascii
                                  :sort-keys sort-keys
                                  :allow-nan allow-nan)))
        (if stream
            (progn (run stream) (values))
            (with-output-to-string (s) (run s))))
      (progn
        (unless *json-backend*
          (error 'json-encode-error
                 :message "*json-backend* is unbound — load json-backend-jzon"))
        (backend-encode *json-backend* value :stream stream :false-nil false-nil))))

(defun decode (source &key (max-string-length *json-max-string-length*)
                        (max-depth *json-max-depth*)
                        (max-number-length *json-max-number-length*)
                        (duplicate-keys *json-duplicate-keys*))
  "Decode SOURCE (string, UTF-8 octet vector or character stream) via
*JSON-BACKEND*. MAX-STRING-LENGTH, MAX-DEPTH and MAX-NUMBER-LENGTH default to
*JSON-MAX-STRING-LENGTH* (NIL: no limit), *JSON-MAX-DEPTH* (512) and
*JSON-MAX-NUMBER-LENGTH* (4300); input past one signals
JSON-PARSE-LIMIT-ERROR. Depth and numbers are checked before the backend
parses (CHECK-SOURCE-LIMITS). Other parse failures, including invalid UTF-8,
signal JSON-PARSE-ERROR. DUPLICATE-KEYS defaults to *JSON-DUPLICATE-KEYS*.
For repeated names in the same object, :FIRST or :LAST keeps that value,
:ERROR signals JSON-PARSE-ERROR and :BACKEND uses the parser's default.
Names are case sensitive and compared after decoding escapes."
  (%check-duplicate-keys duplicate-keys)
  (check-type max-string-length (or null (integer 0)))
  (check-type max-depth (or null (integer 0)))
  (check-type max-number-length (or null (integer 0)))
  (unless *json-backend*
    (error 'json-parse-error :message "*json-backend* is unbound — load json-backend-jzon"))
  (let ((text (%source-text source)))
    (check-source-limits text :max-depth max-depth
                              :max-number-length max-number-length)
    (backend-decode *json-backend* text
                    :duplicate-keys duplicate-keys
                    :max-string-length max-string-length :max-depth max-depth)))

(defun encode-to-octets (value &rest options
                         &key false-nil style indent item-separator key-separator
                           ensure-ascii sort-keys allow-nan)
  "UTF-8 octets of (ENCODE VALUE ...), taking ENCODE's options but STREAM."
  (declare (ignore false-nil style indent item-separator key-separator
                   ensure-ascii sort-keys allow-nan))
  (encoding-protocol:encode (apply #'encode value options) :encoding :utf-8))

(defun decode-octets (octets &key (max-string-length *json-max-string-length*)
                               (max-depth *json-max-depth*)
                               (max-number-length *json-max-number-length*)
                               (duplicate-keys *json-duplicate-keys*))
  "DECODE UTF-8 OCTETS. Invalid UTF-8 signals JSON-PARSE-ERROR."
  (%check-duplicate-keys duplicate-keys)
  (decode (%octets-text octets)
          :duplicate-keys duplicate-keys
          :max-string-length max-string-length :max-depth max-depth
          :max-number-length max-number-length))

(defun install-http-json-hooks ()
  "If http-protocol is loaded, bind *json-encoder* / *json-decoder* and :json serdes.
   No-op when http-protocol is absent. Returns T when hooks installed."
  (let ((pkg (find-package :http-protocol)))
    (unless pkg
      (return-from install-http-json-hooks nil))
    (flet ((set-sym (name value)
             (let ((s (find-symbol name pkg)))
               (when (and s (boundp s))
                 (setf (symbol-value s) value)))))
      (set-sym "*JSON-ENCODER*" #'encode)
      (set-sym "*JSON-DECODER*" #'decode)
      (let ((ser (find-symbol "*DATA-SERIALIZERS*" pkg))
            (des (find-symbol "*DATA-DESERIALIZERS*" pkg)))
        (when (and ser (boundp ser))
          (setf (symbol-value ser)
                (acons :json #'encode
                       (remove :json (symbol-value ser) :key #'car))))
        (when (and des (boundp des))
          (setf (symbol-value des)
                (acons :json #'decode
                       (remove :json (symbol-value des) :key #'car))))))
    t))

;;; install-serdes-json-hooks — defined in serdes.lisp (hard dep on serdes-protocol)
