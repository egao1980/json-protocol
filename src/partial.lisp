(in-package #:json-protocol)

;;;; Partial documents (#93). A first-party RFC 8259 grammar scanner finds
;;;; the cut point (end of input or the first rejected character), the last
;;;; point where the prefix closes, an open string value and the open
;;;; collections. The closed text goes to *JSON-BACKEND*'s strict decode.

(defstruct (%cut (:conc-name %cut-))
  "Where %SCAN-JSON-TEXT stopped on text that is not one whole document.
Invariant: text [0, SAFE) + CLOSERS is valid JSON (the stack at the cut is
the stack at SAFE: only an opening bracket or a whole value moves SAFE)."
  (position 0 :type fixnum)
  (eof-p nil :type boolean)
  (message "" :type string)
  (safe 0 :type fixnum)
  (string-end nil :type (or null fixnum))
  (closers "" :type string))

(defun %cut-began-p (cut)
  "True when a value began before CUT: there is a document to close."
  (or (plusp (%cut-safe cut)) (and (%cut-string-end cut) t)))

(defun %closed-text (text cut)
  "TEXT closed at CUT: the prefix that closes, the quote of a cut string
value, then the closers of the open collections."
  (concatenate 'string
               (subseq text 0 (or (%cut-string-end cut) (%cut-safe cut)))
               (if (%cut-string-end cut) "\"" "")
               (%cut-closers cut)))

(declaim (inline %json-whitespace-p %hex-value))

(defun %json-whitespace-p (char)
  (case char ((#\Space #\Tab #\Newline #\Return) t)))

(defun %hex-value (char)
  "CHAR's value as an ASCII hex digit, or NIL."
  (cond ((char<= #\0 char #\9) (- (char-code char) #.(char-code #\0)))
        ((char<= #\a char #\f) (- (char-code char) #.(- (char-code #\a) 10)))
        ((char<= #\A char #\F) (- (char-code char) #.(- (char-code #\A) 10)))))

(declaim (inline %scan-json))

(defun %scan-json (text max-depth max-number-length truncated &optional (start 0) one-value)
  "Body of %SCAN-JSON-TEXT over a simple string. One pass, no recursion.
START: where to begin. ONE-VALUE true: return the end index of the first
value at or after START as soon as it is whole, in place of scanning on;
positions in a %CUT are indexes into TEXT either way (#88)."
  (declare (type simple-string text)
           (type fixnum start)
           (type (or null fixnum) max-depth max-number-length))
  (let ((n (length text))
        (i start)
        (safe start)
        ;; :root :first-elem :elem :first-key :key :colon :member-value :after :done
        (state :root)
        (stack (make-array 16 :element-type 'base-char :fill-pointer 0 :adjustable t)))
    (declare (type fixnum n i safe))
    (labels ((cut (position eof-p &optional string-end)
               (return-from %scan-json
                 (make-%cut :position position :eof-p eof-p
                            :message (cond ((not eof-p)
                                            (format nil "unexpected character ~s"
                                                    (char text position)))
                                           ((and truncated (eq state :done))
                                            "UTF-8 sequence cut short at end of input")
                                           (t "unexpected end of input"))
                            :safe safe :string-end string-end
                            :closers (coerce (reverse stack) 'simple-string))))
             (value-done (end)
               (when (and one-value (zerop (fill-pointer stack)))
                 (return-from %scan-json end))
               (setf i end
                     safe end
                     state (if (zerop (fill-pointer stack)) :done :after)))
             (open-collection (closer next)
               (when (and max-depth (>= (fill-pointer stack) max-depth))
                 (%limit-error :max-depth max-depth))
               (vector-push-extend closer stack)
               (incf i)
               (setf safe i state next))
             (close-collection (char)
               (if (and (plusp (fill-pointer stack))
                        (char= char (char stack (1- (fill-pointer stack)))))
                   (progn (vector-pop stack) (value-done (1+ i)))
                   (cut i nil)))
             (scan-string (value-p)
               ;; I is at the opening quote. Returns the end after the closing quote.
               ;; KEPT: end of the last whole character or escape; half a
               ;; surrogate pair stays out until its low half is read.
               (let ((j (1+ i)) (kept (1+ i)))
                 (declare (type fixnum j kept))
                 (flet ((stop (position eof-p)
                          (cut position eof-p (and value-p kept))))
                   (loop
                     (when (>= j n) (stop n t))
                     (let ((c (char text j)))
                       (cond ((char= c #\") (return (1+ j)))
                             ((char= c #\\)
                              (when (>= (1+ j) n) (stop n t))
                              (case (char text (1+ j))
                                ((#\" #\\ #\/ #\b #\f #\n #\r #\t)
                                 (incf j 2)
                                 (setf kept j))
                                (#\u
                                 (let ((code 0))
                                   (declare (type fixnum code))
                                   (loop for k of-type fixnum from (+ j 2) below (+ j 6)
                                         do (when (>= k n) (stop n t))
                                            (let ((d (%hex-value (char text k))))
                                              (unless d (stop k nil))
                                              (setf code (+ (* code 16) d))))
                                   (incf j 6)
                                   (unless (<= #xD800 code #xDBFF)
                                     (setf kept j))))
                                (t (stop (1+ j) nil))))
                             ((< (char-code c) #x20) (stop j nil))
                             (t (incf j) (setf kept j))))))))
             (scan-number ()
               ;; -?(0|[1-9][0-9]*)(\.[0-9]+)?([eE][+-]?[0-9]+)? ; a number not
               ;; complete at the cut is dropped. Limits fire as digits are read.
               (let ((j i) (length 0) (exponent 0) (at :start))
                 (declare (type fixnum j length exponent))
                 (loop
                   (let* ((c (if (< j n) (char text j) #\Nul))
                          (digit (and (< j n) (char<= #\0 c #\9)
                                      (- (char-code c) #.(char-code #\0))))
                          (next (case at
                                  (:start (cond ((char= c #\-) :sign)
                                                ((eql digit 0) :zero)
                                                (digit :int)))
                                  (:sign (cond ((eql digit 0) :zero) (digit :int)))
                                  (:zero (cond ((char= c #\.) :dot)
                                               ((char-equal c #\e) :e)))
                                  (:int (cond (digit :int)
                                              ((char= c #\.) :dot)
                                              ((char-equal c #\e) :e)))
                                  (:dot (and digit :frac))
                                  (:frac (cond (digit :frac) ((char-equal c #\e) :e)))
                                  (:e (cond ((or (char= c #\+) (char= c #\-)) :esign)
                                            (digit :exp)))
                                  ((:esign :exp) (and digit :exp)))))
                     (when (or (>= j n) (null next))
                       (cond ((member at '(:zero :int :frac :exp)) (return (value-done j)))
                             ((>= j n) (cut n t))
                             (t (cut j nil))))
                     (when (and max-number-length (> (incf length) max-number-length))
                       (%number-limit-error max-number-length))
                     (when (eq next :exp)
                       (when (> (setf exponent (+ (* 10 exponent) digit)) +max-exponent+)
                         (%exponent-error)))
                     (setf at next)
                     (incf j)))))
             (scan-literal (word)
               (declare (type simple-string word))
               (loop for k of-type fixnum from 0 below (length word)
                     for j of-type fixnum = (+ i k)
                     do (cond ((>= j n) (cut n t))
                              ((char/= (char text j) (schar word k)) (cut j nil))))
               (value-done (+ i (length word))))
             (scan-value (c)
               (case c
                 (#\[ (open-collection #\] :first-elem))
                 (#\{ (open-collection #\} :first-key))
                 (#\" (value-done (scan-string t)))
                 (#\t (scan-literal "true"))
                 (#\f (scan-literal "false"))
                 (#\n (scan-literal "null"))
                 (t (if (or (char= c #\-) (char<= #\0 c #\9))
                        (scan-number)
                        (cut i nil))))))
      (loop
        (loop while (and (< i n) (%json-whitespace-p (char text i)))
              do (incf i))
        (when (>= i n)
          (if (and (eq state :done) (not truncated))
              (return nil)
              (cut n t)))
        (let ((c (char text i)))
          (ecase state
            ((:root :elem :member-value) (scan-value c))
            (:first-elem (if (char= c #\]) (close-collection c) (scan-value c)))
            ((:first-key :key)
             (cond ((and (eq state :first-key) (char= c #\})) (close-collection c))
                   ((char= c #\") (setf i (scan-string nil) state :colon))
                   (t (cut i nil))))
            (:colon (if (char= c #\:)
                        (setf i (1+ i) state :member-value)
                        (cut i nil)))
            (:after (cond ((char= c #\,)
                           (setf i (1+ i)
                                 state (if (char= (char stack (1- (fill-pointer stack))) #\])
                                           :elem :key)))
                          ((or (char= c #\]) (char= c #\})) (close-collection c))
                          (t (cut i nil))))
            (:done (cut i nil))))))))

(defun %scan-json-text (text &key max-depth max-number-length truncated)
  "Scan TEXT against the RFC 8259 grammar. NIL for one well-formed document;
else a %CUT. TRUNCATED: the octets TEXT came from ended inside a UTF-8
sequence, so the end of TEXT is a cut even after a whole value. Signals
JSON-PARSE-LIMIT-ERROR past MAX-DEPTH or MAX-NUMBER-LENGTH and
JSON-PARSE-ERROR for an exponent beyond +MAX-EXPONENT+, up to the cut (#93)."
  (check-type text string)
  (check-type max-depth (or null (integer 0)))
  (check-type max-number-length (or null (integer 0)))
  (let ((max-depth (and max-depth (min max-depth most-positive-fixnum)))
        (max-number-length (and max-number-length
                                (min max-number-length most-positive-fixnum)))
        (text (if (typep text 'simple-string) text (coerce text 'simple-string))))
    (etypecase text
      ((simple-array character (*))
       (%scan-json text max-depth max-number-length truncated))
      (simple-base-string
       (%scan-json text max-depth max-number-length truncated)))))

(defun %syntax-error-at (text position eof-p message cause)
  "The JSON-SYNTAX-ERROR for TEXT malformed at POSITION, CAUSE the backend's
condition or NIL."
  (let ((newline (position #\Newline text :end position :from-end t)))
    ;; :MESSAGE and :CAUSE fill json-error's and serdes-error's slots alike.
    (make-condition 'json-syntax-error
                    :message message
                    :cause cause
                    :position position
                    :line (1+ (count #\Newline text :end position))
                    :column (if newline (- position newline 1) position)
                    :eof-p eof-p)))

(defun %syntax-condition (text cut cause)
  "The JSON-SYNTAX-ERROR for TEXT cut at CUT, CAUSE the backend's condition."
  (%syntax-error-at text (%cut-position cut) (%cut-eof-p cut) (%cut-message cut) cause))

(defun %backend-condition (text keys backend)
  "What BACKEND-DECODE on BACKEND signals for TEXT, known to be malformed:
the cause of the JSON-SYNTAX-ERROR. NIL when it signals nothing (a lenient
backend) or only a limit or duplicate-name error, and for the built-in
backend, which has no condition of its own to carry. Only JSON-ERRORs are
asked for; the result is dropped and no caller handler runs inside."
  (when (and (not (typep backend 'builtin-backend))
             (find-if-not #'%json-whitespace-p text))
    (handler-case (progn (apply #'backend-decode backend text keys) nil)
      ((or json-limit-error json-duplicate-name-error) () nil)
      (json-error (c) (or (json-error-cause c) c)))))

(defun %partial-source-text (source)
  "SOURCE as text, and true when its octets end inside a UTF-8 sequence: that
tail is a truncation, not invalid UTF-8 (#93)."
  (if (and (vectorp source) (not (stringp source)))
      (let ((tail (encoding-protocol:utf-8-incomplete-tail-length source)))
        (values (%octets-text (if (plusp tail)
                                  (subseq source 0 (- (length source) tail))
                                  source))
                (plusp tail)))
      (values (source-text source) nil)))

(defun %close-text (text truncated keys &key max-depth max-number-length (backend (%backend)))
  "(values TEXT NIL) for one whole document. Otherwise the closed text (NIL
when nothing began) and its JSON-SYNTAX-ERROR, BACKEND's condition as cause.
KEYS go to BACKEND-DECODE."
  (let ((cut (%scan-json-text text :max-depth max-depth
                                   :max-number-length max-number-length
                                   :truncated truncated)))
    (if (null cut)
        (values text nil)
        (values (and (%cut-began-p cut) (%closed-text text cut))
                (%syntax-condition text cut (%backend-condition text keys backend))))))

(defun close-json-text (source &key (max-depth *json-max-depth*)
                                 (max-number-length *json-max-number-length*)
                                 (backend *json-backend*))
  "SOURCE (string, UTF-8 octet vector or character stream, read whole) as one
well-formed JSON text, closed off as DECODE :PARTIAL T closes it (#93).
Returns (values TEXT NIL) for a whole document, (values CLOSED-TEXT
CONDITION) for one cut short or malformed, CONDITION the JSON-SYNTAX-ERROR;
its cause is BACKEND's own condition for the text (default *JSON-BACKEND*;
NIL or the built-in backend: no cause). When nothing began, signals that
JSON-SYNTAX-ERROR. Limits signal JSON-PARSE-LIMIT-ERROR, invalid UTF-8
JSON-PARSE-ERROR, as in DECODE. For backends whose parser cannot close a
document itself (event parsers): they pass their own backend (#97)."
  (multiple-value-bind (text truncated) (%partial-source-text source)
    (multiple-value-bind (closed incomplete)
        (%close-text text truncated (list :max-depth max-depth)
                     :max-depth max-depth :max-number-length max-number-length
                     :backend (or backend *builtin-backend*))
      (when (and incomplete (null closed))
        (error incomplete))
      (values closed incomplete))))

(defun %scan-json-value (text start max-depth max-number-length)
  "The end index in TEXT, a simple string, of the JSON value that starts at
START, or the %CUT where it is malformed or ends early (positions in TEXT).
Signals as %SCAN-JSON-TEXT on limits (#88)."
  (let ((max-depth (and max-depth (min max-depth most-positive-fixnum)))
        (max-number-length (and max-number-length
                                (min max-number-length most-positive-fixnum))))
    (etypecase text
      ((simple-array character (*))
       (%scan-json text max-depth max-number-length nil start t))
      (simple-base-string
       (%scan-json text max-depth max-number-length nil start t)))))

(defun decode-all (source &key (max-string-length *json-max-string-length*)
                            (max-depth *json-max-depth*)
                            (max-number-length *json-max-number-length*)
                            (duplicate-keys *json-duplicate-keys*))
  "Every JSON text of SOURCE (string, UTF-8 octet vector or character stream,
read to its end) as a fresh simple-vector, in source order; #() when SOURCE
is empty or JSON whitespace only (#88). Texts are separated by any JSON
whitespace (space, tab, CR, LF) or none: {}[1]\"a\" is three texts, but two
numbers or literals need whitespace between them (12 is one number, 1-2 and
truefalse are malformed). Each element is what DECODE gives for that text on
the same backend (*JSON-BACKEND*, or the built-in backend while it is NIL).
MAX-STRING-LENGTH, MAX-DEPTH, MAX-NUMBER-LENGTH and DUPLICATE-KEYS default
and apply as in DECODE, per text. Malformed text, any other character between
texts (comma, BOM, record separator) and trailing garbage signal
JSON-SYNTAX-ERROR with position, line and column in the whole source and
eof-p true when the source ends inside a text; its cause is NIL and no
SERDES-PROTOCOL:CLOSE-DOCUMENT restart is offered. Texts are checked in
source order, each scanned (syntax, depth, number length) and then decoded
(string length, duplicate names), so the first problem met is signalled."
  (%check-duplicate-keys duplicate-keys)
  (check-type max-string-length (or null (integer 0)))
  (check-type max-depth (or null (integer 0)))
  (check-type max-number-length (or null (integer 0)))
  (let ((keys (list :duplicate-keys duplicate-keys
                    :max-string-length max-string-length :max-depth max-depth))
        (backend (%backend))
        (elements '())
        (count 0))
    (declare (type fixnum count))
    (multiple-value-bind (text truncated) (%partial-source-text source)
      (let ((text (if (typep text 'simple-string) text (coerce text 'simple-string)))
            (i 0)
            ;; Where a top-level number or literal ended, else NIL.
            (scalar-end nil))
        (declare (type simple-string text) (type fixnum i))
        (flet ((fail (position eof-p message)
                 (error (%syntax-error-at text position eof-p message nil))))
          (loop
            (let ((start (position-if-not #'%json-whitespace-p text :start i)))
              (when (null start)
                (when truncated
                  (fail (length text) t "UTF-8 sequence cut short at end of input"))
                (return))
              (let ((c (char text start)))
                (when (and (eql start scalar-end) (find c "-0123456789tfn"))
                  (fail start nil (format nil "unexpected character ~s" c)))
                (let ((end (%scan-json-value text start max-depth max-number-length)))
                  (when (%cut-p end)
                    (fail (%cut-position end) (%cut-eof-p end) (%cut-message end)))
                  (push (let ((*json-max-number-length* max-number-length))
                          (values (apply #'backend-decode backend
                                         (subseq text start end) keys)))
                        elements)
                  (incf count)
                  (setf scalar-end (and (not (find c "[{\"")) end)
                        i end))))))))
    (make-array count :initial-contents (nreverse elements))))
