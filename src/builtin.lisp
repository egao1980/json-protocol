(in-package #:json-protocol)

;;;; The built-in backend (#98, from yaml-protocol#34): json-protocol's own
;;;; JSON reader and writer, no dependency. jzon is the reference for every
;;;; decoded value, encoded text and condition kind. The class,
;;;; MAKE-BUILTIN-BACKEND and *BUILTIN-BACKEND* are in protocol.lisp.

;;; Numbers in

(declaim (type (simple-array double-float (23)) *exact-powers-of-ten*))
(defparameter *exact-powers-of-ten*
  (let ((powers (make-array 23 :element-type 'double-float)))
    (dotimes (k 23 powers)
      (setf (aref powers k) (float (expt 10 k) 1d0))))
  "10^0 … 10^22 as doubles, every one exact.")

(defun %ratio-double (num den)
  "NUM / DEN, positive integers, as the nearest DOUBLE-FLOAT (ties to even),
or NIL when that is past the largest double or rounds to zero. Integers only,
so the one rounding is exact on every Lisp."
  (let ((s (- 55 (- (integer-length num) (integer-length den)))))
    ;; Q has 55 or 56 bits; the value is (Q + R/DEN') * 2^-S.
    (multiple-value-bind (q r) (if (plusp s)
                                   (floor (ash num s) den)
                                   (floor num (ash den (- s))))
      (let* ((length (integer-length q))
             ;; 53 bits, fewer below the smallest normal (unit 2^-1074).
             (drop (max (- length 53) (- s 1074))))
        (when (<= drop length)
          (let* ((keep (ash q (- drop)))
                 (rest (ldb (byte drop 0) q))
                 (half (ash 1 (1- drop)))
                 (keep (if (or (> rest half)
                               (and (= rest half) (or (plusp r) (oddp keep))))
                           (1+ keep)
                           keep))
                 (exponent (- drop s)))
            (and (plusp keep)
                 (<= (+ (integer-length keep) exponent) 1024)
                 ;; KEEP has at most 53 bits: both steps are exact.
                 (scale-float (float keep 1d0) exponent))))))))

(defun %decimal-double (m e10)
  "M * 10^E10, M a non-negative integer, as the nearest DOUBLE-FLOAT (ties to
even), or NIL when that is past the largest double or rounds to zero. Does
not read *READ-DEFAULT-FLOAT-FORMAT*."
  (declare (type unsigned-byte m) (type fixnum e10))
  (cond ((zerop m) 0d0)
        ;; Exact operands, one rounding (Clinger's fast path).
        ((and (< m #.(expt 2 53)) (<= -22 e10 22))
         (let ((d (float m 1d0)) (p (aref *exact-powers-of-ten* (abs e10))))
           (if (minusp e10) (/ d p) (* d p))))
        (t
         (let ((bits (integer-length m)))
           ;; log10 2 lies between 0.30102 and 0.30104: bound the magnitude
           ;; before any EXPT, so 1e99999 builds no bignum.
           (cond ((> (+ e10 (floor (* (1- bits) 30102) 100000)) 308) nil)
                 ((<= (+ e10 (ceiling (* bits 30104) 100000)) -324) nil)
                 ((minusp e10) (%ratio-double m (expt 10 (- e10))))
                 (t (%ratio-double (* m (expt 10 e10)) 1)))))))

(declaim (inline %digit-p))
(defun %digit-p (char)
  (char<= #\0 char #\9))

(defun %digits-integer (text start end)
  "The decimal digits of TEXT from START to END as an integer."
  (declare (type (simple-array character (*)) text) (type fixnum start end))
  (if (< (- end start) #.(floor (log most-positive-fixnum 10)))
      (let ((n 0))
        (declare (type fixnum n))
        (loop for i of-type fixnum from start below end
              do (setf n (+ (* n 10) (- (char-code (schar text i)) #.(char-code #\0)))))
        n)
      (parse-integer text :start start :end end)))

;;; Reader

(defun %simple-character-text (text)
  "TEXT as a (SIMPLE-ARRAY CHARACTER (*)), copied only when it is not one."
  (if (typep text '(simple-array character (*)))
      text
      (coerce text '(simple-array character (*)))))

(defun %read-json (text policy max-depth max-string-length max-number-length)
  "The one JSON value in TEXT, read in one pass with an explicit stack: objects
as EQUAL hash-tables (members through STORE-MEMBER under POLICY), arrays as
simple vectors, numbers with . or an exponent as double-floats. Malformed
text signals JSON-SYNTAX-ERROR (no cause); a limit, JSON-PARSE-LIMIT-ERROR;
a number outside the double range, JSON-PARSE-ERROR."
  (declare (type (simple-array character (*)) text)
           (type (or null (integer 0)) max-depth max-string-length max-number-length)
           (optimize (speed 1) (safety 1)))
  (let ((n (length text)) (i 0) (depth 0)
        (stack '()) (names '()) (value nil) (buffer nil))
    (declare (type fixnum n i depth))
    (labels ((fail (position message)
               (error (%syntax-error-at text position (>= position n) message nil)))
             (here-p (char)
               (and (< i n) (char= (schar text i) char)))
             (skip-whitespace ()
               (loop while (and (< i n)
                                (let ((c (schar text i)))
                                  (or (char= c #\Space) (char= c #\Newline)
                                      (char= c #\Return) (char= c #\Tab))))
                     do (incf i)))
             (string-limit (length)
               (when (and max-string-length (> length max-string-length))
                 (%limit-error :max-string-length max-string-length)))
             (hex4 (start)
               ;; The code of 4 hex digits at START, or NIL.
               (when (<= (+ start 4) n)
                 (let ((code 0))
                   (declare (type fixnum code))
                   (loop for k of-type fixnum from start below (+ start 4)
                         for v = (%hex-value (schar text k))
                         do (if v (setf code (+ (* code 16) v)) (return-from hex4 nil)))
                   code)))
             (read-escape (out)
               ;; I at a backslash: push the character(s) it stands for to OUT.
               (let ((j (1+ i)))
                 (declare (type fixnum j))
                 (when (>= j n) (fail j "unterminated escape"))
                 (let ((c (case (schar text j)
                            (#\" #\") (#\\ #\\) (#\/ #\/)
                            (#\b #\Backspace) (#\f #\Page) (#\n #\Newline)
                            (#\r #\Return) (#\t #\Tab)
                            (#\u nil)
                            (t (fail i "invalid escape")))))
                   (if c
                       (progn (vector-push-extend c out) (setf i (1+ j)))
                       (let ((code (hex4 (1+ j))))
                         (unless code
                           (fail i (if (> (+ j 5) n) "unterminated escape" "invalid \\u escape")))
                         (setf i (+ j 5))
                         (let ((low (and (> char-code-limit #x10000)
                                         (<= #xD800 code #xDBFF)
                                         (<= (+ i 6) n)
                                         (char= (schar text i) #\\)
                                         (char= (schar text (1+ i)) #\u)
                                         (hex4 (+ i 2)))))
                           (cond ((and low (<= #xDC00 low #xDFFF))
                                  (setf i (+ i 6))
                                  (vector-push-extend
                                   (code-char (+ #x10000 (ash (- code #xD800) 10) (- low #xDC00)))
                                   out))
                                 (t
                                  ;; A lone surrogate is its own code point.
                                  (vector-push-extend (or (code-char code) (code-char #xFFFD))
                                                      out)))))))))
             (read-string ()
               ;; I at the opening quote.
               (incf i)
               (let ((start i))
                 (declare (type fixnum start))
                 (loop
                   (when (>= i n) (fail i "unterminated string"))
                   (let ((c (schar text i)))
                     (cond ((char= c #\")
                            (string-limit (- i start))
                            (incf i)
                            (return (subseq text start (1- i))))
                           ((char= c #\\) (return (read-escaped start)))
                           ((< (char-code c) #x20) (fail i "control character in a string"))
                           (t (incf i)))))))
             (read-escaped (start)
               (let ((out (or buffer
                              (setf buffer (make-array 64 :element-type 'character
                                                          :adjustable t :fill-pointer 0)))))
                 (setf (fill-pointer out) 0)
                 (loop for k of-type fixnum from start below i
                       do (vector-push-extend (schar text k) out))
                 (loop
                   (when (>= i n) (fail i "unterminated string"))
                   (let ((c (schar text i)))
                     (cond ((char= c #\")
                            (incf i)
                            (string-limit (fill-pointer out))
                            (return (coerce out '(simple-array character (*)))))
                           ((char= c #\\) (read-escape out))
                           ((< (char-code c) #x20) (fail i "control character in a string"))
                           (t (vector-push-extend c out) (incf i)))))))
             (digits ()
               (loop while (and (< i n) (%digit-p (schar text i))) do (incf i)))
             (read-number ()
               (let ((start i) (negative nil))
                 (declare (type fixnum start))
                 (when (here-p #\-) (setf negative t) (incf i))
                 (let ((int-start i))
                   (cond ((here-p #\0) (incf i))
                         ((and (< i n) (%digit-p (schar text i))) (digits))
                         (t (fail i "number without digits")))
                   (let ((int-end i) (frac-start i) (frac-end i)
                         (exponent 0) (exponent-negative nil) (float nil))
                     (declare (type fixnum int-end frac-start frac-end exponent))
                     (when (here-p #\.)
                       (incf i)
                       (setf frac-start i float t)
                       (unless (and (< i n) (%digit-p (schar text i)))
                         (fail i "no digits after the point"))
                       (digits)
                       (setf frac-end i))
                     (when (and (< i n) (char-equal (schar text i) #\e))
                       (incf i)
                       (setf float t)
                       (cond ((here-p #\-) (setf exponent-negative t) (incf i))
                             ((here-p #\+) (incf i)))
                       (unless (and (< i n) (%digit-p (schar text i)))
                         (fail i "no digits in the exponent"))
                       (loop while (and (< i n) (%digit-p (schar text i)))
                             do (setf exponent (min (+ (* exponent 10)
                                                       (- (char-code (schar text i))
                                                          #.(char-code #\0)))
                                                    (1+ +max-exponent+)))
                                (incf i)))
                     (when (and max-number-length (> (- i start) max-number-length))
                       (%number-limit-error max-number-length))
                     (when (> exponent +max-exponent+) (%exponent-error))
                     (if (not float)
                         (let ((m (%digits-integer text int-start int-end)))
                           (cond ((not negative) m)
                                 ((zerop m) -0.0d0) ; jzon
                                 (t (- m))))
                         (let* ((fraction (- frac-end frac-start))
                                (m (+ (* (%digits-integer text int-start int-end) (expt 10 fraction))
                                      (%digits-integer text frac-start frac-end)))
                                (d (%decimal-double
                                    m (- (if exponent-negative (- exponent) exponent) fraction))))
                           (unless d
                             (error 'json-parse-error
                                    :message (format nil "number outside the double-float range: ~a"
                                                     (subseq text start (min i (+ start 40))))))
                           (if negative (- d) d)))))))
             (read-literal (word result)
               (let ((end (+ i (length word))))
                 (declare (type fixnum end))
                 (unless (and (<= end n) (string= word text :start2 i :end2 end))
                   (fail i "invalid literal"))
                 (setf i end)
                 result))
             (array-vector (frame)
               ;; FRAME: (reversed elements . count).
               (let ((v (make-array (the fixnum (cdr frame)))))
                 (loop for k of-type fixnum downfrom (1- (the fixnum (cdr frame)))
                       for x in (car frame)
                       do (setf (svref v k) x))
                 v)))
      (declare (inline here-p skip-whitespace string-limit digits))
      (tagbody
       read-value
         (skip-whitespace)
         (when (>= i n) (fail i "expected a value"))
         (let ((c (schar text i)))
           (case c
             ((#\{ #\[)
              (when (and max-depth (>= depth max-depth))
                (%limit-error :max-depth max-depth))
              (incf depth)
              (incf i)
              (skip-whitespace)
              (cond ((char= c #\{)
                     (let ((table (make-hash-table :test #'equal)))
                       (cond ((here-p #\})
                              (incf i) (decf depth) (setf value table) (go have-value))
                             (t (push table stack) (go read-name)))))
                    ((here-p #\])
                     (incf i) (decf depth) (setf value (vector)) (go have-value))
                    (t (push (cons '() 0) stack) (go read-value))))
             (#\" (setf value (read-string)))
             (#\t (setf value (read-literal "true" t)))
             (#\f (setf value (read-literal "false" nil)))
             (#\n (setf value (read-literal "null" :null)))
             (t (if (or (char= c #\-) (%digit-p c))
                    (setf value (read-number))
                    (fail i "unexpected character")))))
       have-value
         (when (null stack) (go done))
         (skip-whitespace)
         (let ((frame (first stack)))
           (if (hash-table-p frame)
               (progn
                 (store-member frame (pop names) value policy)
                 (cond ((here-p #\,) (incf i) (go read-name))
                       ((here-p #\})
                        (incf i) (pop stack) (decf depth) (setf value frame) (go have-value))
                       (t (fail i "expected , or } after a member"))))
               (progn
                 (push value (car frame))
                 (incf (the fixnum (cdr frame)))
                 (cond ((here-p #\,) (incf i) (go read-value))
                       ((here-p #\])
                        (incf i) (pop stack) (decf depth)
                        (setf value (array-vector frame))
                        (go have-value))
                       (t (fail i "expected , or ] after an element"))))))
       read-name
         (skip-whitespace)
         (unless (here-p #\") (fail i "expected a member name"))
         (push (read-string) names)
         (skip-whitespace)
         (unless (here-p #\:) (fail i "expected : after a member name"))
         (incf i)
         (go read-value)
       done
         (skip-whitespace)
         (when (< i n) (fail i "text after the value")))
      value)))

;;; Numbers out

(defun %shortest-digits (x)
  "DIGITS (no leading or trailing zeros) and POINT, X = 0.DIGITS * 10^POINT,
for positive finite X: the fewest digits, at least 2, that read back as X.
When two such candidates exist, a double takes the closer one (ties to even),
a single the lower one: jzon's Schubfach output, checked on random floats of
both formats. Exact, in integers and rationals."
  (multiple-value-bind (f e) (integer-decode-float x)
    (let* ((single (typep x 'single-float))
           (precision (float-digits x))
           (min-exponent (if single -149 -1074))
           (v (* f (expt 2 e)))
           (up (/ (expt 2 e) 2))
           ;; Below a power of two the gap to the next lower float is half as wide.
           (down (if (and (= f (expt 2 (1- precision))) (> e min-exponent)) (/ up 2) up))
           (low (- v down))
           (high (+ v up))
           (inclusive (evenp f))
           (point (let ((k (floor (log (float x 1d0) 10d0))))
                    (loop while (>= v (expt 10 (1+ k))) do (incf k))
                    (loop while (< v (expt 10 k)) do (decf k))
                    (1+ k))))
      (flet ((inside-p (c) (if inclusive (<= low c high) (< low c high))))
        (loop for length from 2 ; Schubfach: never fewer than 2 (4.9e-324, not 5e-324)
              do (let* ((scale (expt 10 (- point length)))
                        (lower (floor v scale))
                        (upper (1+ lower))
                        (lower-p (inside-p (* lower scale)))
                        (upper-p (inside-p (* upper scale))))
                   (when (or lower-p upper-p)
                     (let* ((c (cond ((and lower-p upper-p (not single))
                                      (let ((dl (- v (* lower scale))) (du (- (* upper scale) v)))
                                        (cond ((< dl du) lower)
                                              ((> dl du) upper)
                                              ((evenp lower) lower)
                                              (t upper))))
                                     (lower-p lower)
                                     (t upper)))
                            (s (format nil "~D" c))
                            (end (1+ (position #\0 s :test-not #'char= :from-end t))))
                       (return (values (subseq s 0 end)
                                       (if (> (length s) length) (1+ point) point)))))))))))

(defun %write-json-float (x stream)
  "Write float X as jzon does: fixed notation for 1e-3 <= |X| < 1e7, else
d.ddde-N, always a fraction digit. Infinities and NaN signal JSON-ENCODE-ERROR."
  (let ((special (float-special x)))
    (when special
      (error 'json-encode-error
             :message (format nil "JSON has no ~(~a~): ~a" special x))))
  (when (minusp (float-sign x)) (write-char #\- stream))
  (if (zerop x)
      (write-string "0.0" stream)
      (multiple-value-bind (digits point) (%shortest-digits (abs x))
        (let ((n (length digits)))
          (cond ((not (<= -2 point 7))
                 (write-char (char digits 0) stream)
                 (write-char #\. stream)
                 (if (> n 1)
                     (write-string digits stream :start 1)
                     (write-char #\0 stream))
                 (write-char #\e stream)
                 (format stream "~D" (1- point)))
                ((<= point 0)
                 (write-string "0." stream)
                 (loop repeat (- point) do (write-char #\0 stream))
                 (write-string digits stream))
                ((< point n)
                 (write-string digits stream :end point)
                 (write-char #\. stream)
                 (write-string digits stream :start point))
                (t
                 (write-string digits stream)
                 (loop repeat (- point n) do (write-char #\0 stream))
                 (write-string ".0" stream)))))))

;;; Writer

(defun %write-json (value stream)
  "Write VALUE to STREAM as compact JSON per the json-protocol mapping
(JSON-KIND, JSON-MEMBERS, JSON-VALUE), as jzon's backend writes it."
  (with-json-value (value value)
    (ecase (json-kind value)
      (:null (write-string "null" stream))
      (:true (write-string "true" stream))
      (:false (write-string "false" stream))
      (:string (write-json-string value stream :hex-case :upper))
      (:number
       (etypecase value
         (integer (let ((*print-base* 10) (*print-radix* nil))
                    (princ value stream)))
         (ratio (%write-json-float (coerce value 'double-float) stream))
         (float (%write-json-float value stream))))
      (:object
       (write-char #\{ stream)
       (let ((first t))
         (do-json-members (name v value)
           (if first (setf first nil) (write-char #\, stream))
           (write-json-string name stream :hex-case :upper)
           (write-char #\: stream)
           (%write-json v stream)))
       (write-char #\} stream))
      (:array
       (write-char #\[ stream)
       (let ((first t))
         (map nil (lambda (x)
                    (if first (setf first nil) (write-char #\, stream))
                    (%write-json x stream))
              value))
       (write-char #\] stream)))))

;;; The backend

(defmethod backend-encode ((backend builtin-backend) value &key stream)
  (with-json-translation (json-encode-error :prefix "JSON encode failed")
    (if stream
        (progn (%write-json value stream) (values))
        (with-output-to-string (out)
          (%write-json value out)))))

(defmethod backend-decode ((backend builtin-backend) source
                           &key max-string-length max-depth
                             (duplicate-keys *json-duplicate-keys*))
  "Read SOURCE (string, UTF-8 octet vector or character stream) with the
built-in reader. MAX-STRING-LENGTH and MAX-DEPTH as given (NIL: none);
numbers are limited by *JSON-MAX-NUMBER-LENGTH*, which DECODE binds to its own
MAX-NUMBER-LENGTH. DUPLICATE-KEYS :BACKEND is :LAST."
  (%read-json (%simple-character-text (source-text source))
              duplicate-keys max-depth max-string-length *json-max-number-length*))

(defun use-builtin-backend ()
  "Bind *JSON-BACKEND* to a fresh built-in backend and install the serdes
hooks, as USE-JZON-BACKEND does. Returns the backend."
  (prog1 (setf *json-backend* (make-builtin-backend))
    (install-serdes-json-hooks)))
