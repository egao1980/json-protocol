(in-package #:json-protocol/tests)

;;;; #98 (from yaml-protocol#34): the built-in backend, json-protocol's own
;;;; reader and writer with no third-party code. USE-BUILTIN-BACKEND selects
;;;; it; DECODE and ENCODE use it whenever *JSON-BACKEND* is NIL. The shared
;;;; suites run it as "builtin" next to jzon and yason (conformance,
;;;; hardening, surrogate, partial, python, mapping). This file holds what is
;;;; its own: the API, the no-backend default, and the same outcome as jzon
;;;; on a corpus of edge cases (docs/builtin-backend.md).

(defmacro with-no-backend (&body body)
  "Run BODY with no backend selected."
  `(let ((*json-backend* nil)) ,@body))

(defun %same-value (a b)
  "A and B are the same decoded JSON: numbers EQL (type and sign of zero
included), strings STRING=, vectors and EQUAL hash-tables member by member."
  (cond ((and (stringp a) (stringp b)) (string= a b))
        ((or (stringp a) (stringp b)) nil)
        ((and (vectorp a) (vectorp b))
         (and (= (length a) (length b)) (every #'%same-value a b)))
        ((and (hash-table-p a) (hash-table-p b))
         (and (= (hash-table-count a) (hash-table-count b))
              (eq 'equal (hash-table-test a))
              (eq 'equal (hash-table-test b))
              (loop for k being the hash-keys of a using (hash-value v)
                    always (multiple-value-bind (w found) (gethash k b)
                             (and found (%same-value v w))))))
        (t (eql a b))))

(defun %error-kind (e types)
  (find-if (lambda (type) (typep e type)) types))

(defun %decode-outcome (text &rest keys)
  "(:VALUE V) or (:ERROR TYPE), TYPE the most specific of the protocol's
parse conditions."
  (handler-case (list :value (apply #'decode text keys))
    (json-parse-error (e)
      (list :error (%error-kind e '(json-parse-limit-error json-duplicate-name-error
                                    json-syntax-error json-parse-error))))))

(defun %encode-outcome (value)
  (handler-case (list :value (encode value))
    (json-encode-error (e)
      (list :error (%error-kind e '(json-circular-value-error json-key-error
                                    json-unsupported-value-error json-encode-error))))))

(defun %same-outcome (a b)
  (and (eq (first a) (first b))
       (if (eq :value (first a))
           (%same-value (second a) (second b))
           (eq (second a) (second b)))))

(deftest builtin-backend-api
  (let ((backend (make-builtin-backend)))
    (ok (typep backend 'builtin-backend))
    (ok (typep backend 'json-backend)))
  (let ((old *json-backend*))
    (unwind-protect
         (let ((backend (use-builtin-backend)))
           (ok (typep backend 'builtin-backend))
           (ok (eq backend *json-backend*)))
      (setf *json-backend* old)))
  (let ((backend (make-builtin-backend)))
    (ok (string= "[1,\"a\",null]" (backend-encode backend (vector 1 "a" :null))))
    (ok (string= "{\"a\":true}"
                 (with-output-to-string (s) (backend-encode backend '(("a" . t)) :stream s))))
    (ok (null (multiple-value-list
               (backend-encode backend 1 :stream (make-broadcast-stream)))))
    (ok (equalp #(1 2) (backend-decode backend "[1,2]")))
    (ok (string= "é" (backend-decode backend (encoding-protocol:encode "\"é\"" :encoding :utf-8)))
        "UTF-8 octets")
    (with-input-from-string (in "{\"k\":[true,false]}")
      (ok (equalp #(t nil) (gethash "k" (backend-decode backend in))) "character stream"))
    ;; BACKEND-DECODE takes the limits and the policy itself, as jzon's does.
    (ok (signals (backend-decode backend "[[1]]" :max-depth 1) 'json-parse-limit-error))
    (ok (signals (backend-decode backend "\"abcd\"" :max-string-length 3)
                 'json-parse-limit-error))
    (ok (signals (backend-decode backend "{\"a\":1,\"a\":2}" :duplicate-keys :error)
                 'json-duplicate-name-error))
    (ok (eql 1 (gethash "a" (backend-decode backend "{\"a\":1,\"a\":2}" :duplicate-keys :first))))
    (ok (eql 2 (gethash "a" (backend-decode backend "{\"a\":1,\"a\":2}" :duplicate-keys :last))))
    (ok (eql 2 (gethash "a" (backend-decode backend "{\"a\":1,\"a\":2}" :duplicate-keys :backend)))
        "own policy: the last value")))

(deftest no-backend-uses-builtin
  (with-no-backend
      (ok (%same-value (vector 1 2.5d0 "x" :null t nil)
                       (decode "[1,2.5,\"x\",null,true,false]")))
    (ok (string= "{\"z\":1,\"a\":[true,null]}" (encode '(("z" . 1) ("a" . #(t :null))))))
    (ok (string= "\"x\"" (with-output-to-string (s) (encode "x" :stream s))))
    (ok (equalp #(1) (decode-octets (encode-to-octets #(1)))))
    (ok (string= "[1, 2]" (encode #(1 2) :style :python)))
    (ok (null *json-backend*) "nothing selected as a side effect")
    ;; Every limit and the duplicate-name policy.
    (ok (signals (decode "[[1]]" :max-depth 1) 'json-parse-limit-error))
    (ok (eq :max-depth (%limit-kind-of (lambda () (decode (%nested 513))))) "default depth 512")
    (ok (eq :max-number-length (%limit-kind-of (lambda () (decode "12345" :max-number-length 4)))))
    (ok (eq :max-number-length (%limit-kind-of (lambda () (decode (%digits 4301))))) "default 4300")
    (ok (eq :max-string-length (%limit-kind-of (lambda () (decode "\"abcd\"" :max-string-length 3)))))
    (let ((*json-max-string-length* 3))
      (ok (eq :max-string-length (%limit-kind-of (lambda () (decode "{\"abcd\":1}"))))))
    (ok (signals (decode "{\"a\":1,\"a\":2}" :duplicate-keys :error) 'json-duplicate-name-error))
    (ok (eql 2 (gethash "a" (decode "{\"a\":1,\"a\":2}"))) ":backend is :last")
    (let ((*json-duplicate-keys* :first))
      (ok (eql 1 (gethash "a" (decode "{\"a\":1,\"a\":2}")))))
    ;; Syntax errors, partial documents, values outside the mapping.
    (ok (signals (decode "[1,") 'json-syntax-error))
    (ok (equalp #(1) (decode "[1," :partial t)))
    (ok (equalp #(1) (handler-bind ((json-syntax-error #'serdes-protocol:close-document))
                       (decode "[1,"))))
    (ok (signals (encode #c(1 2)) 'json-unsupported-value-error))
    (let ((inf (%py-special-float "inf")))
      (when inf
        (ok (signals (encode (vector inf)) 'json-encode-error) "no Infinity in JSON")))))

(deftest no-backend-serves-serdes-json ; #109
  (let ((serdes-protocol:*serdes-format* :xml)
        (serdes-protocol:*serdes-backend* nil))
    (with-no-backend
      (ok (install-serdes-json-hooks))
      (ok (equalp #(1 :null) (serdes-protocol:decode "[1,null]" :format :json)))
      (ok (string= "{\"b\":1,\"a\":false}"
                   (serdes-protocol:encode '(("b" . 1) ("a")) :format :json)))
      (ok (null *json-backend*) "nothing selected as a side effect"))
    (ok (eq :xml serdes-protocol:*serdes-format*))
    (ok (null serdes-protocol:*serdes-backend*))))

(deftest builtin-floats-are-double
  ;; As jzon: every JSON float reads as a DOUBLE-FLOAT, whatever
  ;; *READ-DEFAULT-FLOAT-FORMAT* says; an integer reads as an integer.
  (with-backend (:builtin)
    (let ((*read-default-float-format* 'single-float))
      (ok (eql 1.5d0 (decode "1.5")))
      (ok (eql 100.0d0 (decode "1e2")))
      (ok (eql -0.0d0 (decode "-0.0")))
      (ok (eql 12345678901234567890 (decode "12345678901234567890"))))))

;;; Same outcome as jzon: value (numbers EQL) or condition kind.

(defparameter *builtin-decode-corpus*
  (list
   ;; numbers
   "0" "-0" "1" "-1" "-0.0" "0.0" "1.0" "1.5e3" "1E2" "1e+2" "-1.5E-2" "0e0" "-0e0" "0.1"
   "123456789012345678901234567890" "-123456789012345678901234567890"
   "1.7976931348623157e308" "1.8e308" "1E400" "-1e400" "1e-400" "5e-324" "4.9e-324" "2e-324"
   "2.2250738585072014e-308" "0.30000000000000004" "9007199254740993" "1.0000000000000002"
   "01" "-01" "1." ".5" "+1" "-" "1e" "1e+" "0x10" "1_000" "--1"
   "NaN" "Infinity" "-Infinity" "nan"
   ;; literals
   "true" "false" "null" "tru" "nulls" "True" "NULL"
   ;; strings and escapes
   "\"\"" "\"abc\"" "\"\\\"\\\\\\/\\b\\f\\n\\r\\t\"" "\"\\u00e9\\u00E9\"" "\"\\u0000\""
   "\"\\ud83d\\ude00\"" "\"\\uD834\\uDD1E\"" "\"\\ud83d\"" "\"\\ude00x\"" "\"\\ud83dx\\ude00\""
   "\"\\x\"" "\"\\u12\"" "\"\\u12g4\"" "\"\\'\"" "\"abc" "\"\\"
   (format nil "\"a~cb\"" #\Tab) (format nil "\"a~cb\"" #\Newline)
   (format nil "\"a~cb\"" (code-char 0)) (format nil "\"a~cb\"" (code-char #x1f))
   (format nil "\"a~cb\"" (code-char #x7f)) (format nil "\"a~cb\"" (code-char #x2028))
   (format nil "\"~a\"" (encoding-protocol:code-point-string #x1F600))
   ;; whitespace
   " [1] " (format nil "~c~c~c[1]~c" #\Space #\Tab #\Return #\Newline)
   (format nil "~c1" #\Page) (format nil "1~c" (code-char 160)) (format nil "~c[1]" (code-char #xfeff))
   "" "   "
   ;; structure
   "[]" "{}" "[[]]" "[1,2]" "[ 1 , 2 ]" "{\"a\":1}" "{ \"a\" : [ ] }" "{\"\":0}"
   "[1,]" "[,1]" "[1 2]" "{\"a\":1,}" "{\"a\"}" "{\"a\" 1}" "{a:1}" "{'a':1}" "{1:1}"
   "[1] x" "[1]]" "{}{}" "[" "]" "{" "}" "[1" "{\"a\":" "// c\n1" "1 # c"
   "{\"a\":1,\"b\":{\"a\":2,\"a\":3},\"a\":4}" "{\"x\":1,\"X\":2}" "{\"n\\u0061me\":1,\"name\":2}"))

(defun %corpus-document (n)
  "A JSON-shaped document of N records: strings, numbers, nesting, escapes."
  (encode
   (coerce
    (loop for i below n
          collect `(("id" . ,i)
                    ("name" . ,(format nil "item ~D \"q\" ~C" i (code-char (+ #x3b1 (mod i 20)))))
                    ("price" . ,(/ (* i 37) 8d0))
                    ("ratio" . ,(- (/ i 7d0)))
                    ("big" . ,(expt 3 (mod i 50)))
                    ("tags" . ,(vector "a" "b" (format nil "t~D" (mod i 5))))
                    ("ok" . ,(evenp i))
                    ("none" . :null)
                    ("nested" . (("x" . (("y" . #(1 2 #(3 #(4))))))))))
    'vector)))

(deftest builtin-decodes-as-jzon
  (let ((bad '()) (texts (append *builtin-decode-corpus* (list (%corpus-document 300)))))
    (dolist (text texts)
      (dolist (policy '(:backend :first :last :error))
        (let ((jzon (with-backend (:jzon) (%decode-outcome text :duplicate-keys policy)))
              (builtin (with-backend (:builtin) (%decode-outcome text :duplicate-keys policy)))
              (none (with-no-backend (%decode-outcome text :duplicate-keys policy))))
          (unless (and (%same-outcome jzon builtin) (%same-outcome jzon none))
            (push (list text policy jzon builtin) bad)))))
    (ok (null bad)
        (format nil "~D of ~D agree with jzon~@[, first ~S~]"
                (- (* 4 (length texts)) (length bad)) (* 4 (length texts)) (first (last bad))))))

(defun %builtin-encode-corpus ()
  (let ((table (make-hash-table :test #'equal)))
    (setf (gethash "b" table) 1 (gethash "a" table) #(2) (gethash :c table) '(("z" . :null)))
    (append
     (list 0 1 -1 (expt 2 70) (- (expt 2 70)) 1/2 1/3 -7/4
           1.5d0 1.0d0 -1.0d0 0.0d0 -0.0d0 0.1d0 1d21 1d-7 1d300 1d-300 123456789.125d0
           most-positive-double-float least-positive-double-float most-negative-double-float
           1.5f0 0.1f0 -0.0f0 most-positive-single-float
           "" "abc" "/" "\\" "\"" (string (code-char 0)) (string (code-char #x1f))
           (format nil "a~cb~cc~cd~ce~cf" #\Tab #\Newline #\Return #\Backspace #\Page)
           (format nil "~c~c~c~c" (code-char #x7f) (code-char #x2028) (code-char #x2029) (code-char #xfeff))
           (concatenate 'string "é" (encoding-protocol:code-point-string #x1F600))
           :null t nil #() (vector 1 "a" nil) '(1 2 3) '(("a" . 1) ("b" . (1 2)))
           '((:k . 1) ("j" . 2) ("k" . 3)) table (vector table table)
           (let ((v :null)) (dotimes (i 60 v) (setf v (vector v))))
           :keyword #\a #c(1 2) (make-%point :x 1))
     (let ((inf (%py-special-float "inf")) (nan (%py-special-float "nan")))
       (when inf (list inf (- inf) nan (vector 1 inf)))))))

(deftest builtin-encodes-as-jzon
  (let ((bad '()) (cases (%builtin-encode-corpus)))
    (dolist (value cases)
      (let ((jzon (with-backend (:jzon) (%encode-outcome value)))
            (builtin (with-backend (:builtin) (%encode-outcome value)))
            (none (with-no-backend (%encode-outcome value))))
        (unless (and (equal jzon builtin) (equal jzon none))
          (push (list value jzon builtin) bad))))
    (ok (null bad)
        (format nil "~D of ~D agree with jzon~@[, first ~S~]"
                (- (length cases) (length bad)) (length cases) (first (last bad))))
    (let ((value (with-backend (:jzon) (decode (%corpus-document 300)))))
      (ok (string= (with-backend (:jzon) (encode value)) (with-backend (:builtin) (encode value)))
          "a decoded JSON-shaped document"))))

;;; json-protocol#120: the digits are found in scaled integers; the
;;; definition, in rationals, is the reference.

(defun %reference-digits (x min-digits closest)
  "(DIGITS POINT), |X| = 0.DIGITS * 10^POINT: the fewest digits, at least
MIN-DIGITS, that read back as X, straight from the definition."
  (multiple-value-bind (f e) (integer-decode-float (abs x))
    (let* ((single (typep x 'single-float))
           (v (* f (expt 2 e)))
           (up (/ (expt 2 e) 2))
           (down (if (and (= f (expt 2 (1- (float-digits x)))) (> e (if single -149 -1074)))
                     (/ up 2)
                     up))
           (low (- v down))
           (high (+ v up))
           (point (let ((k (floor (log (float (abs x) 1d0) 10d0))))
                    (loop while (>= v (expt 10 (1+ k))) do (incf k))
                    (loop while (< v (expt 10 k)) do (decf k))
                    (1+ k))))
      (flet ((inside-p (c) (if (evenp f) (<= low c high) (< low c high))))
        (loop for length from min-digits
              do (let* ((scale (expt 10 (- point length)))
                        (lower (floor v scale))
                        (upper (1+ lower))
                        (lower-p (inside-p (* lower scale)))
                        (upper-p (inside-p (* upper scale)))
                        (c (cond ((and lower-p upper-p closest) (round v scale))
                                 (lower-p lower)
                                 (upper-p upper))))
                   (when c
                     (let ((s (format nil "~D" c)))
                       (return (list (string-right-trim "0" s)
                                     (+ point (- (length s) length))))))))))))

(defun %text-digits (text)
  "(DIGITS POINT) of the JSON number TEXT, as %REFERENCE-DIGITS gives them."
  (let* ((text (string-left-trim "-" text))
         (e (position #\e text))
         (mantissa (subseq text 0 e))
         (dot (or (position #\. mantissa) (length mantissa)))
         (all (remove #\. mantissa))
         (start (position #\0 all :test-not #'char=)))
    (list (string-right-trim "0" (subseq all start))
          (+ (- dot start) (if e (parse-integer text :start (1+ e)) 0)))))

(defun %float-corpus ()
  "Floats of both formats: every power of two and of ten with its neighbours,
the ends of the range, subnormals, short decimals, pseudo-random ones."
  (let ((floats '()) (seed 120))
    (labels ((next (n)
               (setf seed (mod (+ (* seed 6364136223846793005) 1442695040888963407) (expt 2 64)))
               (mod (ash seed -11) n))
             (add (significand exponent one)
               (push (scale-float (float significand one) exponent) floats))
             (format-floats (one precision min-exponent max-exponent least max-ten)
               (let ((hidden (expt 2 (1- precision))))
                 (loop for e from min-exponent to max-exponent
                       do (add hidden e one)
                          (add (1+ hidden) e one)
                          (add (1- (* 2 hidden)) e one)
                          (add (+ hidden (next hidden)) e one))
                 (loop for k from 1 to 64
                       do (push (* k least) floats)
                          (push (* (1+ (next (1- hidden))) least) floats))
                 (loop for k from (- max-ten) to max-ten
                       do (let ((ten (coerce (expt 10 k) (type-of one))))
                            (push ten floats)
                            (multiple-value-bind (f e) (integer-decode-float ten)
                              (add (1+ f) e one)
                              (add (1- f) e one))))
                 (loop repeat 500
                       do (push (/ (float (next 100000) one) 100) floats)))))
      (format-floats 1d0 53 -1074 971 least-positive-double-float 300)
      (format-floats 1f0 24 -149 104 least-positive-single-float 36))
    (remove-if #'zerop floats)))

(deftest float-digits-match-the-definition
  (let ((corpus (%float-corpus)))
    (flet ((check (name differ-p)
             (let ((bad (remove-if-not differ-p corpus)))
               (ok (null bad)
                   (format nil "~A: ~D of ~D agree~@[, first ~S~]" name
                           (- (length corpus) (length bad)) (length corpus) (first bad))))))
      (with-backend (:builtin)
        (check "compact" (lambda (x)
                           (not (equal (%text-digits (encode x))
                                       (%reference-digits x 2 (typep x 'double-float))))))
        (check "python" (lambda (x)
                          (not (equal (%text-digits (encode x :style :python))
                                      (%reference-digits x 1 t)))))
        (check "read back" (lambda (x)
                             (and (typep x 'double-float)
                                  (not (eql x (decode (encode x)))))))))))
