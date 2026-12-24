(in-package #:json-protocol/tests)

;;;; Backend conformance: encoding is deterministic and every backend must
;;;; produce the same bytes (see ENCODE). Alists keep their order (first
;;;; duplicate wins, nested alists too); hash-tables encode in STRING< key
;;;; order, never MAPHASH order. Plists are not objects in json-protocol (a
;;;; plist is a list, so it encodes as an array) and are not covered here.

(deffixture jzon-backend ()
  "*JSON-BACKEND* is jzon for the test, as it was afterwards."
  (let ((old *json-backend*))
    (yield (json-backend-jzon:use-jzon-backend))
    (setf *json-backend* old)))

(deffixture yason-backend ()
  "*JSON-BACKEND* is yason for the test, as it was afterwards."
  (let ((old *json-backend*))
    (yield (json-backend-yason:use-yason-backend))
    (setf *json-backend* old)))

(deffixture builtin-backend ()
  "*JSON-BACKEND* is the built-in backend for the test, as it was afterwards."
  (let ((old *json-backend*))
    (yield (use-builtin-backend))
    (setf *json-backend* old)))

(defmacro with-backend ((name) &body body)
  "Run BODY with the backend NAME (:jzon, :yason or :builtin) selected."
  `(call-with-fixtures (list (ecase ,name
                               (:jzon 'jzon-backend)
                               (:yason 'yason-backend)
                               (:builtin 'builtin-backend)))
                       (lambda () ,@body)))

(deftest-parametrize json-octets-always-utf-8
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    ;; Compare against fixed wire bytes so a matching pair of wrong codecs
    ;; cannot hide the error in a round trip (#47).
    (let ((wire (make-array 4 :element-type '(unsigned-byte 8)
                              :initial-contents '(34 195 169 34)))
          (encoding-protocol:*encoding* :latin-1))
      (ok (equalp wire (encode-to-octets "é" :ensure-ascii nil)))
      (ok (string= "é" (decode-octets wire)))
      (ok (string= "é" (decode wire))))
    (let ((encoding-protocol:*encoding* :base64))
      (ok (equalp #(34 97 98 99 34) (encode-to-octets "abc"))))))

(defun %long-alist (n)
  "N members k<i> in descending order, with K0 first moved to the middle:
far from any sorted or insertion-hash order."
  (let ((keys (loop for i from (1- n) downto 0 collect i)))
    (setf keys (append (subseq keys (floor n 2)) (subseq keys 0 (floor n 2))))
    (mapcar (lambda (i) (cons (format nil "k~D" i) i)) keys)))

(defun %expected-object (alist)
  (format nil "{~{~A~^,~}}"
          (mapcar (lambda (c) (format nil "\"~A\":~D" (car c) (cdr c))) alist)))

(deftest-parametrize alist-order-flat
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (ok (string= "{\"z\":1,\"a\":2,\"m\":3}"
                 (encode '(("z" . 1) ("a" . 2) ("m" . 3)))))
    (ok (string= "{\"zeta\":1,\"alpha\":2,\"mid-key\":3}"
                 (encode '((:zeta . 1) (:alpha . 2) (:mid-key . 3)))))
    (ok (string= "{\"z\":1,\"a\":2}"
                 (with-output-to-string (s)
                   (encode '(("z" . 1) ("a" . 2)) :stream s))))))

(deftest-parametrize alist-order-nested
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (ok (string= (concatenate 'string
                              "{\"outer\":{\"z\":1,\"a\":null},"
                              "\"list\":[{\"q\":true,\"b\":false}],"
                              "\"arr\":[1,2],"
                              "\"deep\":{\"y\":{\"x\":{\"w\":\"v\"}}}}")
                 (encode `(("outer" . (("z" . 1) ("a" . :null)))
                           ("list" . #((("q" . t) ("b" . nil))))
                           ("arr" 1 2)
                           ("deep" . (("y" . (("x" . (("w" . "v")))))))))))
    (ok (string= "[{\"b\":1},{\"a\":2}]"
                 (encode '((("b" . 1)) (("a" . 2))))))))

(deftest-parametrize alist-duplicate-keys
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (ok (string= "{\"k\":1,\"j\":2}"
                 (encode '(("k" . 1) ("j" . 2) ("k" . 3)))))
    ;; :a and "a" name the same member.
    (ok (string= "{\"a\":1}" (encode '(("a" . 1) (:a . 2)))))))

(deftest-parametrize alist-order-long
    ((backend n) :ids ("jzon-60" "yason-60" "builtin-60" "jzon-500" "yason-500" "builtin-500")
     (:jzon 60) (:yason 60) (:builtin 60) (:jzon 500) (:yason 500) (:builtin 500))
  (with-backend (backend)
    (let* ((alist (%long-alist n))
           (json (encode alist)))
      (ok (string= (%expected-object alist) json))
      (let ((back (decode json)))
        (ok (= n (hash-table-count back)))
        (ok (every (lambda (c) (eql (cdr c) (gethash (car c) back))) alist))))))

(deftest-parametrize hash-table-still-encodes
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (let ((ht (make-hash-table :test #'equal)))
      (setf (gethash "only" ht) '(("z" . 1) ("a" . 2)))
      (ok (string= "{\"only\":{\"z\":1,\"a\":2}}" (encode ht))))
    (ok (string= "{}" (encode (make-hash-table :test #'equal))))
    (ok (string= "[]" (encode #())))))

(defun %maphash-keys (table)
  (let ((keys '()))
    (maphash (lambda (k v) (declare (ignore v)) (push k keys)) table)
    (nreverse keys)))

(defun %table-inserted (keys)
  (let ((table (make-hash-table :test #'equal)))
    (dolist (key keys table)
      (setf (gethash key table) (parse-integer key :start 1)))))

(defun %unsorted-table (n)
  "Hash-table of N keys k<i> whose MAPHASH order is not STRING< order.
Tries reverse-sorted insertion, then sorted, then a rotation, since the
implementation decides iteration order."
  (let* ((sorted (sort (loop for i below n collect (format nil "k~D" i))
                       #'string<))
         (half (floor n 2)))
    (dolist (keys (list (reverse sorted)
                        sorted
                        (append (subseq sorted half) (subseq sorted 0 half)))
                  (%table-inserted (reverse sorted)))
      (let ((table (%table-inserted keys)))
        (unless (equal sorted (%maphash-keys table))
          (return table))))))

(deftest-parametrize hash-table-sorted-keys
    ((backend n) :ids ("jzon-3" "yason-3" "builtin-3" "jzon-60" "yason-60" "builtin-60"
                       "jzon-500" "yason-500" "builtin-500")
     (:jzon 3) (:yason 3) (:builtin 3) (:jzon 60) (:yason 60) (:builtin 60)
     (:jzon 500) (:yason 500) (:builtin 500))
  (with-backend (backend)
    (let* ((table (%unsorted-table n))
           ;; Expected order comes from the key names, never from MAPHASH.
           (sorted (sort (loop for i below n collect (format nil "k~D" i))
                         #'string<)))
      ;; Precondition, large tables only: iteration is not already sorted.
      ;; Small tables can iterate sorted for every insertion order (ABCL
      ;; seeds string hashes per process), so n=3 checks the output alone.
      (when (>= n 60)
        (ok (not (equal sorted (%maphash-keys table)))))
      (ok (string= (%expected-object
                    (mapcar (lambda (k) (cons k (parse-integer k :start 1))) sorted))
                   (encode table))))))

(deftest-parametrize hash-table-sorted-mixed
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (let ((table (make-hash-table :test #'equal))
          (inner (make-hash-table :test #'equal)))
      (setf (gethash "b" inner) 2 (gethash "a" inner) 1)
      (setf (gethash :zeta table) inner
            (gethash "Mid" table) '(("y" . 1) ("x" . 2))
            (gethash "alpha" table) #(3))
      ;; "Mid" < "alpha" < "zeta" by STRING< (uppercase sorts first);
      ;; the alist value keeps its own order.
      (ok (string= "{\"Mid\":{\"y\":1,\"x\":2},\"alpha\":[3],\"zeta\":{\"a\":1,\"b\":2}}"
                   (encode table)))
      ;; Same bytes on a second encode, and inside an alist.
      (ok (string= (encode table) (encode table)))
      (ok (string= "{\"h\":{\"a\":1,\"b\":2}}" (encode `(("h" . ,inner))))))
    (let ((clash (make-hash-table :test #'equal)))
      (setf (gethash "a" clash) 1 (gethash :a clash) 2)
      (ok (signals (encode clash) 'json-encode-error)))))

(deftest-parametrize hash-table-keys-by-code-point
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  ;; #71: U+FFFD sorts before U+1F600 on every Lisp, UTF-16 strings (ABCL)
  ;; included, where the surrogate pair would sort first by code unit.
  (with-backend (backend)
    (let ((table (make-hash-table :test #'equal))
          (replacement (string (code-char #xFFFD)))
          (emoji (encoding-protocol:code-point-string #x1F600)))
      (setf (gethash emoji table) 2
            (gethash replacement table) 1)
      (ok (string= (encode `((,replacement . 1) (,emoji . 2))) (encode table)))
      (ok (code-point< replacement emoji))
      (ok (not (code-point< emoji replacement))))))

(deftest-parametrize non-bmp-text-is-raw-utf-8
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  ;; Same bytes on every backend: a character past U+FFFF is written as is,
  ;; as JSON.stringify does, in keys and values, at top level and nested (#79).
  (with-backend (backend)
    (let* ((grin (encoding-protocol:code-point-string #x1F600))
           (text (concatenate 'string "a" grin "é")))
      (ok (string= (concatenate 'string "\"" text "\"") (encode text)))
      (ok (string= (concatenate 'string "{\"" text "\":[\"" grin "\"]}")
                   (encode (list (cons text (vector grin))))))
      (let ((table (make-hash-table :test #'equal)))
        (setf (gethash grin table) grin)
        (ok (string= (concatenate 'string "{\"" grin "\":\"" grin "\"}")
                     (encode table))))
      (ok (equalp (encoding-protocol:encode-to-octets (concatenate 'string "\"" text "\"") :encoding :utf-8)
                  (encode-to-octets text))))))

(deftest backends-agree-on-string-escapes
  ;; Controls, DEL, surrogates (where the Lisp has them), the BMP edge and
  ;; planes 1 and 16: jzon, yason and the built-in backend write the same
  ;; text (#79, #98).
  (flet ((enc (backend s)
           (with-backend (backend) (encode (list (cons s (vector s)))))))
    (let ((bad '()))
      (dolist (range '((0 #x80) (#xD7F0 #xE010) (#xFFF0 #x10010) (#x10FFF0 #x110000)))
        (loop for code from (first range) below (second range)
              for c = (code-char code)
              for s = (and c (format nil "a~cb" c))
              when (and s (let ((jzon (enc :jzon s)))
                            (or (string/= jzon (enc :yason s))
                                (string/= jzon (enc :builtin s)))))
                do (push code bad)))
      (ok (null bad) (format nil "differ at ~{~x~^ ~}" (reverse bad))))))

(defstruct %point x)

(deftest json-kind-mapping
  ;; #68: one mapping, read in this order.
  (loop for (value kind) in `((:null :null) (t :true) (nil :false) ("s" :string)
                              (#() :array) (,(make-hash-table) :object) (1 :number)
                              (1.5d0 :number) (1/2 :number) (("a" . 1) nil)
                              ((("a" . 1)) :object) (((:a . 1) ("b")) :object)
                              ((1 2) :array) (((1 . 2)) :array) ((1 . 2) nil)
                              (("a" . (1 . 2)) nil) (:foo nil) (bar nil) (#\a nil)
                              (#c(1 2) nil) (,(make-%point) nil) (#2a((1)) nil))
        do (ok (eq kind (json-kind value)) (format nil "~s is ~s" value kind)))
  (ok (equal '(("b" . 1) ("a" . 2)) (json-members '((:b . 1) ("a" . 2) ("b" . 3)))))
  (ok (equal '(("a" . 2) ("b" . 1)) (json-members '((:b . 1) ("a" . 2)) :sort-keys t)))
  (let ((table (make-hash-table)))
    (setf (gethash 10 table) :x (gethash 9 table) :y)
    (ok (equal '(("10" . :x) ("9" . :y)) (json-members table))))
  (ok (signals (json-member-name 1.5) 'json-encode-error))
  (ok (equal '("b" "a")
             (let ((names '()))
               (do-json-members (name v '((:b . 1) (:a . 2)))
                 (declare (ignore v))
                 (push name names))
               (nreverse names)))))

(deftest writers-agree-on-the-mapping
  ;; #68: jzon, yason, the built-in backend and Python style write the
  ;; mapping the same way. Values outside it: mapping-test.lisp (#83).
  (flet ((outcome (thunk)
           (handler-case (funcall thunk)
             (json-encode-error () :encode-error))))
    (let ((table (make-hash-table)))
      (setf (gethash 1 table) "one")
      (dolist (value (list 1/2 table '(("a" . (1 2))) '((:b . 1) ("b" . 2)) '((1 2) #() (("x")))
                           '(("k" . :null) ("t" . t) ("f"))))
        (let ((jzon (outcome (lambda () (with-backend (:jzon) (encode value)))))
              (yason (outcome (lambda () (with-backend (:yason) (encode value)))))
              (builtin (outcome (lambda () (with-backend (:builtin) (encode value)))))
              (python (outcome (lambda ()
                                 (remove #\Space (encode value :style :python))))))
          (ok (and (equal jzon yason) (equal jzon builtin) (equal jzon python))
              (format nil "~s: ~s ~s ~s ~s" value jzon yason builtin python)))))))

;;;; Decode limits (#25). No limit by default: JSON-RPC peers (ACP, MCP)
;;;; carry whole files and tool results. jzon's own defaults (1 MiB strings,
;;;; depth 128) must not leak through. A caller-set limit signals
;;;; JSON-PARSE-LIMIT-ERROR, which is also a JSON-PARSE-ERROR.

(defun %big-string (n)
  "N characters, with a non-ASCII one and an escape so the parser does work."
  (let ((s (make-string n :initial-element #\x)))
    (setf (char s 0) (code-char #x3bb)
          (char s (floor n 2)) #\"
          (char s (1- n)) #\\)
    s))

(defun %nested (depth)
  (concatenate 'string
               (make-string depth :initial-element #\[)
               (make-string depth :initial-element #\])))

(defun %depth-of (v)
  (if (and (vectorp v) (not (stringp v)))
      (1+ (if (plusp (length v)) (%depth-of (aref v 0)) 0))
      0))

(deftest-parametrize decode-string-over-3-mib
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (let* ((n (+ (* 3 1024 1024) 17))
           (big (%big-string n))
           (json (encode `(("text" . ,big) (,big . 1))))
           (value (decode json)))
      (ok (= n (length (gethash "text" value))))
      (ok (string= big (gethash "text" value)))
      (ok (eql 1 (gethash big value)))
      (ok (string= big (decode (encode big))))
      (ok (string= big (decode-octets (encode-to-octets big)))))))

(deftest-parametrize decode-deep-nesting
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    ;; Past jzon's default max-depth (128).
    (ok (= 200 (%depth-of (decode (%nested 200)))))))

(deftest-parametrize duplicate-key-policies
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (let ((text "{\"a\":false,\"a\":null,\"a\":3}"))
      (ok (null (gethash "a" (decode text :duplicate-keys :first) :missing)))
      (ok (= 3 (gethash "a" (decode text :duplicate-keys :last))))
      (ok (signals (decode text :duplicate-keys :error) 'json-parse-error))
      (ok (signals (decode text :duplicate-keys :unknown) 'type-error))
      (ok (= 3 (gethash "a" (backend-decode *json-backend* text :duplicate-keys :last))))
      (ok (signals (backend-decode *json-backend* text :duplicate-keys :error)
                   'json-parse-error)))
    (let ((text "{\"a\":null,\"a\":[1]}"))
      (ok (null-p (gethash "a" (decode text :duplicate-keys :first))))
      (ok (equalp #(1) (gethash "a" (decode text :duplicate-keys :last)))))))

(deftest-parametrize typed-conditions-and-restarts
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  ;; #67: handlers read slots, not text; restarts recover.
  (with-backend (backend)
    (let ((e (handler-case (decode "{\"a\":1,\"b\":2,\"a\":3}" :duplicate-keys :error)
               (json-duplicate-name-error (e) e))))
      (ok (typep e 'json-parse-error))
      (ok (equal "a" (json-duplicate-name-error-name e)))
      (ok (search "Duplicate JSON name a" (json-error-message e))))
    (flet ((decode-with (restart &rest args)
             (handler-bind ((json-duplicate-name-error
                              (lambda (c)
                                (declare (ignore c))
                                (apply #'invoke-restart restart args))))
               (gethash "a" (decode "{\"a\":1,\"a\":3}" :duplicate-keys :error)))))
      (ok (eql 1 (decode-with 'continue)))
      (ok (eql 9 (decode-with 'use-value 9))))
    (let ((table (make-hash-table :test #'equal)))
      (setf (gethash :a table) 1 (gethash "a" table) 2)
      (let ((e (handler-case (encode table) (json-key-error (e) e))))
        (ok (equal "a" (json-error-datum e)))
        (ok (json-key-error-collision-p e))))
    (let ((table (make-hash-table)))
      (setf (gethash 1.5 table) 1)
      (ok (eql 1.5 (json-error-datum (handler-case (encode table) (json-key-error (e) e))))))))

(deftest-parametrize one-decode-path-every-policy
    ((policy) :ids ("first" "last" "error" "backend") (:first) (:last) (:error) (:backend))
  ;; #66: every policy decodes through one path; without repeated names they
  ;; all agree, and every backend agrees with jzon (#98: built-in too).
  (dolist (text '("{\"a\":[1,2.5,\"x\",null,true,false,{}],\"b\":{\"c\":{\"d\":[]}}}"
                  "[{\"k\":\"\\u00e9\\ud83d\\ude00\"},[[[]]],-0.5e-3,12345678901234567890]"
                  "\"s\"" "null" "{}" "[]"))
    (let ((jzon (with-backend (:jzon) (decode text :duplicate-keys policy)))
          (yason (with-backend (:yason) (decode text :duplicate-keys policy)))
          (builtin (with-backend (:builtin) (decode text :duplicate-keys policy)))
          (reference (with-backend (:jzon) (decode text :duplicate-keys :last))))
      (ok (equalp jzon yason) (format nil "~a: jzon = yason" text))
      (ok (equalp jzon builtin) (format nil "~a: jzon = builtin" text))
      (ok (equalp reference jzon) (format nil "~a: same as :last" text))))
  (let ((text "{\"a\":1,\"b\":{\"a\":2,\"a\":3},\"a\":4}"))
    (flet ((run (backend)
             (with-backend (backend)
               (handler-case (let ((v (decode text :duplicate-keys policy)))
                               (list (gethash "a" v) (gethash "a" (gethash "b" v))))
                 (json-duplicate-name-error () :error)))))
      ;; The built-in backend's own policy (:BACKEND) is :LAST, as jzon,
      ;; JSON.parse and json.loads.
      (dolist (backend '(:jzon :builtin))
        (ok (equal (ecase policy
                     (:first '(1 2)) ((:last) '(4 3)) (:error :error) (:backend '(4 3)))
                   (run backend))
            (format nil "~a ~a" backend policy)))
      (ok (equal (ecase policy
                   (:first '(1 2)) ((:last) '(4 3)) ((:error :backend) :error))
                 (run :yason))))))

(deftest-parametrize unsupported-value-restart
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  ;; #67, #83: USE-VALUE replaces a value with no mapping on every backend
  ;; and in Python style.
  (flet ((replacing (thunk)
           (handler-bind ((json-unsupported-value-error
                            (lambda (c)
                              (invoke-restart 'use-value
                                              (format nil "~(~a~)" (json-error-datum c))))))
             (funcall thunk))))
    (ok (string= "[1,\"#c(1 2)\",{\"k\":\"#c(0 1)\"}]"
                 (with-backend (backend)
                   (replacing (lambda () (encode (list 1 #c(1 2) '(("k" . #c(0 1))))))))))
    (ok (string= "\"#c(1 2)\"" (with-backend (backend) (replacing (lambda () (encode #c(1 2)))))))
    (ok (string= "[1, \"#c(1 2)\"]" (replacing (lambda () (encode (list 1 #c(1 2)) :style :python)))))
    (ok (equal #c(1 2) (json-error-datum (handler-case (encode #c(1 2) :style :python)
                                           (json-unsupported-value-error (e) e)))))))

(deftest-parametrize duplicate-names-are-local-and-decoded
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (let ((text "[{\"name\":1,\"n\\u0061me\":2}]"))
      (handler-case (progn (decode text :duplicate-keys :error) (ok nil))
        (json-parse-error (e)
          (ok (search "name" (json-error-message e)))))
      (with-input-from-string (in text)
        (ok (= 1 (gethash "name" (aref (decode in :duplicate-keys :first) 0)))))
      (let ((bytes (encoding-protocol:encode text :encoding :utf-8)))
        (ok (signals (decode-octets bytes :duplicate-keys :error) 'json-parse-error))
        (ok (= 2 (gethash "name" (aref (decode bytes :duplicate-keys :last) 0))))))
    (let ((text "[{\"x\":1,\"X\":2},{\"x\":{\"x\":3}},{}]"))
      (dolist (policy '(:last :first :error))
        (let ((value (decode text :duplicate-keys policy)))
          (ok (= 2 (hash-table-count (aref value 0))))
          (ok (= 3 (gethash "x" (gethash "x" (aref value 1)))))
          (ok (hash-table-p (aref value 2))))))
    (ok (signals (decode "{\"x\":0,\"x\":[" :duplicate-keys :first)
                 'json-parse-error))
    (ok (signals (decode "{\"x\":0,\"x\":[1]}" :max-depth 1 :duplicate-keys :first)
                 'json-parse-limit-error))))

(deftest-parametrize duplicate-key-defaults
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (let ((text "{\"id\":1,\"id\":2}"))
      (ecase backend
        ((:jzon :builtin) (ok (= 2 (gethash "id" (decode text)))))
        (:yason (ok (signals (decode text) 'json-parse-error))))
      (let ((json-protocol:*json-duplicate-keys* :first))
        (ok (= 1 (gethash "id" (decode text))))
        (ok (= 1 (gethash "id" (backend-decode *json-backend* text))))
        (ok (= 2 (gethash "id" (decode text :duplicate-keys :last)))))
      (let ((json-protocol:*json-duplicate-keys* :error))
        (ok (signals (decode-octets (encoding-protocol:encode text :encoding :utf-8))
                     'json-parse-error))))))

(deftest-parametrize decode-caller-limits
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (let ((json (encode (%big-string 100))))
      (ok (string= (%big-string 100) (decode json :max-string-length 100)))
      (ok (signals (decode json :max-string-length 99) 'json-parse-limit-error))
      (ok (signals (decode json :max-string-length 99) 'json-parse-error))
      (ok (signals (decode json :max-string-length 99) 'json-limit-error))
      (handler-case (decode json :max-string-length 99)
        (json-parse-limit-error (e)
          (ok (eq :max-string-length (json-limit-error-limit e)))
          (ok (eql 99 (json-limit-error-value e)))))
      ;; Member names count too.
      (ok (signals (decode "{\"abcdef\":1}" :max-string-length 3)
                   'json-parse-limit-error))
      (ok (signals (decode "\"ab\"" :max-string-length 0)
                   'json-parse-limit-error))
      (let ((*json-max-string-length* 99))
        (ok (signals (decode json) 'json-parse-limit-error))
        (ok (signals (decode-octets (encode-to-octets (%big-string 100)))
                     'json-parse-limit-error))))
    (ok (= 5 (%depth-of (decode (%nested 5) :max-depth 5))))
    (ok (signals (decode (%nested 6) :max-depth 5) 'json-parse-limit-error))
    (handler-case (decode (%nested 6) :max-depth 5)
      (json-parse-limit-error (e)
        (ok (eq :max-depth (json-limit-error-limit e)))))
    (let ((*json-max-depth* 2))
      (ok (signals (decode "{\"a\":[[1]]}") 'json-parse-limit-error))
      (ok (hash-table-p (decode "{\"a\":[1]}"))))
    ;; Ordinary syntax errors stay plain parse errors.
    (handler-case (progn (decode "[1,") (ok nil))
      (json-parse-error (e) (ok (not (typep e 'json-limit-error)))))))
