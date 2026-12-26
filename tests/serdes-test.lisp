(in-package #:json-protocol/tests)

(defun %ensure-jzon ()
  (json-backend-jzon:use-jzon-backend))

(deftest serdes-json-roundtrip
  (%ensure-jzon)
  (let* ((ht (make-hash-table :test #'equal)))
    (setf (gethash "n" ht) 1
          (gethash "z" ht) :null)
    (let ((decoded (serdes-protocol:decode
                    (serdes-protocol:encode ht :format :json)
                    :format :json)))
      (ok (hash-table-p decoded))
      (ok (= 1 (gethash "n" decoded)))
      (ok (eq :null (gethash "z" decoded))))))

(deftest jsonl-roundtrip
  (%ensure-jzon)
  (let ((raw (with-output-to-string (o)
               (let ((out (serdes-protocol:make-output-stream o :format :json)))
                 (serdes-protocol:stream-encode-value out 1)
                 (let ((ht (make-hash-table :test #'equal)))
                   (setf (gethash "k" ht) "v")
                   (serdes-protocol:stream-encode-value out ht)))))
        (acc '()))
    (serdes-protocol:map-jsonl (lambda (v) (push v acc)) raw :format :json)
    (ok (= 2 (length acc)))
    (ok (hash-table-p (first acc)))
    (ok (string= "v" (gethash "k" (first acc))))
    (ok (= 1 (second acc)))))

(deftest json-stream-beside-transfer-encodings
  ;; serdes-protocol/encoding writes raw Base64; JSON values keep their own
  ;; framing. Moved from encoding-protocol/tests (0.24.0).
  (%ensure-jzon)
  (ok (serdes-protocol:find-backend :base64))
  (let* ((text (format nil "1~%2~%"))
         (in (serdes-protocol:make-input-stream (make-string-input-stream text)
                                                :format :json)))
    (ok (string= text (with-output-to-string (raw)
                        (let ((out (serdes-protocol:make-output-stream raw :format :json)))
                          (serdes-protocol:stream-encode-value out 1)
                          (serdes-protocol:stream-encode-value out 2)))))
    (ok (eql 1 (serdes-protocol:stream-decode-value in)))
    (ok (eql 2 (serdes-protocol:stream-decode-value in)))
    (ok (eq :eof (serdes-protocol:stream-decode-value in)))))

(deftest event-parser-array
  (%ensure-jzon)
  (let ((events '())
        (parser (serdes-protocol:make-event-parser "[1,null,true]" :format :json)))
    (loop
      (multiple-value-bind (ev val) (serdes-protocol:parse-next-event parser)
        (unless ev (return))
        (push (list ev val) events)))
    (setf events (nreverse events))
    (ok (eq :begin-array (first (first events))))
    (ok (eq :value (first (second events))))
    (ok (= 1 (second (second events))))
    (ok (eq :value (first (third events))))
    (ok (eq :null (second (third events))))
    (ok (eq :end-array (first (car (last events)))))))

(deftest-parametrize event-parser-element-duplicate-keys
    ((policy expected) :ids ("first" "last" "backend" "error")
     (:first 1) (:last 2) (:backend 2) (:error :error))
  ;; json-protocol#104: PARSE-NEXT-ELEMENT follows *JSON-DUPLICATE-KEYS* as DECODE does.
  (%ensure-jzon)
  (let ((*json-duplicate-keys* policy))
    (flet ((element (text)
             (serdes-protocol:with-event-parser (p text :format :json)
               (gethash "a" (serdes-protocol:parse-next-element p)))))
      (if (eq expected :error)
          (progn
            (ok (signals (element "{\"a\":1,\"a\":2}") 'json-duplicate-name-error))
            (ok (signals (element "[{\"a\":1,\"a\":2}]") 'json-duplicate-name-error)
                "nested object"))
          (progn
            (ok (eql expected (element "{\"a\":1,\"a\":2}")))
            (ok (eql expected (gethash "a" (decode "{\"a\":1,\"a\":2}")))
                "same as decode"))))))

(deftest event-parser-octets-always-utf-8
  (%ensure-jzon)
  (let ((wire (make-array 4 :element-type '(unsigned-byte 8)
                            :initial-contents '(34 195 169 34)))
        (encoding-protocol:*encoding* :latin-1))
    (serdes-protocol:with-event-parser (parser wire :format :json)
      (multiple-value-bind (event value) (serdes-protocol:parse-next-event parser)
        (ok (eq :value event))
        (ok (string= "é" value))))))

(deftest event-parser-big-string
  ;; jzon's make-parser default caps strings at 1 MiB (#25).
  (%ensure-jzon)
  (let* ((big (make-string (* 2 1024 1024) :initial-element #\y))
         (parser (serdes-protocol:make-event-parser
                  (concatenate 'string "[\"" big "\"]") :format :json)))
    (ok (eq :begin-array (serdes-protocol:parse-next-event parser)))
    (multiple-value-bind (ev val) (serdes-protocol:parse-next-event parser)
      (ok (eq :value ev))
      (ok (string= big val)))))

;;; #34: event reads honour the parser's depth limit, across both APIs.

(defun %events (parser)
  "Drain PARSER with PARSE-NEXT-EVENT; return the event count."
  (loop for n from 0
        until (null (serdes-protocol:parse-next-event parser))
        finally (return n)))

(defun %depth-limit-p (thunk limit)
  "THUNK signals JSON-PARSE-LIMIT-ERROR for :max-depth LIMIT."
  (handler-case (progn (funcall thunk) nil)
    (json-parse-limit-error (e)
      (and (eq :max-depth (json-limit-error-limit e))
           (eql limit (json-limit-error-value e))))))

(deftest event-parser-depth-events-only
  (%ensure-jzon)
  (ok (= 5 (%events (serdes-protocol:make-event-parser
                     "[[1]]" :format :json :max-depth 2))))
  (ok (%depth-limit-p
       (lambda () (%events (serdes-protocol:make-event-parser
                            "[[[1]]]" :format :json :max-depth 2)))
       2))
  (ok (%depth-limit-p
       (lambda () (%events (serdes-protocol:make-event-parser
                            "[{\"a\":{}}]" :format :json :max-depth 2)))
       2))
  ;; The special is the default limit, as for DECODE.
  (ok (%depth-limit-p
       (lambda () (let ((*json-max-depth* 1))
                    (%events (serdes-protocol:make-event-parser "[[]]" :format :json))))
       1)))

(deftest event-parser-depth-across-apis
  (%ensure-jzon)
  ;; One level open by events: an element may only nest LIMIT - 1 deeper.
  (ok (%depth-limit-p
       (lambda ()
         (let ((p (serdes-protocol:make-event-parser
                   "[[[1]]]" :format :json :max-depth 2)))
           (serdes-protocol:parse-next-event p)
           (serdes-protocol:parse-next-element p)))
       2))
  (let ((p (serdes-protocol:make-event-parser "[[1],[2]]" :format :json :max-depth 2)))
    (ok (eq :begin-array (serdes-protocol:parse-next-event p)))
    (ok (equalp #(1) (serdes-protocol:parse-next-element p)))
    (ok (equalp #(2) (serdes-protocol:parse-next-element p))))
  ;; At the limit a scalar element is fine, a container is not.
  (let ((p (serdes-protocol:make-event-parser "[[1]]" :format :json :max-depth 2)))
    (serdes-protocol:parse-next-event p)
    (serdes-protocol:parse-next-event p)
    (ok (eql 1 (serdes-protocol:parse-next-element p))))
  (ok (%depth-limit-p
       (lambda ()
         (let ((p (serdes-protocol:make-event-parser
                   "[[{}]]" :format :json :max-depth 2)))
           (serdes-protocol:parse-next-event p)
           (serdes-protocol:parse-next-event p)
           (serdes-protocol:parse-next-element p)))
       2))
  ;; An element read that ends the open array closes one level.
  (let ((p (serdes-protocol:make-event-parser
            "[[[1]],[[2]]]" :format :json :max-depth 3)))
    (serdes-protocol:parse-next-event p)
    (serdes-protocol:parse-next-event p)
    (ok (equalp #(1) (serdes-protocol:parse-next-element p)))
    (ok (eq :eof (serdes-protocol:parse-next-element p)))
    (ok (equalp #(#(2)) (serdes-protocol:parse-next-element p))))
  ;; Elements, then events, inside one container.
  (ok (%depth-limit-p
       (lambda ()
         (let ((p (serdes-protocol:make-event-parser
                   "[[1],[[2]]]" :format :json :max-depth 2)))
           (serdes-protocol:parse-next-event p)
           (serdes-protocol:parse-next-element p)
           (%events p)))
       2)))

;;; serdes-protocol#17: the parser closes the file it opened.

(defun %closed-p (parser)
  "PARSER reads no more: closing it closed what it read from (#54)."
  (handler-case (progn (serdes-protocol:parse-next-event parser) nil)
    (json-parse-error () t)))

(defmacro with-json-file ((path content) &body body)
  `(uiop:with-temporary-file (:pathname ,path :type "json"
                              :stream out :direction :output)
     (write-string ,content out)
     :close-stream
     ,@body))

(deftest event-parser-closes-owned-file
  (%ensure-jzon)
  (with-json-file (path "[1,2]")
    (let ((seen nil))
      (serdes-protocol:with-event-parser (p path :format :json)
        (setf seen p)
        (ok (eq :begin-array (serdes-protocol:parse-next-event p))))
      (ok (%closed-p seen)))
    (let ((p (serdes-protocol:make-event-parser path :format :json)))
      (ok (= 4 (%events p)))
      (serdes-protocol:close-event-parser p)
      (ok (%closed-p p))
      (ok (null (serdes-protocol:close-event-parser p))))))

(deftest map-events-json-caller-stream-stays-open
  (%ensure-jzon)
  (with-input-from-string (in "[1,2]")
    (serdes-protocol:map-events (lambda (e v) (declare (ignore e v))) in :format :json)
    (ok (open-stream-p in)))
  (with-input-from-string (in "[1,2]")
    (block early
      (serdes-protocol:map-events (lambda (e v) (declare (ignore e v)) (return-from early))
                                  in :format :json))
    (ok (open-stream-p in))))

(deftest event-parser-keeps-its-backend
  ;; #70: a parser made from a backend instance reports that instance, not
  ;; the one registered for :json.
  (%ensure-jzon)
  (let* ((backend (make-json-serdes-backend))
         (p (serdes-protocol:backend-make-event-parser backend "[1]")))
    (ok (eq backend (serdes-protocol:event-parser-backend p)))
    (ok (not (eq (serdes-protocol:find-backend :json) backend)))
    (ok (eq :begin-array (serdes-protocol:parse-next-event p)))
    (ok (equal '(:value 1) (multiple-value-list (serdes-protocol:parse-next-event p))))
    (serdes-protocol:close-event-parser p)))
