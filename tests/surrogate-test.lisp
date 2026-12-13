(in-package #:json-protocol/tests)

;;;; \uXXXX surrogate escapes, every backend (#37). Pairs against json.loads
;;;; frozen by tools/gen-python-surrogates.py (tests/python-surrogates.sexp):
;;;; every high surrogate, so every plane 1-16. Lone surrogates: README rule.

(defun %surrogate-cases ()
  "(JSON CODES) forms from tests/python-surrogates.sexp."
  (with-open-file (in (asdf:system-relative-pathname
                       "json-protocol" "tests/python-surrogates.sexp")
                      :external-format :utf-8)
    (with-standard-io-syntax
      (loop for form = (read in nil in)
            until (eq form in)
            collect form))))

(defun %codes (string)
  (map 'list #'char-code string))

(defun %disagreeing (cases decoder)
  "JSON texts of CASES whose DECODER result is not the json.loads code points."
  (loop for (json codes) in cases
        unless (equal codes (%codes (funcall decoder json)))
          collect json))

(deftest-parametrize surrogate-pairs-match-python
    ((backend) :ids ("jzon" "yason") (:jzon) (:yason))
  (with-backend (backend)
    (let ((cases (%surrogate-cases)))
      (ok (= 2066 (length cases)) "fixture: 2048 block ends + 16 plane middles + 2")
      (flet ((check (what decoder)
               (let ((bad (%disagreeing cases decoder)))
                 (ok (null bad)
                     (format nil "~A: ~D of ~D agree with json.loads~@[, first ~S~]"
                             what (- (length cases) (length bad)) (length cases)
                             (first bad))))))
        (check "decode" #'decode)
        (check "decode-octets"
               (lambda (json) (decode-octets (encoding-protocol:encode json))))
        (check "object key"
               (lambda (json)
                 (let ((table (decode (format nil "{~A:1}" json))))
                   (loop for key being the hash-keys of table return key))))))))

(deftest-parametrize surrogate-pairs-round-trip
    ((backend) :ids ("jzon" "yason") (:jzon) (:yason))
  (with-backend (backend)
    (let ((text (map 'string #'code-char
                     (loop for plane from 1 to 16
                           collect (* plane #x10000)
                           collect (+ (* plane #x10000) #xFFFF)))))
      (ok (string= text (decode (encode text))) "UTF-8 output")
      (ok (string= text (decode (encode text :style :python))) "ensure_ascii: pairs"))))

(deftest jzon-event-parser-surrogate-pair
  (json-backend-jzon:use-jzon-backend)
  (let ((parser (serdes-protocol:make-event-parser "[\"\\ud840\\udc00\"]"
                                                   :format :json)))
    (serdes-protocol:parse-next-event parser)
    (multiple-value-bind (event value) (serdes-protocol:parse-next-event parser)
      (ok (eq :value event))
      (ok (equal '(#x20000) (%codes value))))))

;;; Lone surrogates (README "Surrogates", #29): a \u surrogate escape that is
;;; not half of a high + low pair decodes to its own code point, as json.loads
;;; and JSON.parse do (U+FFFD on a Lisp without surrogate characters).
;;; Cases frozen by tools/gen-python-surrogates.py --lone.

(defun %lone-surrogate-cases ()
  "(JSON CODES) forms from tests/python-lone-surrogates.sexp."
  (with-open-file (in (asdf:system-relative-pathname
                       "json-protocol" "tests/python-lone-surrogates.sexp")
                      :external-format :utf-8)
    (with-standard-io-syntax
        (loop for form = (read in nil in)
              until (eq form in)
              collect (list (first form)
                            (mapcar (lambda (code) (char-code (or (code-char code) (code-char #xFFFD))))
                                    (second form)))))))

(deftest-parametrize lone-surrogates-match-python
    ((backend) :ids ("jzon" "yason") (:jzon) (:yason))
  (with-backend (backend)
    (let ((cases (%lone-surrogate-cases)))
      (ok (= 24 (length cases)) "fixture: 12 lone + 12 mixed")
      (flet ((check (what decoder)
               (let ((bad (%disagreeing cases decoder)))
                 (ok (null bad)
                     (format nil "~A ~A: ~D of ~D agree with json.loads~@[, first ~S~]"
                             backend what (- (length cases) (length bad)) (length cases)
                             (first bad))))))
        (check "decode" #'decode)
        (check "decode-octets"
               (lambda (json) (decode-octets (encoding-protocol:encode json))))
        (check "object key"
               (lambda (json)
                 (let ((table (decode (format nil "{~A:1}" json))))
                   (loop for key being the hash-keys of table return key))))
        (when (eq backend :jzon)
          (check "event parser"
                 (lambda (json)
                   (let ((parser (serdes-protocol:make-event-parser
                                  (format nil "[~A]" json) :format :json)))
                     (serdes-protocol:parse-next-event parser)
                     (nth-value 1 (serdes-protocol:parse-next-event parser))))))))))

(deftest-parametrize lone-surrogate-browser-reply
    ((backend) :ids ("jzon" "yason") (:jzon) (:yason))
  ;; Chrome's CDP reply for 'abc' + String.fromCharCode(0xD83D) (#29, #39).
  (with-backend (backend)
    (let ((reply (decode "{\"id\":5,\"result\":{\"result\":{\"type\":\"string\",\"value\":\"abc\\ud83d\"}}}")))
      (ok (equal (list 97 98 99 (char-code (or (code-char #xD83D) (code-char #xFFFD))))
                 (%codes (gethash "value" (gethash "result" (gethash "result" reply)))))))))

(deftest-parametrize lone-surrogate-encodes-as-escape
    ((backend) :ids ("jzon" "yason") (:jzon) (:yason))
  ;; Out as \uXXXX, as JSON.stringify does: the octets stay valid UTF-8.
  ;; Only where the Lisp has surrogate characters.
  (with-backend (backend)
    (when (code-char #xD800)
      (let ((text (map 'string #'code-char '(#x61 #xD83D #x2E #xDC00))))
        (ok (string-equal "\"a\\ud83d.\\udc00\"" (encode text)))
        (ok (string= text (decode (encode text))) "round trip")
        (ok (string= text (decode-octets (encode-to-octets text))) "octets round trip")
        (ok (every (lambda (octet) (< octet #x80)) (encode-to-octets text))
            "no CESU-8 surrogate bytes")
        (ok (string= "\"a\\ud83d.\\udc00\"" (encode text :style :python)) "ensure_ascii")))))

(deftest-parametrize lone-surrogate-object-keys-stay-distinct
    ((backend) :ids ("jzon" "yason") (:jzon) (:yason))
  ;; "a" and "a\ud800" are two members, as in json.loads.
  (with-backend (backend)
    (ok (= 2 (hash-table-count (decode "{\"a\":1,\"a\\ud800\":2}"))))))
