(in-package #:json-protocol/tests)

;;;; \uXXXX surrogate escapes, every backend (#37). Pairs against json.loads
;;;; frozen by tools/gen-python-surrogates.py (tests/python-surrogates.sexp):
;;;; every high surrogate, so every plane 1-16. Lone surrogates: README rule.

(defun %fixture-forms (name)
  "Forms of tests/NAME, read from its UTF-8 octets through encoding-protocol:
ABCL's UTF-8 file streams mangle characters past U+FFFF."
  (let ((octets (with-open-file (in (asdf:system-relative-pathname
                                     "json-protocol" (concatenate 'string "tests/" name))
                                    :element-type '(unsigned-byte 8))
                  (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
                    (read-sequence v in)
                    v))))
    (with-input-from-string (in (encoding-protocol:decode octets))
      (with-standard-io-syntax
          (let ((*read-default-float-format* 'double-float)
                (*package* (find-package '#:json-protocol/tests)))
            (loop for form = (read in nil in)
                  until (eq form in)
                  collect form))))))

(defun %surrogate-cases ()
  "(JSON CODES) forms from tests/python-surrogates.sexp."
  (%fixture-forms "python-surrogates.sexp"))

(defun %codes (string)
  "Code points of STRING; a surrogate pair is one where strings are UTF-16 (ABCL)."
  (encoding-protocol:string-code-points string))

(defun %text (&rest codes)
  "The string of CODES; a code point past U+FFFF is its pair where strings are UTF-16 (ABCL)."
  (apply #'concatenate 'string (mapcar #'encoding-protocol:code-point-string codes)))

(defun %disagreeing (cases decoder)
  "JSON texts of CASES whose DECODER result is not the json.loads code points."
  (loop for (json codes) in cases
        unless (equal codes (%codes (funcall decoder json)))
          collect json))

(deftest-parametrize surrogate-pairs-match-python
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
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
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (let ((text (apply #'%text
                       (loop for plane from 1 to 16
                             collect (* plane #x10000)
                             collect (+ (* plane #x10000) #xFFFF)))))
      (ok (string= text (decode (encode text))) "UTF-8 output")
      (ok (string= text (decode (encode text :style :python))) "ensure_ascii: pairs"))))

;;; Code points past U+FFFF (#43): one character, or on ABCL
;;; (char-code-limit #x10000) the UTF-16 surrogate pair, as encoding-protocol
;;; 0.12.0 holds them. Escaped and raw UTF-8, values and keys, round trip.

(deftest-parametrize astral-code-points
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (let ((clef (%text #x1D11E))
          (grin (%text #x1F600))
          (raw (coerce '(#x22 #x61 #xF0 #x9D #x84 #x9E #xF0 #x9F #x98 #x80 #x62 #x22)
                       '(vector (unsigned-byte 8)))))
      (ok (equal '(#x1D11E) (%codes (decode "\"\\ud834\\udd1e\""))) "escaped U+1D11E")
      (ok (equal '(#x1F600) (%codes (decode "\"\\uD83D\\uDE00\""))) "escaped U+1F600")
      (ok (string= (%text #x61 #x1D11E #x1F600 #x62) (decode-octets raw)) "raw UTF-8")
      (ok (string= (%text #x61 #x1D11E #x1F600 #x62)
                   (decode (encoding-protocol:decode raw)))
          "raw characters")
      (let ((table (decode "{\"\\ud834\\udd1e\":1,\"\\ud83d\\ude00\":2}")))
        (ok (eql 1 (gethash clef table)) "escaped key U+1D11E")
        (ok (eql 2 (gethash grin table)) "escaped key U+1F600"))
      (let ((table (decode-octets (encoding-protocol:encode
                                   (concatenate 'string "{\"" clef "\":[\"" grin "\"]}")))))
        (ok (equalp (vector grin) (gethash clef table)) "raw key and value"))
      (let ((text (%text #x1D11E #x20 #x1F600)))
        (ok (string= text (decode (encode text))) "round trip")
        (ok (string= text (decode-octets (encode-to-octets text))) "octets round trip")
        (ok (string= text (decode (encode text :style :python))) "ensure_ascii round trip")
        (ok (string-equal "\"\\ud834\\udd1e \\ud83d\\ude00\"" (encode text :style :python))
            "ensure_ascii: escaped pairs")
        (let ((octets (encode-to-octets text)))
          (ok (loop for i from 0 below (1- (length octets))
                    never (and (= #xED (aref octets i)) (<= #xA0 (aref octets (1+ i)))))
              "no CESU-8 surrogate bytes"))))))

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
  "(JSON CODES) forms from tests/python-lone-surrogates.sexp. A lone surrogate
is U+FFFD where the Lisp has no such character."
  (loop for form in (%fixture-forms "python-lone-surrogates.sexp")
        collect (list (first form)
                      (mapcar (lambda (code)
                                (if (<= #xD800 code #xDFFF)
                                    (char-code (or (code-char code) (code-char #xFFFD)))
                                    code))
                              (second form)))))

(deftest-parametrize lone-surrogates-match-python
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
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
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  ;; Chrome's CDP reply for 'abc' + String.fromCharCode(0xD83D) (#29, #39).
  (with-backend (backend)
    (let ((reply (decode "{\"id\":5,\"result\":{\"result\":{\"type\":\"string\",\"value\":\"abc\\ud83d\"}}}")))
      (ok (equal (list 97 98 99 (char-code (or (code-char #xD83D) (code-char #xFFFD))))
                 (%codes (gethash "value" (gethash "result" (gethash "result" reply)))))))))

(deftest-parametrize lone-surrogate-encodes-as-escape
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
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

(deftest-parametrize python-surrogates-without-ascii-escaping
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    ;; An astral character (a pair on ABCL) must still use ordinary UTF-8.
    (let ((grin (%text #x1F600)))
      (ok (equalp #(#x22 #xF0 #x9F #x98 #x80 #x22)
                  (encode-to-octets grin :ensure-ascii nil)))
      (when (code-char #xD800)
        (let* ((key (concatenate 'string "é" (string (code-char #xD83D))))
               (value (concatenate 'string (string (code-char #xDC00)) grin))
               (object (list (cons key value)))
               (expected (concatenate 'string "{\"é\\ud83d\": \"\\udc00" grin "\"}"))
               (bytes (encode-to-octets object :ensure-ascii nil)))
          (ok (string= expected (encode object :ensure-ascii nil)))
          (ok (string= expected (encoding-protocol:decode-utf-8-strict bytes)))
          (ok (equal value (gethash key (decode-octets bytes)))))))))

(deftest-parametrize lone-surrogate-object-keys-stay-distinct
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  ;; "a" and "a\ud800" are two members, as in json.loads.
  (with-backend (backend)
    (ok (= 2 (hash-table-count (decode "{\"a\":1,\"a\\ud800\":2}"))))))
