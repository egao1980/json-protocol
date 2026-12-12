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

;;; Lone surrogates (README "Surrogates"): a high surrogate must start a
;;; pair, else JSON-PARSE-ERROR; a lone low surrogate decodes to its code
;;; point. json.loads accepts both.

(deftest-parametrize lone-high-surrogate-signals
    ((backend) :ids ("jzon" "yason") (:jzon) (:yason))
  (with-backend (backend)
    (dolist (json '("\"\\ud800\"" "\"\\udbff\"" "\"\\ud800x\""
                    "\"\\ud800\\u0041\"" "\"\\ud800\\ud800\""))
      (ok (signals (decode json) 'json-parse-error) json))))

(deftest-parametrize lone-low-surrogate-decodes
    ((backend) :ids ("jzon" "yason") (:jzon) (:yason))
  (with-backend (backend)
    (ok (equal '(#xDC00) (%codes (decode "\"\\udc00\""))))
    (ok (equal '(#xDFFF #x41) (%codes (decode "\"\\udfff\\u0041\""))))))
