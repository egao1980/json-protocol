(in-package #:json-protocol/tests)

(deftest yason-roundtrip-basics
  (json-backend-yason:use-yason-backend)
  (ok (string= "null" (encode :null)))
  (ok (string= "false" (encode nil)))
  (ok (string= "true" (encode t)))
  (ok (eq :null (decode "null")))
  (ok (eq nil (decode "false")))
  (let ((ht (decode "{\"a\":1,\"b\":null,\"c\":[9]}")))
    (ok (= 1 (gethash "a" ht)))
    (ok (eq :null (gethash "b" ht)))
    (ok (equalp #(9) (gethash "c" ht))))
  ;; restore default for later suites
  (json-backend-jzon:use-jzon-backend))

;;; #35: one document; trailing JSON whitespace only.

(deftest decode-rejects-trailing-content
  (dolist (backend (list (json-backend-yason:make-yason-backend)
                         (json-backend-jzon:make-jzon-backend)))
    (let ((*json-backend* backend)
          (name (class-name (class-of backend))))
      (ok (eql 1 (decode (format nil "1 ~C~C~C " #\Tab #\Newline #\Return)))
          (format nil "~A: trailing whitespace" name))
      (ok (equalp #(1) (decode "[1]  ")) (format nil "~A: array + space" name))
      (dolist (input '("1 2" "1x" "truex" "{} []" "[1] x" "\"a\"\"b\"" "null,"))
        (ok (signals (decode input) 'json-parse-error)
            (format nil "~A: ~S" name input)))
      (ok (signals (decode (format nil "1 ~C" (code-char #xA0))) 'json-parse-error)
          (format nil "~A: non-JSON whitespace" name))
      (ok (signals (decode (make-string-input-stream "true false")) 'json-parse-error)
          (format nil "~A: stream source" name)))))
