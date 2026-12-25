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

(deftest invalid-numbers-are-parse-errors
  ;; #95: yason 0.8.3.2 decoded these to symbols or other numbers.
  (dolist (backend (list (json-backend-yason:make-yason-backend)
                         (json-backend-jzon:make-jzon-backend)))
    (let ((*json-backend* backend)
          (name (class-name (class-of backend))))
      (dolist (input '("-" "[1e]" "[1.]" "[-]" "01" "[-01]" "1.e5" "[1e+]" "[--1]" "[1.2.3]"))
        (ok (signals (backend-decode backend input) 'json-parse-error)
            (format nil "~A: backend-decode ~S" name input))
        (let ((condition (handler-case (progn (decode input) nil)
                           (json-syntax-error (c) c))))
          (ok condition (format nil "~A: decode ~S" name input))
          (ok (and condition (json-error-cause condition))
              (format nil "~A: backend cause for ~S" name input))))
      (ok (equalp #(0 -25 0.0015d0 100000.0d0) (backend-decode backend "[-0,-25,1.5e-3,1E+5]"))
          (format nil "~A: valid numbers" name)))))
