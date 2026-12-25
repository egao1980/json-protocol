(in-package #:json-protocol/tests)

(deftest null-predicates
  (ok (null-p :null))
  (ng (null-p nil))
  (ok (false-p nil))
  (ng (false-p :null))
  (ok (true-p t)))

(deftest decode-octets-takes-octets
  ;; json-protocol#110: a string is not octets; DECODE takes strings.
  (ok (signals (decode-octets "[1]") 'type-error))
  (ok (equalp #(1) (decode-octets (encoding-protocol:encode "[1]"))))
  (ok (equalp #(1) (decode "[1]"))))
