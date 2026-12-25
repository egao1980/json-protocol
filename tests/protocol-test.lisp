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

(deftest-parametrize stream-source-text
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  ;; json-protocol#110: a character stream is read whole, past one buffer.
  (with-backend (backend)
    (let ((text (format nil "[~{~d~^,~}]" (loop for i below 5000 collect i))))
      (ok (string= text (source-text (make-string-input-stream text))))
      (ok (= 5000 (length (with-input-from-string (s text) (decode s)))))
      (ok (equalp #(#(1) #(2)) (with-input-from-string (s "[1] [2]") (decode-all s)))))))
