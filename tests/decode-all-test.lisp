(in-package #:json-protocol/tests)

;;;; DECODE-ALL (json-protocol#88): every JSON text in a source of
;;;; concatenated texts. Contract: docs/decode-all.md. Every case runs on the
;;;; built-in backend, jzon, yason and with *JSON-BACKEND* NIL, and each
;;;; value is what DECODE gives for that text on the same backend.

(defvar *decode-all-sink* nil
  "Keeps a result live so the compiler cannot drop the call.")

(defmacro with-decode-all-backend ((name) &body body)
  "BODY with backend NAME selected; :none binds *JSON-BACKEND* to NIL."
  `(if (eq ,name :none)
       (let ((*json-backend* nil)) ,@body)
       (with-backend (,name) ,@body)))

(defun %decode-all-same (a b)
  "A and B are the same decoded JSON: numbers EQL, strings STRING=, vectors
and EQUAL hash-tables member by member."
  (cond
    ((and (stringp a) (stringp b)) (string= a b))
    ((or (stringp a) (stringp b)) nil)
    ((and (hash-table-p a) (hash-table-p b))
     (and (= (hash-table-count a) (hash-table-count b))
          (loop for k being the hash-keys of a using (hash-value v)
                always (multiple-value-bind (w found) (gethash k b)
                         (and found (%decode-all-same v w))))))
    ((and (vectorp a) (vectorp b))
     (and (= (length a) (length b)) (every #'%decode-all-same a b)))
    (t (eql a b))))

(defun %decode-all-error (thunk)
  "(TYPE POSITION LINE COLUMN EOF-P CLOSE-DOCUMENT-P) of the error THUNK
signals, CLOSE-DOCUMENT-P whether that restart was offered; :NO-ERROR."
  (let ((restart-p nil))
    (handler-case
        (handler-bind ((error (lambda (e)
                                (setf restart-p
                                      (and (find-restart 'serdes-protocol:close-document e) t)))))
          (setf *decode-all-sink* (funcall thunk))
          :no-error)
      (json-syntax-error (e)
        (list 'json-syntax-error
              (serdes-protocol:serdes-parse-error-position e)
              (serdes-protocol:serdes-parse-error-line e)
              (serdes-protocol:serdes-parse-error-column e)
              (serdes-protocol:serdes-syntax-error-eof-p e)
              restart-p))
      (error (e) (list (type-of e))))))

(deftest decode-all-exported
  (ok (eq :external (nth-value 1 (find-symbol "DECODE-ALL" :json-protocol))))
  (ok (fboundp 'decode-all)))

(deftest-parametrize decode-all-values
    ((backend) :ids ("builtin" "jzon" "yason" "none")
     (:builtin) (:jzon) (:yason) (:none))
  (with-decode-all-backend (backend)
    ;; The issue's case: pretty-printed texts one after another.
    (let ((v (decode-all (format nil "{~%  \"a\": 1~%}~%{\"b\": 2}~%"))))
      (ok (typep v 'simple-vector))
      (ok (= 2 (length v)))
      (ok (eql 1 (gethash "a" (aref v 0))))
      (ok (eql 2 (gethash "b" (aref v 1)))))
    ;; Each value is DECODE's for its text, on this backend.
    (let ((pieces '("1" "2.5" "\"x\"" "true" "false" "null" "[]" "{}" "[1,[2]]" "{\"k\":[null]}" "-0" "12345678901234567890")))
      (ok (%decode-all-same (map 'vector #'decode pieces)
                            (decode-all (format nil "~{~A~^ ~%~C~}"
                                                (loop for (p . more) on pieces
                                                      collect p
                                                      when more collect #\Tab)))))
      (ok (%decode-all-same (map 'vector #'decode pieces)
                            (decode-all (format nil "~{~A~^ ~}" pieces)))))
    ;; Objects, arrays and strings need no whitespace between them.
    (ok (%decode-all-same (vector (decode "{}") (decode "[1]") "a" (decode "{\"k\":1}") (decode "[2]"))
                          (decode-all "{}[1]\"a\"{\"k\":1}[2]")))
    ;; Digits run on: one number.
    (ok (%decode-all-same #(12) (decode-all "12")))
    (ok (%decode-all-same #(1 2) (decode-all "1 2")))
    ;; One text: a vector of what DECODE gives.
    (ok (%decode-all-same (vector (decode "[1,{\"a\":\"b\"}]"))
                          (decode-all "[1,{\"a\":\"b\"}]")))
    ;; Nothing but whitespace: no values.
    (ok (equalp #() (decode-all "")))
    (ok (equalp #() (decode-all (format nil "  ~%~C ~C" #\Tab #\Return))))
    (ok (typep (decode-all "") 'simple-vector))))

(deftest-parametrize decode-all-sources
    ((backend) :ids ("builtin" "jzon" "yason" "none")
     (:builtin) (:jzon) (:yason) (:none))
  (with-decode-all-backend (backend)
    ;; UTF-8 octets: ["é"] 2
    (let ((octets (coerce #(91 34 195 169 34 93 32 50) '(vector (unsigned-byte 8)))))
      (ok (%decode-all-same (vector (vector "é") 2) (decode-all octets))))
    ;; A character stream, read to its end.
    (with-input-from-string (s (format nil "[1]~%[2]~%"))
      (ok (%decode-all-same #(#(1) #(2)) (decode-all s))))))

(deftest-parametrize decode-all-errors
    ((backend) :ids ("builtin" "jzon" "yason" "none")
     (:builtin) (:jzon) (:yason) (:none))
  (with-decode-all-backend (backend)
    ;; Position, line and column count in the whole source. No
    ;; CLOSE-DOCUMENT restart from DECODE-ALL.
    (ok (equal '(json-syntax-error 4 1 4 nil nil)
               (%decode-all-error (lambda () (decode-all "[1] x"))))
        "trailing garbage after the last value")
    (ok (equal '(json-syntax-error 7 2 3 nil nil)
               (%decode-all-error (lambda () (decode-all (format nil "[1]~%[2,]")))))
        "bad second text")
    (ok (equal '(json-syntax-error 7 2 3 t nil)
               (%decode-all-error (lambda () (decode-all (format nil "[1]~%[2,")))))
        "second text cut off")
    (ok (equal '(json-syntax-error 3 1 3 nil nil)
               (%decode-all-error (lambda () (decode-all "[1],[2]"))))
        "a comma is no separator")))

(deftest-parametrize decode-all-limits-and-duplicates
    ((backend) :ids ("builtin" "jzon" "yason" "none")
     (:builtin) (:jzon) (:yason) (:none))
  (with-decode-all-backend (backend)
    ;; Limits apply to each text, as DECODE's.
    (ok (%decode-all-same #(#(#(1)) #(#(2))) (decode-all "[[1]] [[2]]" :max-depth 2)))
    (ok (equal '(json-parse-limit-error)
               (%decode-all-error (lambda () (decode-all "[[1]] [[[2]]]" :max-depth 2)))))
    (ok (equal '(json-parse-limit-error)
               (%decode-all-error (lambda () (decode-all "1 22" :max-number-length 1)))))
    (ok (equal '(json-parse-limit-error)
               (%decode-all-error (lambda () (decode-all "\"a\" \"ab\"" :max-string-length 1)))))
    (ok (equal '(json-parse-limit-error)
               (%decode-all-error (lambda ()
                                    (let ((*json-max-depth* 1))
                                      (decode-all "[1] [[2]]"))))))
    ;; Duplicate names: DECODE's policy, in every text.
    (let ((text "{} {\"a\":1,\"a\":2}"))
      (ok (eql 1 (gethash "a" (aref (decode-all text :duplicate-keys :first) 1))))
      (ok (eql 2 (gethash "a" (aref (decode-all text :duplicate-keys :last) 1))))
      (flet ((outcome (thunk)
               (handler-case (funcall thunk) (error (e) (type-of e)))))
        ;; :backend: what DECODE does on this backend (a value, or yason's error).
        (ok (eql (outcome (lambda () (gethash "a" (decode "{\"a\":1,\"a\":2}"))))
                 (outcome (lambda () (gethash "a" (aref (decode-all text) 1)))))
            ":backend: what DECODE does on this backend"))
      (ok (equal '(json-duplicate-name-error)
                 (%decode-all-error (lambda () (decode-all text :duplicate-keys :error)))))
      (ok (eql 1 (gethash "a" (aref (let ((*json-duplicate-keys* :first)) (decode-all text)) 1)))))))

(deftest-parametrize stream-source-text
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  ;; json-protocol#110: a character stream is read whole, past one buffer.
  (with-backend (backend)
    (let ((text (format nil "[~{~d~^,~}]" (loop for i below 5000 collect i))))
      (ok (string= text (source-text (make-string-input-stream text))))
      (ok (= 5000 (length (with-input-from-string (s text) (decode s)))))
      (ok (equalp #(#(1) #(2)) (with-input-from-string (s "[1] [2]") (decode-all s)))))))
