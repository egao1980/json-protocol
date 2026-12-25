(in-package #:json-protocol/tests)

;;;; Hostile input (2026-12-17 review): numbers (#51), deep nesting (#52),
;;;; foreign conditions (#53). Inputs are scaled to stay time-bounded.

(defmacro %within-1s (form)
  "FORM's values, after checking it took under a second."
  (let ((t0 (gensym "T0")))
    `(let ((,t0 (get-internal-real-time)))
       (unwind-protect ,form
         (ok (< (- (get-internal-real-time) ,t0) internal-time-units-per-second)
             (format nil "~S under 1 s" ',form))))))

(defun %condition-of (thunk)
  "The JSON-ERROR THUNK signals, or NIL when it returns."
  (handler-case (progn (funcall thunk) nil)
    (json-error (e) e)))

(defun %limit-kind-of (thunk)
  "The limit THUNK's JSON-PARSE-LIMIT-ERROR names, or NIL."
  (let ((e (%condition-of thunk)))
    (and (typep e 'json-parse-limit-error) (json-limit-error-limit e))))

(defun %digits (n)
  (make-string n :initial-element #\7))

(defun %drain-events (source)
  (serdes-protocol:with-event-parser (p source :format :json)
    (loop while (serdes-protocol:parse-next-event p))))

(defun %first-element (source)
  (serdes-protocol:with-event-parser (p source :format :json)
    (serdes-protocol:parse-next-element p)))

(defun %flat-depth (v)
  "Nesting depth of first elements, without recursion."
  (loop for x = v then (aref x 0)
        for n from 0
        while (and (vectorp x) (not (stringp x)) (plusp (length x)))
        finally (return (if (and (vectorp x) (not (stringp x))) (1+ n) n))))

;;; #51: a number's exponent and length are bounded before any bignum.

(deftest-parametrize decode-number-limits
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (dolist (input '("1e1000000000" "1e-1000000000" "[1e1000000000]"
                     "{\"a\":-2.5E+1000000000}"))
      (ok (typep (%within-1s (%condition-of (lambda () (decode input))))
                 'json-parse-error)
          input))
    (ok (eq :max-number-length
            (%within-1s (%limit-kind-of (lambda () (decode (%digits (* 1024 1024))))))))
    (ok (integerp *json-max-number-length*))
    (ok (eql 4300 *json-max-number-length*))
    (ok (integerp (decode (%digits 4300))))
    (ok (eq :max-number-length (%limit-kind-of (lambda () (decode (%digits 4301))))))
    (ok (eq :max-number-length
            (%limit-kind-of (lambda () (decode (format nil "[1,-~a]" (%digits 10))
                                               :max-number-length 10)))))
    (ok (integerp (decode (%digits 5000) :max-number-length nil)))
    (let ((*json-max-number-length* 3))
      (ok (eql 777 (decode "777")))
      (ok (eq :max-number-length (%limit-kind-of (lambda () (decode "7777")))))
      (ok (eq :max-number-length
              (%limit-kind-of (lambda () (decode-octets (encode-to-octets 7777)))))))
    ;; Ordinary numbers, and digits inside strings, are left alone.
    (ok (= 1.5d300 (decode "1.5e300")))
    (ok (= -5d-4 (decode "-0.5E-3")))
    (ok (equalp #(0 -1 2.5d0) (decode "[0,-1,25e-1]")))
    (ok (string= "1e1000000000" (decode "\"1e1000000000\"")))
    (ok (string= "\"1e1000000000" (decode "\"\\\"1e1000000000\"")))
    (ok (string= (%digits 5000) (decode (encode (%digits 5000)))))))

(deftest event-parser-number-limits
  (%ensure-jzon)
  (dolist (input '("1e1000000000" "1e-1000000000" "[1e1000000000]" "[1e400]"))
    (ok (typep (%within-1s (%condition-of (lambda () (%drain-events input))))
               'json-parse-error)
        (format nil "events ~a" input))
    (ok (typep (%within-1s (%condition-of (lambda () (%first-element input))))
               'json-parse-error)
        (format nil "element ~a" input)))
  (let ((big (format nil "[~a]" (%digits (* 1024 1024)))))
    (ok (eq :max-number-length (%within-1s (%limit-kind-of (lambda () (%drain-events big))))))
    (ok (eq :max-number-length (%within-1s (%limit-kind-of (lambda () (%first-element big)))))))
  (ok (equalp #(1 2.5d0) (%first-element "[1,2.5]"))))

;;; #55: stream and pathname sources of the event parser are checked as jzon
;;; reads them, without reading the whole source first.

(defun %with-source (kind text function)
  "Call FUNCTION with TEXT as a source of KIND: :STREAM (characters),
:OCTET-STREAM or :PATHNAME."
  (ecase kind
    (:stream (funcall function (make-string-input-stream text)))
    ((:octet-stream :pathname)
     (uiop:with-temporary-file (:pathname path :type "json")
       (with-open-file (out path :direction :output :if-exists :supersede
                                 :element-type '(unsigned-byte 8))
         (write-sequence (encoding-protocol:encode text :encoding :utf-8) out))
       (if (eq kind :pathname)
           (funcall function path)
           (with-open-file (in path :element-type '(unsigned-byte 8))
             (funcall function in)))))))

(deftest-parametrize event-parser-stream-number-limits
    ((kind) :ids ("stream" "octet-stream" "pathname")
     (:stream) (:octet-stream) (:pathname))
  (%ensure-jzon)
  (dolist (input '("1e1000000000" "[1e1000000000]" "{\"a\":-2.5E+1000000000}"
                   "[1,\"x\",1e-1000000000]" "1e100001" "[1e400]"))
    (ok (typep (%within-1s (%condition-of
                            (lambda () (%with-source kind input #'%drain-events))))
               'json-parse-error)
        (format nil "events ~a" input))
    (ok (typep (%within-1s (%condition-of
                            (lambda () (%with-source kind input #'%first-element))))
               'json-parse-error)
        (format nil "element ~a" input)))
  (let ((big (format nil "[~a]" (%digits 5000))))
    (ok (eq :max-number-length
            (%within-1s (%limit-kind-of
                         (lambda () (%with-source kind big #'%drain-events))))))
    (ok (eq :max-number-length
            (%within-1s (%limit-kind-of
                         (lambda () (%with-source kind big #'%first-element)))))))
  (let ((*json-max-number-length* 3))
    (ok (eq :max-number-length
            (%limit-kind-of (lambda () (%with-source kind "[777,7777]" #'%first-element)))))
    (ok (equalp #(777) (%with-source kind "[777]" #'%first-element))))
  ;; Ordinary values, and numbers inside strings, are left alone.
  (ok (equalp #(1 -2.5d0 1.5d300 "1e1000000000" "a\"1e9999999")
              (%with-source kind "[1,-25e-1,1.5e300,\"1e1000000000\",\"a\\\"1e9999999\"]"
                            #'%first-element)))
  (ok (equal '((:begin-array nil) (:value 1) (:value "é") (:end-array nil))
             (%with-source kind (format nil "[1,~s]" (string (code-char #xE9)))
                           (lambda (source)
                             (serdes-protocol:with-event-parser (p source :format :json)
                               (loop for (event value) = (multiple-value-list
                                                          (serdes-protocol:parse-next-event p))
                                     while event
                                     collect (list event value))))))))

(deftest make-source-limits-stream
  (flet ((drain (text &rest options)
           (let ((in (apply #'make-source-limits-stream (make-string-input-stream text)
                            options)))
             (with-output-to-string (out)
               (loop for c = (read-char in nil nil) while c do (write-char c out))))))
    (ok (string= "[1,{\"a\":2.5e3}]" (drain "[1,{\"a\":2.5e3}]")))
    (ok (typep (%within-1s (%condition-of (lambda () (drain "[1e1000000000]"))))
               'json-parse-error))
    (ok (eq :max-number-length
            (%limit-kind-of (lambda () (drain "[12345]" :max-number-length 4)))))
    (ok (string= "[1234]" (drain "[1234]" :max-number-length 4)))
    (ok (eq :max-depth (%limit-kind-of (lambda () (drain "[[[1]]]" :max-depth 2)))))
    (ok (string= "[[1]]" (drain "[[1]]" :max-depth 2)))
    (ok (string= "\"[[[1e1000000000\"" (drain "\"[[[1e1000000000\"" :max-depth 1))))
  ;; Octets in, octets out; peek and unread on a character stream.
  (%with-source :octet-stream "[1e1000000000]"
                (lambda (octets)
                  (let ((in (make-source-limits-stream octets)))
                    (ok (equal '(unsigned-byte 8) (stream-element-type in)))
                    (ok (typep (%condition-of (lambda () (loop while (read-byte in nil nil))))
                               'json-parse-error)))))
  (let ((in (make-source-limits-stream (make-string-input-stream "12") :max-number-length 2)))
    (ok (eql #\1 (peek-char nil in)))
    (ok (eql #\1 (read-char in)))
    (unread-char #\1 in)
    (ok (eql #\1 (read-char in)))
    (ok (eql #\2 (read-char in)))
    (ok (null (read-char in nil nil)))))

(deftest string-and-stream-scanners-agree
  ;; CHECK-SOURCE-LIMITS on a string and MAKE-SOURCE-LIMITS-STREAM over the
  ;; same text signal the same thing (#73), character and octet streams alike.
  (labels ((outcome (thunk)
             (let ((e (%condition-of thunk)))
               (cond ((null e) :ok)
                     ((typep e 'json-parse-limit-error)
                      (list (json-limit-error-limit e) (json-limit-error-value e)))
                     (t (type-of e)))))
           (drain-chars (text options)
             (let ((in (apply #'make-source-limits-stream
                              (make-string-input-stream text) options)))
               (loop while (read-char in nil nil))))
           (drain-octets (text options)
             (%with-source :octet-stream text
                           (lambda (octets)
                             (let ((in (apply #'make-source-limits-stream octets options)))
                               (loop while (read-byte in nil nil)))))))
    (let ((bad '()))
      (dolist (text '("1e100000" "1e100001" "1e0000100001" "-1E+099999" "1e-100001"
                      "1e2e99999" "1.5e9.9" "--1" "-" "7e" "[1e100001]" "[[[1]]]"
                      "]]][[1]" "{\"a\":[12345,{\"b\":-0.5e-3}]}" "\"[[[\\\"1e999999\""
                      "\"unterminated [[ 1e999999" "truee99999999" "[1,\"x\",1e-1000000000]"
                      "0123456789" "12345" "[1234]" "é[[1e100001]]"))
        (dolist (options '(() (:max-depth 0) (:max-depth 1) (:max-depth 2)
                           (:max-number-length 0) (:max-number-length 1)
                           (:max-number-length 4) (:max-number-length 5)
                           (:max-depth 1 :max-number-length 4)))
          (let ((string (outcome (lambda () (apply #'check-source-limits text options))))
                (chars (outcome (lambda () (drain-chars text options))))
                (octets (outcome (lambda () (drain-octets text options)))))
            (unless (and (equal string chars) (equal string octets))
              (push (list text options string chars octets) bad)))))
      (ok (null bad) (format nil "~{~s~^~%~}" (reverse bad))))))

;;; #52: deep input stops at the depth limit, by default too, without
;;; exhausting the stack.

(deftest-parametrize decode-depth-default
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (ok (integerp *json-max-depth*))
    (ok (eql 512 *json-max-depth*))
    (let ((deep (%nested 100000)))
      (ok (eq :max-depth (%within-1s (%limit-kind-of (lambda () (decode deep))))))
      (ok (eq :max-depth (%within-1s (%limit-kind-of (lambda () (decode deep :max-depth 100))))))
      (ok (eq :max-depth
              (%within-1s
               (handler-case (progn (serdes-protocol:decode deep :format :json) nil)
                 ;; serdes wraps it, the limit error is the cause.
                 (serdes-protocol:serdes-decode-error (e)
                   (let ((cause (serdes-protocol:serdes-error-cause e)))
                     (and (typep cause 'json-parse-limit-error)
                          (json-limit-error-limit cause))))))))
      (ok (eq :max-depth (%limit-kind-of (lambda () (decode (%nested 101) :max-depth 100))))))
    (ok (= 512 (%flat-depth (decode (%nested 512)))))
    (ok (eq :max-depth (%limit-kind-of (lambda () (decode (%nested 513))))))
    ;; Brackets inside strings do not count.
    (ok (string= (make-string 600 :initial-element #\[)
                 (decode (encode (make-string 600 :initial-element #\[)))))))

(deftest jzon-deep-without-limit
  ;; No limit: jzon's own cap (65535); converting the result needs no stack.
  (%ensure-jzon)
  (ok (= 60000 (%flat-depth (decode (%nested 60000) :max-depth nil)))))

(deftest event-parser-depth-default
  (%ensure-jzon)
  (let ((deep (%nested 100000)))
    (ok (eq :max-depth (%within-1s (%limit-kind-of (lambda () (%first-element deep))))))
    (ok (eq :max-depth (%within-1s (%limit-kind-of (lambda () (%drain-events deep))))))))

;;; #53: every decode failure is a JSON-PARSE-ERROR, with the cause kept.

(defun %invalid-utf-8 ()
  (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(34 #xff 34)))

(deftest event-parser-syntax-errors-are-json-parse-errors
  (%ensure-jzon)
  (dolist (input '("[1, tru]" "[1," "{\"a\" 1}"))
    (let ((e (%condition-of (lambda () (%drain-events input)))))
      (ok (typep e 'json-parse-error) (format nil "events ~s" input))
      (ok (typep (and e (json-error-cause e)) 'error)))
    (ok (typep (%condition-of (lambda () (%first-element input))) 'json-parse-error)
        (format nil "element ~s" input)))
  (ok (typep (%condition-of (lambda () (%drain-events (%invalid-utf-8))))
             'json-parse-error))
  ;; A string limit from jzon is the protocol's limit error.
  (ok (eq :max-string-length
          (%limit-kind-of (lambda ()
                            (let ((p (serdes-protocol:make-event-parser "[\"abcdef\"]" :format :json
                                                                                       :max-string-length 3)))
                              (loop while (serdes-protocol:parse-next-event p))))))))

(deftest-parametrize decode-invalid-utf-8
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (let ((e (%condition-of (lambda () (decode-octets (%invalid-utf-8))))))
      (ok (typep e 'json-parse-error))
      (ok (typep (and e (json-error-cause e)) 'encoding-protocol:encoding-error)))
    (ok (typep (%condition-of (lambda () (decode (%invalid-utf-8)))) 'json-parse-error))
    (let ((e (%condition-of (lambda () (decode "[1,")))))
      (ok (typep e 'json-parse-error))
      (unless (eq backend :builtin)
        ;; A third-party backend's condition is the cause; the built-in
        ;; backend has none to carry.
        (ok (json-error-cause e))))))

;;; #103: encode stops at the depth limit and at a container that
;;; contains itself, on every backend and style, without exhausting the stack.

(defun %nested-lists (depth)
  "DEPTH lists, each the only element of the one around it."
  (let ((v nil))
    (dotimes (i depth v) (setf v (list v)))))

(defun %nested-vectors (depth)
  (let ((v #()))
    (dotimes (i (1- depth) v) (setf v (vector v)))))

(defun %self-containing (kind)
  (ecase kind
    (:vector (let ((v (vector 1 nil))) (setf (aref v 1) v) v))
    (:list (let ((l (list 1 nil))) (setf (second l) l) l))
    (:hash-table (let ((h (make-hash-table :test #'equal)))
                   (setf (gethash "self" h) (vector h))
                   h))))

(deftest-parametrize encode-depth-and-cycles
    ((backend style)
     :ids ("builtin" "jzon" "yason" "python")
     (:builtin :compact) (:jzon :compact) (:yason :compact) (:builtin :python))
  (with-backend (backend)
    (flet ((enc (v) (encode v :style style)))
      (dolist (kind '(:vector :list :hash-table))
        (let* ((v (%self-containing kind))
               (e (%within-1s (%condition-of (lambda () (enc v))))))
          (ok (typep e 'json-circular-value-error) (format nil "~(~a~) cycle" kind))
          (ok (typep e 'json-encode-error))
          (ok (eq v (json-error-datum e)))))
      ;; USE-VALUE writes another value where the cycle closes.
      (ok (equal (enc (vector 1 :null))
                 (handler-bind ((json-circular-value-error
                                  (lambda (c) (declare (ignore c)) (use-value :null))))
                   (enc (%self-containing :vector)))))
      ;; A cycle is caught with no depth limit too.
      (let ((*json-max-depth* nil))
        (ok (typep (%condition-of (lambda () (enc (%self-containing :list))))
                   'json-circular-value-error)))
      ;; Deep values stop at *JSON-MAX-DEPTH* (512) with a limit error.
      (let ((e (%within-1s (%condition-of (lambda () (enc (%nested-lists 200000)))))))
        (ok (typep e 'json-encode-limit-error))
        (ok (typep e 'json-limit-error))
        (ok (typep e 'json-encode-error))
        (ok (eq :max-depth (json-limit-error-limit e)))
        (ok (eql 512 (json-limit-error-value e))))
      (ok (= 512 (%flat-depth (decode (enc (%nested-vectors 512))))))
      (ok (typep (%condition-of (lambda () (enc (%nested-vectors 513))))
                 'json-encode-limit-error))
      (let ((*json-max-depth* 3))
        (ok (string= "[[[]]]" (remove #\Space (enc (%nested-vectors 3)))))
        (ok (eql 3 (json-limit-error-value
                    (%condition-of (lambda () (enc (%nested-vectors 4))))))))
      ;; The same value twice, side by side, is not a cycle.
      (let ((x (vector 1)))
        (ok (string= "[[1],[1]]" (remove #\Space (enc (vector x x)))))))))

(deftest-parametrize encode-circular-list-tail
    ((backend) :ids ("builtin" "jzon" "yason") (:builtin) (:jzon) (:yason))
  ;; A list whose tail comes back to itself is no proper list: it has no
  ;; mapping, and JSON-KIND returns instead of walking it forever.
  (with-backend (backend)
    (let ((l (list 1 2)))
      (setf (cdr (last l)) l)
      (ok (null (%within-1s (json-kind l))))
      (ok (typep (%within-1s (%condition-of (lambda () (encode l))))
                 'json-unsupported-value-error)))))

(deftest check-decode-limits-deep
  ;; The walk needs no stack: a deep value with only a string limit.
  (let ((v "x"))
    (dotimes (i 200000) (setf v (vector v)))
    (ok (eq v (%within-1s (check-decode-limits v :max-string-length 10))))
    (ok (eq :max-string-length
            (%limit-kind-of (lambda () (check-decode-limits v :max-string-length 0)))))))
