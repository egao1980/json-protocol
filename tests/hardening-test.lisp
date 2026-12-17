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
    ((backend) :ids ("jzon" "yason") (:jzon) (:yason))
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
  (dolist (input '("1e1000000000" "1e-1000000000" "[1e1000000000]"))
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

;;; #52: deep input stops at the depth limit, by default too, without
;;; exhausting the stack.

(deftest-parametrize decode-depth-default
    ((backend) :ids ("jzon" "yason") (:jzon) (:yason))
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
    ((backend) :ids ("jzon" "yason") (:jzon) (:yason))
  (with-backend (backend)
    (let ((e (%condition-of (lambda () (decode-octets (%invalid-utf-8))))))
      (ok (typep e 'json-parse-error))
      (ok (typep (and e (json-error-cause e)) 'encoding-protocol:encoding-error)))
    (ok (typep (%condition-of (lambda () (decode (%invalid-utf-8)))) 'json-parse-error))
    (let ((e (%condition-of (lambda () (decode "[1,")))))
      (ok (typep e 'json-parse-error))
      (ok (json-error-cause e)))))
