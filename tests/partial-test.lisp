;;;; Contract: partial JSON documents (#93) on serdes-protocol#48, and
;;;; :aliases accepted by the event parser (serdes-protocol#47).
;;;; See docs/refs-partial.md. Failing until built.

(in-package #:json-protocol/tests)

;;; (INPUT CLOSED EOF-P POSITION): DECODE INPUT :PARTIAL T gives what DECODE
;;; gives for the hand-closed text CLOSED, and the JSON-SYNTAX-ERROR it
;;; closed has EOF-P and POSITION (0-based characters: the end of input, or
;;; the first character the grammar rejects).
(defparameter *partial-cases*
  '(("{\"a\": [1, 2" "{\"a\": [1, 2]}" t 11)
    ("{\"a\": 1, \"b\"" "{\"a\": 1}" t 12)          ; key without a value: dropped
    ("{\"a\": 1, \"b\":" "{\"a\": 1}" t 13)
    ("{\"a" "{}" t 3)                                 ; key cut short: dropped
    ("[1," "[1]" t 3)                                  ; trailing comma
    ("\"abc" "\"abc\"" t 4)                           ; string: kept as read
    ("\"abc\\u00" "\"abc\"" t 8)                     ; escape cut short: dropped
    ("{\"a\": \"x\\" "{\"a\": \"x\"}" t 9)
    ("{\"a\": \"x" "{\"a\": \"x\"}" t 8)
    ("[\"a\", \"b" "[\"a\", \"b\"]" t 8)
    ("[tru" "[]" t 4)                                  ; literal cut short: dropped
    ("{\"a\": nul" "{}" t 9)
    ("[1." "[]" t 3)                                   ; not a complete number: dropped
    ("[1e" "[]" t 3)
    ("[-" "[]" t 2)
    ("[12" "[12]" t 3)                                 ; a complete number: kept
    ("[1.5" "[1.5]" t 4)
    ("{" "{}" t 1)
    ("[[], [" "[[], []]" t 6)
    ("[{\"b\": [true, {\"c\": \"d" "[{\"b\": [true, {\"c\": \"d\"}]}]" t 22)
    ;; Malformed: closed at the first rejected character, the rest ignored.
    ("[1, @, 2]" "[1]" nil 4)
    ("[1 2]" "[1]" nil 3)
    ("{\"a\": 1, \"b\": x}" "{\"a\": 1}" nil 14)
    ("{\"a\":1}garbage" "{\"a\":1}" nil 7)
    ("[1, 2]]" "[1, 2]" nil 6)))

;;; Nothing to return: the error stands, without CLOSE-DOCUMENT.
(defparameter *partial-nothing-cases* '("" "   " "tru" "-" "@" "]"))

(defun %same-json (a b)
  (string= (encode a) (encode b)))

(defun %closing-restart-p (thunk)
  "T when THUNK signals a JSON-SYNTAX-ERROR that offers CLOSE-DOCUMENT, NIL
when the one it signals offers none, :NONE when it signals none."
  (block probe
    (handler-bind ((json-syntax-error
                     (lambda (c)
                       (return-from probe
                         (and (find-restart 'serdes-protocol:close-document c) t)))))
      (funcall thunk)
      :none)))

(deftest-parametrize partial-decode-table
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (dolist (case *partial-cases*)
      (destructuring-bind (input closed eof-p position) case
        (multiple-value-bind (value incomplete) (decode input :partial t)
          (ok (%same-json (decode closed) value) input)
          (ok (typep incomplete 'json-syntax-error) input)
          (ok (typep incomplete 'json-parse-error))
          (ok (typep incomplete 'serdes-protocol:serdes-syntax-error))
          (ok (eq eof-p (and (serdes-protocol:serdes-syntax-error-eof-p incomplete) t)) input)
          (ok (eql position (serdes-protocol:serdes-parse-error-position incomplete)) input))))))

(deftest-parametrize partial-decode-complete
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (let ((values (multiple-value-list (decode "{\"a\": [1, 2]}" :partial t))))
      (ok (= 2 (length values)))
      (ok (%same-json (decode "{\"a\": [1, 2]}") (first values)))
      (ok (null (second values)) "complete: no condition"))
    (ok (= 1 (length (multiple-value-list (decode "[1]")))) "strict: one value, as before")))

(deftest partial-decode-line-and-column
  (%ensure-jzon)
  (let ((incomplete (nth-value 1 (decode (format nil "[1,~%  @]") :partial t))))
    (ok (eql 6 (serdes-protocol:serdes-parse-error-position incomplete)))
    (ok (eql 2 (serdes-protocol:serdes-parse-error-line incomplete)))
    (ok (eql 2 (serdes-protocol:serdes-parse-error-column incomplete)))))

(deftest-parametrize partial-decode-nothing-to-close
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (dolist (input *partial-nothing-cases*)
      (ok (signals (decode input :partial t) 'json-syntax-error) input)
      (ok (null (%closing-restart-p (lambda () (decode input)))) input))))

(deftest-parametrize partial-strict-decode-offers-the-restart
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (ok (signals (decode "[1,") 'json-syntax-error) "strict: still an error")
    (ok (eq t (%closing-restart-p (lambda () (decode "[1,")))))
    (ok (%same-json #(1)
                    (handler-bind ((json-syntax-error #'serdes-protocol:close-document))
                      (decode "[1,")))
        "a handler can close one document")))

(deftest-parametrize partial-decode-limits-stay
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (ok (signals (decode "[[[[1" :partial t :max-depth 2) 'json-parse-limit-error))
    (ok (signals (decode "[\"abcdef" :partial t :max-string-length 3) 'json-parse-limit-error)
        "a string cut short still counts")
    (ok (signals (decode "[123456" :partial t :max-number-length 3) 'json-parse-limit-error))
    (ok (signals (decode "{\"a\":1,\"a\":2,\"b\"" :partial t :duplicate-keys :error)
                 'json-duplicate-name-error))
    (ok (%same-json (decode "{\"a\":2}")
                    (decode "{\"a\":1,\"a\":2,\"b\"" :partial t :duplicate-keys :last)))))

(deftest partial-decode-sources
  (%ensure-jzon)
  (ok (%same-json #(1 2) (with-input-from-string (s "[1, 2") (decode s :partial t)))
      "a character stream")
  ;; Octets that end inside a UTF-8 sequence: a truncation, closed.
  (let ((octets (concatenate '(vector (unsigned-byte 8))
                             (map 'vector #'char-code "[\"ab") #(#xC3))))
    (multiple-value-bind (value incomplete) (decode-octets octets :partial t)
      (ok (%same-json #("ab") value))
      (ok (serdes-protocol:serdes-syntax-error-eof-p incomplete))
      (ok (eql 4 (serdes-protocol:serdes-parse-error-position incomplete)))))
  ;; Invalid UTF-8 inside the text is not a syntax error and never closes.
  (let* ((octets (concatenate '(vector (unsigned-byte 8))
                              (map 'vector #'char-code "[\"a") #(#xFF)
                              (map 'vector #'char-code "b\"]")))
         (c (%condition-of (lambda () (decode-octets octets :partial t)))))
    (ok (typep c 'json-parse-error))
    (ok (not (typep c 'json-syntax-error)))))

(deftest partial-through-serdes
  (%ensure-jzon)
  (multiple-value-bind (value incomplete)
      (serdes-protocol:decode "{\"a\": [1, 2" :format :json :partial t)
    (ok (%same-json (decode "{\"a\": [1, 2]}") value))
    (ok (typep incomplete 'json-syntax-error)))
  (let ((c (%condition-of (lambda () (serdes-protocol:decode "[1," :format :json)))))
    (ok (typep c 'json-syntax-error) "a serdes-error: passed through untranslated")
    (ok (not (typep (serdes-protocol:serdes-error-cause c) 'json-syntax-error))
        "not wrapped: the cause, if any, is the backend's own condition")))

;;; Parity: tests/partial-reference.sexp (tools/gen-partial-reference.py).
;;; Every row where jiter's trailing-strings mode gives a value agrees.

(deftest partial-jiter-parity
  (%ensure-jzon)
  (let ((rows (%fixture-forms "partial-reference.sexp"))
        (checked 0))
    (dolist (row rows)
      (destructuring-bind (input jiter pjp) row
        (declare (ignore pjp))
        (when (stringp jiter)
          (incf checked)
          (ok (%same-json (decode jiter) (decode input :partial t)) input))))
    (ok (= 25 (length rows)))
    (ok (= 22 checked) "22 of 25 rows: jiter has no value for mid-document errors")))

;;; Event parser (jzon): the events of the partial value.

(defun %partial-events (source &rest keys)
  "(EVENTS INCOMPLETE): every event of SOURCE, then EVENT-PARSER-INCOMPLETE."
  (let ((out '()))
    (serdes-protocol:with-event-parser (p source :format :json :partial t
                                                 :max-depth (getf keys :max-depth))
      (loop (multiple-value-bind (event value) (serdes-protocol:parse-next-event p)
              (unless event (return))
              (push (list event value) out)))
      (list (nreverse out) (serdes-protocol:event-parser-incomplete p)))))

(defun %strict-events (source)
  (let ((out '()))
    (serdes-protocol:map-events (lambda (e v) (push (list e v) out)) source :format :json)
    (nreverse out)))

(deftest partial-events-table
  (%ensure-jzon)
  (dolist (case *partial-cases*)
    (destructuring-bind (input closed eof-p position) case
      (destructuring-bind (events incomplete) (%partial-events input)
        (ok (equalp (%strict-events closed) events) input)
        (ok (typep incomplete 'json-syntax-error) input)
        (ok (eq eof-p (and (serdes-protocol:serdes-syntax-error-eof-p incomplete) t)) input)
        (ok (eql position (serdes-protocol:serdes-parse-error-position incomplete)) input)))))

(deftest partial-events-complete-and-strict
  (%ensure-jzon)
  (destructuring-bind (events incomplete) (%partial-events "[1, {\"a\": null}]")
    (ok (equalp (%strict-events "[1, {\"a\": null}]") events))
    (ok (null incomplete)))
  (ok (signals (%strict-events "[1,") 'json-parse-error) "strict events: unchanged")
  (ok (signals (%partial-events "[[[[1" :max-depth 2) 'json-parse-limit-error)))

(deftest partial-events-cause-is-jzon
  ;; #97: the jzon event parser's cause comes from jzon, whatever
  ;; *JSON-BACKEND* is bound to.
  (dolist (backend (list nil (json-backend-yason:make-yason-backend)
                         (json-backend-jzon:make-jzon-backend)))
    (let ((*json-backend* backend))
      (let ((incomplete (second (%partial-events "[1, tru"))))
        (ok (typep (json-error-cause incomplete) 'com.inuoe.jzon:json-error)
            (format nil "*json-backend* ~A" (and backend (class-name (class-of backend)))))))))

(deftest close-json-text-backend
  ;; #97: :BACKEND names whose condition is the cause; default *JSON-BACKEND*.
  (let ((*json-backend* (json-backend-yason:make-yason-backend)))
    (flet ((cause (&rest keys)
             (json-error-cause (nth-value 1 (apply #'close-json-text "[1, tru" keys)))))
      (ok (typep (cause :backend (json-backend-jzon:make-jzon-backend))
                 'com.inuoe.jzon:json-error))
      (ok (null (cause :backend (make-builtin-backend))))
      (ok (and (cause) (not (typep (cause) 'com.inuoe.jzon:json-error)))))))

(deftest json-events-accept-aliases
  ;; JSON has no anchors: :reference changes nothing.
  (%ensure-jzon)
  (let ((text "{\"a\": [1, \"x\", null]}")
        (out '()))
    (serdes-protocol:map-events (lambda (e v) (push (list e v) out)) text
                                :format :json :aliases :reference)
    (ok (equalp (%strict-events text) (nreverse out)))))
