(in-package #:json-protocol/tests)

;;;; #64: :json bodies go through http-protocol's public codec API, and
;;;; loading a backend selects nothing it should not.

(defun %utf-8 (string)
  (encoding-protocol:encode string :encoding :utf-8))

(deftest http-json-codec
  (%ensure-jzon)
  (ok (equalp (%utf-8 "[1,2]") (http-protocol:encode-http-data #(1 2) :json nil)))
  (ok (equalp #(1) (http-protocol:decode-http-data (%utf-8 "[1]") :json "application/json")))
  (ok (equalp #(1) (http-protocol:decode-http-data (%utf-8 "[1]") :auto "application/json")))
  ;; Unregistered, then registered again by the public call.
  (unwind-protect
       (progn
         (http-protocol:unregister-data-codec :json)
         (ok (signals (http-protocol:encode-http-data #(1) :json nil) 'error)))
    (json-protocol/http:register-http-json-codec))
  (ok (equalp (%utf-8 "[1]") (http-protocol:encode-http-data #(1) :json nil)))
  ;; The codec reads *JSON-BACKEND* at call time.
  (let ((*json-backend* (json-backend-yason:make-yason-backend)))
    (ok (equalp (%utf-8 "{\"a\":1}")
                (http-protocol:encode-http-data '(("a" . 1)) :json nil)))))

(deftest backend-load-selects-no-serdes-format
  (let ((serdes-protocol:*serdes-format* :xml)
        (serdes-protocol:*serdes-backend* nil))
    (ok (install-serdes-json-hooks))
    (ok (eq :xml serdes-protocol:*serdes-format*))
    (ok (null serdes-protocol:*serdes-backend*))
    ;; Selecting a backend explicitly still registers JSON for serdes.
    (let ((*json-backend* nil))
      (json-backend-yason:use-yason-backend)
      (ok (eq :xml serdes-protocol:*serdes-format*)))
    (ok (equal "[1]" (serdes-protocol:encode #(1) :format :json)))))
