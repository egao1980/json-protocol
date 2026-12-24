(defpackage #:json-protocol/http
  (:use #:cl)
  (:export #:register-http-json-codec))

(in-package #:json-protocol/http)

;;;; :json bodies for http-protocol, through its public codec API (#64).

(defun register-http-json-codec ()
  "Register :json with http-protocol's body codecs: JSON-PROTOCOL:ENCODE out,
JSON-PROTOCOL:DECODE in, through *JSON-BACKEND* at call time. Loading
json-protocol/http calls it; call it again after
HTTP-PROTOCOL:UNREGISTER-DATA-CODEC. Returns :JSON."
  (http-protocol:register-data-codec
   :json
   :encoder (lambda (data) (json-protocol:encode data))
   :decoder (lambda (octets) (json-protocol:decode octets))))

(register-http-json-codec)
