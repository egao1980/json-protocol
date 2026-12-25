(defpackage #:json-protocol
  (:use #:cl)
  ;; Nick stack-json (not json) — avoids clashes with other CL JSON packages.
  (:nicknames #:stack-json)
  (:export #:json-error

           #:json-parse-error
           #:json-encode-error
           #:json-limit-error
           #:json-parse-limit-error
           #:json-limit-error-limit
           #:json-limit-error-value
           #:*json-max-string-length*
           #:*json-max-depth*
           #:*json-max-number-length*
           #:check-decode-limits
           #:check-source-limits
           #:json-error-message
           #:json-error-cause
           #:*json-backend*
           #:*json-duplicate-keys*
           #:json-backend
           #:backend-encode
           #:backend-decode
           #:encode
           #:decode
           #:encode-to-octets
           #:decode-octets
           #:null-p
           #:true-p
           #:false-p
           #:install-serdes-json-hooks
           #:json-serdes-backend
           #:make-json-serdes-backend
           #:use-json-serdes-backend
           #:write-python-json
           #:make-source-limits-stream
           #:json-foreign-error
           #:translate-json-error
           #:with-json-translation
           #:source-text
           #:float-special
           #:code-point<
           #:write-json-string
           #:json-kind
           #:json-member-name
           #:json-members
           #:do-json-members
           #:json-duplicate-name-error
           #:json-duplicate-name-error-name
           #:json-datum-error
           #:json-error-datum
           #:json-unsupported-value-error
           #:json-key-error
           #:json-key-error-collision-p
           #:unsupported-value
           #:store-member
           #:json-circular-value-error
           #:json-value
           #:call-with-json-value
           #:with-json-value
           #:json-complex-value
           #:json-syntax-error
           #:close-json-text
           #:builtin-backend
           #:make-builtin-backend
           #:use-builtin-backend
           #:decode-all
           #:json-encode-limit-error))

(in-package #:json-protocol)
