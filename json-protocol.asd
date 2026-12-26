(defsystem "json-protocol"
  :version "0.21.1"
  :description "CLOS JSON encode/decode protocol for cl-stack (RFC 8259); implements serdes-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "encoding-protocol" "0.12.0") (:version "serdes-protocol" "0.6.0")
               "trivial-gray-streams" "closer-mop" "uiop")
  ;; :provides: the backends in this checkout are their own packages.
  :properties (:cl-repo (:provides ("json-protocol")
                         :ci (:with ("json-backend-jzon" "json-backend-yason"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "mapping")
               (:file "float")
               (:file "python")
               (:file "protocol")
               (:file "partial")
               (:file "serdes")
               (:file "builtin"))
  :in-order-to ((test-op (test-op "json-protocol/tests"))))

(defsystem "json-protocol/http"
  :description "Registers :json with http-protocol's body codecs"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("json-protocol" (:version "http-protocol" "0.9.0"))
  :pathname "src"
  :components ((:file "http")))

(defsystem "json-protocol/tests"
  :depends-on ("json-protocol" "json-protocol/http" "json-backend-jzon" "json-backend-yason"
               ((:version "serdes-protocol" "0.7.0") "serdes-protocol/encoding" "serdes-protocol" "0.6.0") (:version "rove" "0.15.0") "rove-fixtures")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "protocol-test")
               (:file "jzon-test")
               (:file "yason-test")
               (:file "conformance-test")
               (:file "mapping-test")
               (:static-file "python-surrogates.sexp")
               (:static-file "python-lone-surrogates.sexp")
               (:file "surrogate-test")
               (:file "serdes-test")
               (:file "hardening-test")
               (:static-file "python-dumps.sexp")
               (:file "python-test")
               (:file "translation-test")
               (:file "http-test")
               (:file "deps-test")
               (:static-file "partial-reference.sexp")
               (:file "partial-test")
               (:file "builtin-test")
               (:file "decode-all-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
