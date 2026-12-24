(defsystem "json-backend-yason"
  :version "0.12.1"
  :description "json-protocol backend — yason (alternate / migration)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "json-protocol" "0.13.0")
               (:version "encoding-protocol" "0.2.0")
               (:version "yason" "0.8.3.2"))
  ;; Own package and version: publish never mounts it onto its siblings.
  :properties (:cl-repo (:provides ("json-backend-yason")))
  :serial t
  :pathname "src/backend-yason"
  :components ((:file "package")
               (:file "backend")))
