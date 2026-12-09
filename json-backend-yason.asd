(defsystem "json-backend-yason"
  :version "0.3.1"
  :description "json-protocol backend — yason (alternate / migration)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "json-protocol" "0.2.3")
               (:version "encoding-protocol" "0.2.0")
               "yason")
  ;; Own package and version: publish never mounts it onto its siblings.
  :properties (:cl-repo (:provides ("json-backend-yason")))
  :serial t
  :pathname "src/backend-yason"
  :components ((:file "package")
               (:file "backend")))
