(defsystem "json-backend-jzon"
  :version "0.11.0"
  :description "json-protocol backend — com.inuoe.jzon (stack default); JSONL + event pull"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "json-protocol" "0.13.0")
               (:version "encoding-protocol" "0.2.0")
               (:version "serdes-protocol" "0.4.0")
               (:version "com.inuoe.jzon" "1.1.4.4"))
  ;; Own package and version: publish never mounts it onto its siblings.
  :properties (:cl-repo (:provides ("json-backend-jzon")))
  :serial t
  :pathname "src/backend-jzon"
  :components ((:file "package")
               (:file "backend")
               (:file "events")))
