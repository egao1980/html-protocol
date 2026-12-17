(defsystem "html-backend-plump"
  :version "0.2.0"
  :description "html-protocol backend — Shinmera plump (lenient HTML)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "html-protocol" "0.7.0") "plump")
  :serial t
  :pathname "src/backend-plump"
  :components ((:file "package")
               (:file "backend")))
