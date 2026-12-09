(defsystem "html-backend-plump"
  :version "0.1.3"
  :description "html-protocol backend — Shinmera plump (lenient HTML)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "html-protocol" "0.1.2") "plump")
  :serial t
  :pathname "src/backend-plump"
  :components ((:file "package")
               (:file "backend")))
