(defsystem "html-protocol"
  :version "0.7.1"
  :description "CLOS HTML document + parse/serialize + tiny CSS select (stack-html)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on (;; character references and escaping (:html family);
               ;; 0.11.0: encode-html :quotes (escape-markup)
               (:version "encoding-protocol" "0.11.0"))
  :properties (:cl-repo (:ci (:with ("html-backend-plump"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "nodes")
               (:file "context")
               (:file "serialize")
               (:file "charref")
               (:file "select")
               (:file "protocol"))
  :in-order-to ((test-op (test-op "html-protocol/tests"))))

(defsystem "html-protocol/tests"
  :depends-on ("html-protocol" "html-backend-plump" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "parse-test")
               (:file "serialize-test")
               (:file "select-test")
               (:file "escape-test")
               (:file "charref-test")
               (:file "context-test")
               (:file "hardening-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
