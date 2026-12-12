(defsystem "html-protocol"
  :version "0.4.0"
  :description "CLOS HTML document + parse/serialize + tiny CSS select (stack-html)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ()
  :properties (:cl-repo (:ci (:with ("html-backend-plump"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "nodes")
               (:file "serialize")
               (:file "entities")
               (:file "charref")
               (:file "select")
               (:file "protocol"))
  :in-order-to ((test-op (test-op "html-protocol/tests"))))

(defsystem "html-protocol/tests"
  :depends-on ("html-protocol" "html-backend-plump" (:version "rove" "0.11.1")
               ;; yason: jzon 1.1.4 decodes surrogate pairs from \ud840 up wrongly
               "json-protocol" "json-backend-yason")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "parse-test")
               (:file "serialize-test")
               (:file "select-test")
               (:file "escape-test")
               (:file "charref-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
