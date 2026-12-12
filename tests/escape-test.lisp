(in-package #:html-protocol/tests)

;;; 0.2.0: exported escape functions and the safe-html value type.

(deftest escape-text-string
  (ok (string= "a&lt;b&gt;&amp;c \"q\" 'x'" (escape-text "a<b>&c \"q\" 'x'")))
  (ok (string= "" (escape-text "")))
  (ok (string= "plain" (escape-text "plain"))))

(deftest escape-attribute-string
  (ok (string= "&lt;a>&amp;&quot;b&quot; 'c'" (escape-attribute "<a>&\"b\" 'c'")))
  (ok (string= "" (escape-attribute ""))))

(deftest escape-to-stream
  (ok (string= "x&lt;y" (with-output-to-string (s)
                          (ok (null (escape-text "x<y" s))))))
  (ok (string= "x&quot;y" (with-output-to-string (s)
                            (ok (null (escape-attribute "x\"y" s)))))))

(deftest escape-matches-serialize
  (let ((hostile "<script>alert(\"x\" & 'y')</script>"))
    (ok (string= (escape-text hostile)
                 (serialize (make-html-document
                             :children (list (make-instance 'html-text :data hostile))))))
    (ok (string= (format nil "<a title=\"~A\"></a>" (escape-attribute hostile))
                 (serialize (make-html-document
                             :children (list (make-html-element
                                              "a" :attributes (list (cons "title" hostile))))))))))

(deftest safe-html-value
  (let ((s (safe-html "<b>hi</b>")))
    (ok (safe-html-p s))
    (ok (typep s 'html-node))
    (ok (string= "<b>hi</b>" (safe-html-string s)))
    (ok (eq s (safe-html s)) "a safe-html value is returned as is")
    (ng (safe-html-p "<b>hi</b>"))
    (ok (signals (safe-html 42) 'type-error))))

;;; 0.3.0: safe-url, a URL trusted as is (template emitters skip their scheme
;;; check for it). A plain value, not a node: it never sits in a tree.

(deftest safe-url-value
  (let ((u (safe-url "javascript:void(0)")))
    (ok (safe-url-p u))
    (ng (typep u 'html-node))
    (ng (safe-html-p u))
    (ok (string= "javascript:void(0)" (safe-url-string u)))
    (ok (eq u (safe-url u)) "a safe-url value is returned as is")
    (ng (safe-url-p "https://example.com"))
    (ng (safe-url-p (safe-html "x")))
    (ok (signals (safe-url 42) 'type-error))
    (ok (signals (safe-url (safe-html "x")) 'type-error))))

(deftest safe-html-serializes-verbatim
  (ok (string= "<p>a <b>&amp;</b> &lt;i&gt;</p>"
               (serialize (make-html-document
                           :children (list (make-html-element
                                            "p" :children (list (make-instance 'html-text :data "a ")
                                                                (safe-html "<b>&amp;</b>")
                                                                (make-instance 'html-text :data " <i>")))))))))

(deftest safe-html-not-element-text
  (ok (string= "ab" (element-text (make-html-element
                                   "p" :children (list (make-instance 'html-text :data "a")
                                                       (safe-html "<b>x</b>")
                                                       (make-instance 'html-text :data "b")))))))
