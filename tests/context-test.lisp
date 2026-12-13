(in-package #:html-protocol/tests)

;;; 0.6.0: safe values by context (template-backend-html#13).
;;; Brief: cl-stack docs/capabilities/html-protocol.md, "Safe values by
;;; context (0.6.0)".
;;;
;;; Parity strings frozen from markupsafe 3.0.4:
;;;   uv run --with markupsafe python -I -c '
;;;   from markupsafe import escape, Markup
;;;   for s in ["<a href=\"x\">&\x27</a>", "plain", "", "é → ✓ <", "&amp;"]:
;;;       print(repr(s), repr(str(escape(s))))
;;;   print(repr(str(Markup("<b>") + "\"&<")))
;;;   print(repr(str("\"&<" + Markup("<b>"))))
;;;   print(repr(str(Markup("").join(["a<", Markup("<i>"), "\x27"]))))'

;;; User extensions (locked decision: one GF, subclasses + methods).

(defclass trusted-title (safe-html) ()
  (:documentation "Hand-built markup the user declares safe in attributes too,
and in a user context :css."))

(defmethod safe-in-context-p ((value trusted-title) (context (eql :attribute)))
  t)

(defmethod safe-in-context-p ((value trusted-title) (context (eql :css)))
  t)

(defclass attribute-only-html (safe-html) ()
  (:documentation "A safe-html subclass narrowed to :attribute only."))

(defmethod safe-in-context-p ((value attribute-only-html) (context (eql :text)))
  nil)

(defmethod safe-in-context-p ((value attribute-only-html) (context (eql :attribute)))
  t)

(defun %attr-html (name value)
  "Serialize a document holding one empty element NAME with title=VALUE."
  (serialize (make-html-document
              :children (list (make-html-element
                               name :attributes (list (cons "title" value)))))))

;;; Version

(deftest context-version
  (ok (string= "0.6.0" (asdf:component-version (asdf:find-system "html-protocol")))))

;;; The generic function: built-in answers and the NIL default.

(deftest context-default-nil
  (dolist (value (list "<b>x</b>" "" 42 nil :text (make-html-element "b")))
    (dolist (context '(:text :attribute :url :css))
      (ng (safe-in-context-p value context)
          (format nil "~S not safe in ~S" value context)))))

(deftest context-safe-html-text-only
  (let ((v (safe-html "<b>x</b>")))
    (ok (safe-in-context-p v :text))
    (ng (safe-in-context-p v :attribute))
    (ng (safe-in-context-p v :url))
    (ng (safe-in-context-p v :css))))

(deftest context-safe-url-url-only
  (let ((v (safe-url "javascript:void(0)")))
    (ng (safe-in-context-p v :text))
    (ng (safe-in-context-p v :attribute))
    (ok (safe-in-context-p v :url))
    (ng (safe-in-context-p v :css))))

(deftest context-safe-markup-text-and-attribute
  (let ((v (safe-markup "a &amp; &#34;b&#34;")))
    (ok (safe-in-context-p v :text))
    (ok (safe-in-context-p v :attribute))
    (ng (safe-in-context-p v :url))
    (ng (safe-in-context-p v :css))))

(deftest context-safe-attribute-attribute-only
  (let ((v (safe-attribute "a &#34;b&#34;")))
    (ng (safe-in-context-p v :text))
    (ok (safe-in-context-p v :attribute))
    (ng (safe-in-context-p v :url))
    (ng (safe-in-context-p v :css))))

;;; Classes, constructors, predicates, readers.

(deftest safe-markup-value
  (let ((m (safe-markup "a &lt;b&gt; &#39;c&#39;")))
    (ok (safe-markup-p m))
    (ok (safe-html-p m) "a subclass of safe-html")
    (ok (typep m 'safe-html))
    (ok (typep m 'html-node))
    (ok (string= "a &lt;b&gt; &#39;c&#39;" (safe-html-string m)))
    (ok (eq m (safe-markup m)) "a safe-markup value is returned as is")
    (ok (eq m (safe-html m)) "safe-html returns any safe-html as is")
    (ng (safe-markup-p "x"))
    (ng (safe-markup-p (safe-html "x")) "hand-built safe-html is not safe-markup")
    (ng (safe-markup-p (safe-url "x")))
    (ok (signals (safe-markup (safe-html "<b>x</b>")) 'type-error)
        "a text-only value is never upgraded")
    (ok (signals (safe-markup (safe-url "x")) 'type-error))
    (ok (signals (safe-markup (safe-attribute "x")) 'type-error))
    (ok (signals (safe-markup 42) 'type-error))))

(deftest safe-attribute-value
  (let ((a (safe-attribute "x &#34;y&#34;")))
    (ok (safe-attribute-p a))
    (ng (typep a 'html-node) "a plain value, not a node")
    (ng (safe-html-p a))
    (ng (safe-url-p a))
    (ok (string= "x &#34;y&#34;" (safe-attribute-string a)))
    (ok (eq a (safe-attribute a)) "a safe-attribute value is returned as is")
    (ng (safe-attribute-p "x"))
    (ng (safe-attribute-p (safe-markup "x")))
    (ng (safe-attribute-p (safe-html "x")))
    (ok (signals (safe-attribute (safe-markup "x")) 'type-error))
    (ok (signals (safe-attribute (safe-html "x")) 'type-error))
    (ok (signals (safe-attribute (safe-url "x")) 'type-error))
    (ok (signals (safe-attribute 42) 'type-error))))

(deftest safe-value-string-reader
  (ok (string= "<b>" (safe-value-string (safe-html "<b>"))))
  (ok (string= "&#34;" (safe-value-string (safe-markup "&#34;"))))
  (ok (string= "a&#34;" (safe-value-string (safe-attribute "a&#34;"))))
  (ok (string= "/p?a=1&b=2" (safe-value-string (safe-url "/p?a=1&b=2"))))
  (ok (string= "<i>t</i>" (safe-value-string (make-instance 'trusted-title :string "<i>t</i>"))))
  (ok (signals (safe-value-string "plain") 'type-error))
  (ok (signals (safe-value-string 42) 'type-error)))

;;; escape-markup: markupsafe's escape.

(deftest escape-markup-parity
  (loop for (in want) in '(("<a href=\"x\">&'</a>" "&lt;a href=&#34;x&#34;&gt;&amp;&#39;&lt;/a&gt;")
                           ("plain" "plain")
                           ("" "")
                           ("é → ✓ <" "é → ✓ &lt;")
                           ("&amp;" "&amp;amp;"))
        do (let ((m (escape-markup in)))
             (ok (safe-markup-p m) (format nil "~S escapes to safe-markup" in))
             (ok (string= want (safe-html-string m)) (format nil "~S -> ~S" in want)))))

(deftest escape-markup-delegates-to-encoding-protocol
  (let ((s "<x a='1' b=\"2\">&nbsp;</x>"))
    (ok (string= (encoding-protocol:encode-html s :quotes t)
                 (safe-html-string (escape-markup s))))))

(deftest escape-markup-safe-values
  (let ((m (safe-markup "&lt;ok&gt;"))
        (h (safe-html "<b>x</b>"))
        (u (make-instance 'trusted-title :string "<i>t</i>")))
    (ok (eq m (escape-markup m)) "safe-markup returned as is")
    (ok (eq h (escape-markup h)) "text-only safe-html returned unchanged")
    (ng (safe-markup-p (escape-markup h)) "and stays text-only")
    (ok (eq u (escape-markup u)) "any value safe in :text returned as is"))
  (ok (signals (escape-markup 42) 'type-error))
  (ok (signals (escape-markup nil) 'type-error))
  (ok (signals (escape-markup (safe-url "x")) 'type-error))
  (ok (signals (escape-markup (safe-attribute "x")) 'type-error)))

;;; markup-concat: contexts both sides share.

(deftest markup-concat-parity
  (let ((r (markup-concat (safe-markup "<b>") "\"&<")))
    (ok (safe-markup-p r))
    (ok (string= "<b>&#34;&amp;&lt;" (safe-html-string r))))
  (let ((r (markup-concat "\"&<" (safe-markup "<b>"))))
    (ok (safe-markup-p r))
    (ok (string= "&#34;&amp;&lt;<b>" (safe-html-string r))))
  (let ((r (markup-concat "a<" (safe-markup "<i>") "'")))
    (ok (safe-markup-p r))
    (ok (string= "a&lt;<i>&#39;" (safe-html-string r)))))

(deftest markup-concat-text-only
  (let ((r (markup-concat (safe-html "<b>") "\"&<")))
    (ok (safe-html-p r))
    (ng (safe-markup-p r) "a text-only part keeps the result text-only")
    (ok (eq 'safe-html (class-name (class-of r))) "exactly safe-html")
    (ok (string= "<b>&#34;&amp;&lt;" (safe-html-string r))))
  (let ((r (markup-concat (safe-markup "&lt;") (safe-html "<b>") "'")))
    (ng (safe-markup-p r))
    (ok (safe-html-p r))
    (ok (string= "&lt;<b>&#39;" (safe-html-string r)))))

(deftest markup-concat-attribute-only
  (let ((r (markup-concat (safe-attribute "a&#34;") "<" (safe-markup "&amp;"))))
    (ok (safe-attribute-p r))
    (ng (safe-html-p r))
    (ok (string= "a&#34;&lt;&amp;" (safe-attribute-string r)))))

(deftest markup-concat-strings-and-empty
  (let ((r (markup-concat "a<" "'b'")))
    (ok (safe-markup-p r) "strings alone give safe-markup")
    (ok (string= "a&lt;&#39;b&#39;" (safe-html-string r))))
  (let ((r (markup-concat)))
    (ok (safe-markup-p r))
    (ok (string= "" (safe-html-string r)))))

(deftest markup-concat-errors
  (ok (signals (markup-concat (safe-html "<b>") (safe-attribute "x")) 'html-encode-error)
      "no shared context")
  (ok (signals (markup-concat "a" 42) 'type-error))
  (ok (signals (markup-concat "a" nil) 'type-error))
  (ok (signals (markup-concat (safe-url "/x") "a") 'type-error)))

;;; serialize: attribute values by context.

(deftest serialize-attribute-safe-markup-verbatim
  (ok (string= "<a title=\"a&amp;b &#34;q&#34; &lt;i&gt;\"></a>"
               (%attr-html "a" (safe-markup "a&amp;b &#34;q&#34; &lt;i&gt;"))))
  (ok (string= "<a title=\"x &#34;y&#34; &#39;z&#39;\"></a>"
               (%attr-html "a" (escape-markup "x \"y\" 'z'")))))

(deftest serialize-attribute-safe-attribute-verbatim
  (ok (string= "<a title=\"x &#34;y&#34;\"></a>"
               (%attr-html "a" (safe-attribute "x &#34;y&#34;")))))

(deftest serialize-attribute-safe-html-escaped
  (ok (string= "<a title=\"a&amp;amp;b\"></a>"
               (%attr-html "a" (safe-html "a&amp;b"))))
  (ok (string= "<a title=\"&lt;b>&quot;x&quot;&lt;/b>\"></a>"
               (%attr-html "a" (safe-html "<b>\"x\"</b>")))))

(deftest serialize-attribute-safe-url-escaped
  (ok (string= "<a title=\"/p?a=1&amp;b=2\"></a>"
               (%attr-html "a" (safe-url "/p?a=1&b=2")))))

(deftest serialize-attribute-plain-unchanged
  (ok (string= "<a title=\"&lt;b>&amp;&quot;'\"></a>"
               (%attr-html "a" "<b>&\"'"))))

(deftest serialize-safe-markup-child-verbatim
  (ok (string= "<p>a&#34;<b>&#39;</p>"
               (serialize (make-html-document
                           :children (list (make-html-element
                                            "p" :children (list (escape-markup "a\"")
                                                                (safe-html "<b>")
                                                                (safe-markup "&#39;")))))))))

;;; Extension through the GF.

(deftest extension-user-subclass
  (let ((u (make-instance 'trusted-title :string "<i>t</i>")))
    (ok (safe-html-p u))
    (ok (safe-in-context-p u :text) "inherits safe-html's :text")
    (ok (safe-in-context-p u :attribute))
    (ok (safe-in-context-p u :css) "a user context")
    (ng (safe-in-context-p u :url))
    (ok (string= "<a title=\"<i>t</i>\"></a>" (%attr-html "a" u))
        "serialize asks the GF: written as is")
    (let ((r (markup-concat u "&")))
      (ok (safe-markup-p r) "text + attribute through the GF")
      (ok (string= "<i>t</i>&amp;" (safe-html-string r))))))

(deftest extension-narrowed-subclass
  (let ((v (make-instance 'attribute-only-html :string "a&#34;")))
    (ng (safe-in-context-p v :text))
    (ok (safe-in-context-p v :attribute))
    (ok (string= "<a title=\"a&#34;\"></a>" (%attr-html "a" v)))
    (let ((r (markup-concat v "<")))
      (ok (safe-attribute-p r) "attribute only through the GF")
      (ok (string= "a&#34;&lt;" (safe-attribute-string r))))))
