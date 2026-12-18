(in-package #:html-protocol/tests)

;;; 2026-12-17 review fixes (egao1980/cl-stack#892): html-protocol#23-#28.

(defun %el (name &rest children)
  (make-html-element name :children children))

(defun %doc (&rest children)
  (make-html-document :children children))

(defun %raw-element (name &key attributes children)
  "An element built without MAKE-HTML-ELEMENT's checks, as a caller that
sets slots itself would."
  (make-instance 'html-element :name name :attributes attributes
                               :children children))

;;; #23: names are checked.

(deftest-parametrize serialize-refuses-bad-attribute-name
    ((name)
     ("x onmouseover=alert(1) y")
     ("a\"><script>alert(1)</script>")
     ("a b")
     ("a>b")
     ("a=b")
     ("a/b")
     ("a'b")
     ("a<b")
     (""))
  (ok (signals (make-html-element "p" :attributes (list (cons name "v")))
               'html-encode-error))
  (ok (signals (setf (element-attr (make-html-element "p") name) "v")
               'html-encode-error))
  (ok (signals (serialize (%doc (%raw-element "p" :attributes (list (cons name "v")))))
               'html-encode-error)))

(deftest-parametrize serialize-refuses-bad-element-name
    ((name)
     ("img src=x onerror=alert(1)")
     ("a>b")
     ("a=b")
     ("a/b")
     (""))
  (ok (signals (make-html-element name) 'html-encode-error))
  (ok (signals (serialize (%doc (%raw-element name))) 'html-encode-error)))

(deftest serialize-refuses-bad-doctype-name
  (ok (signals (serialize (%doc (make-instance 'html-doctype
                                               :name "html><script>alert(1)</script")))
               'html-encode-error))
  ;; A legacy doctype keeps its public and system ids.
  (let ((legacy "html PUBLIC \"-//W3C//DTD HTML 4.01//EN\""))
    (ok (search legacy (serialize (%doc (make-instance 'html-doctype :name legacy)))))))

(deftest valid-names-still-serialize
  (ok (valid-html-name-p "data-x"))
  (ng (valid-html-name-p "a b"))
  (let ((s (serialize (%doc (make-html-element "x:y" :attributes '(("data-x" . "1")
                                                                    ("viewBox" . "0 0 1 1")
                                                                    ("xlink:href" . "#a")))))))
    (ok (string= "<x:y data-x=\"1\" viewBox=\"0 0 1 1\" xlink:href=\"#a\"></x:y>" s))))

;;; #24: script / style text that would end the element early.

(deftest-parametrize serialize-refuses-opaque-end-tag
    ((name text)
     ("style" "a{}</style><script>alert(1)</script>")
     ("script" "var s='</script><img src=x onerror=alert(1)>';")
     ("script" "x</SCRIPT >")
     ("style" "</style")
     ("script" "<!--<script>"))
  (ok (signals (serialize (%doc (%el name (make-instance 'html-text :data text))))
               'html-encode-error)))

(deftest serialize-refuses-opaque-end-tag-split-over-text-nodes
  (ok (signals (serialize (%doc (%el "style"
                                     (make-instance 'html-text :data "a</sty")
                                     (make-instance 'html-text :data "le>b"))))
               'html-encode-error)))

(deftest serialize-opaque-plain-text-unchanged
  (ok (string= "<script><!-- old --> if (a<b) x='</p>';</script>"
               (serialize (%doc (%el "script" (make-instance 'html-text
                                                             :data "<!-- old --> if (a<b) x='</p>';"))))))
  (ok (string= "<style>a>b{}</style>"
               (serialize (%doc (%el "style" (make-instance 'html-text :data "a>b{}")))))))

;;; #25: nesting depth.

(defun %rep (string n)
  (with-output-to-string (out)
    (dotimes (i n) (write-string string out))))

(deftest parse-deep-nesting-signals-parse-error
  (ok (signals (parse (%rep "<div>" 100000)) 'html-parse-error))
  (ok (signals (parse (%rep "<div>" (1+ *max-nesting-depth*))) 'html-parse-error))
  (ok (html-document-p (parse (%rep "<div>" *max-nesting-depth*))))
  (let ((*max-nesting-depth* 1000))
    (ok (html-document-p (parse (%rep "<div>" 1000))))))

;;; #26: select is linear in the tree per compound.

(defun %nested-divs (n &optional inner)
  (dotimes (i n)
    (setf inner (make-html-element "div" :children (and inner (list inner)))))
  (%doc inner))

(deftest deep-built-tree
  (let* ((depth 100000)
         (doc (%nested-divs depth (make-instance 'html-text :data "x&y")))
         (markup (serialize doc)))
    (ok (string= "x&y" (element-text doc)))
    (ok (string= markup (concatenate 'string (%rep "<div>" depth)
                                     "x&amp;y" (%rep "</div>" depth))))))

(deftest tree-walk-preserves-sibling-order
  (flet ((txt (data) (make-instance 'html-text :data data)))
    (let ((doc (%doc (txt "a") (%el "div" (%el "br" (txt "b"))
                                    (%el "script" (txt "<") (%el "i" (txt "&"))))
                     (txt ">"))))
      (ok (string= "ab<>" (element-text doc)))
      (ok (string= "a<div><br><script><<i>&amp;</i></script></div>&gt;"
                   (serialize doc))))))

(deftest select-descendant-chain-is-linear
  (let* ((doc (%nested-divs 2000))
         (start (get-internal-real-time))
         (hits (select doc "div div div div"))
         (seconds (/ (- (get-internal-real-time) start)
                     internal-time-units-per-second)))
    (ok (= 1997 (length hits)))
    (ok (< seconds 1))
    ;; document order, no duplicates
    (ok (= 1997 (length (remove-duplicates hits :test #'eq))))))

(deftest select-order-and-child-combinator
  (let ((doc (parse "<div id=a><p id=b><span id=c></span></p><span id=d></span></div><span id=e></span>")))
    (ok (equal '("c" "d" "e") (mapcar (lambda (e) (element-attr e "id")) (select doc "span"))))
    (ok (equal '("c" "d") (mapcar (lambda (e) (element-attr e "id")) (select doc "div span"))))
    (ok (equal '("d") (mapcar (lambda (e) (element-attr e "id")) (select doc "div > span"))))
    (ok (equal '("c") (mapcar (lambda (e) (element-attr e "id")) (select doc "div > p > span"))))
    (ok (equal '("c") (mapcar (lambda (e) (element-attr e "id")) (select doc "div p span"))))
    (ok (null (select doc "p > div")))))

;;; #27: stray end tags, a slash after the tag name.

(deftest-parametrize parse-stray-end-tags-dropped
    ((html expected)
     ("x</p>y" "xy")
     ("a</br>b<i>c</i>" "ab<i>c</i>")
     ("<div>a</span>b</div>" "<div>ab</div>"))
  (ok (string= expected (serialize (parse html)))))

(deftest parse-slash-after-tag-name
  (let ((img (first (select (parse "<img/src=x>") "img"))))
    (ok img)
    (ok (equal "x" (and img (element-attr img "src")))))
  (let ((a (first (select (parse "<a/href=u>t</a>") "a"))))
    (ok a)
    (ok (equal "u" (and a (element-attr a "href"))))
    (ok (equal "t" (and a (element-text a))))))

;;; #28: a repeated attribute keeps its first value.

(deftest parse-duplicate-attribute-keeps-first
  (let ((a (first (select (parse "<a href=a href=b>x</a>") "a"))))
    (ok (equal "a" (element-attr a "href"))))
  (let ((a (first (select (parse "<a x=1 href=\"javascript:alert(1)\" X=2 href=\"https://ok\">x</a>") "a"))))
    (ok (equal '(("x" . "1") ("href" . "javascript:alert(1)"))
               (html-element-attributes a)))))

(deftest parse-drops-attributes-with-unserializable-names
  (let ((p (first (select (parse "<p a\"b=1 c=2 e<f=3>x</p>") "p"))))
    (ok (equal '(("c" . "2")) (html-element-attributes p)))))
