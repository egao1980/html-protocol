(in-package #:html-protocol/tests)

(deftest serialize-void
  (let* ((doc (make-html-document
               :children (list (make-html-element "br"))))
         (s (serialize doc)))
    (ok (search "<br>" s))
    (ng (search "</br>" s))))

(deftest serialize-escapes-text
  (let* ((doc (make-html-document
               :children (list (make-html-element "p"
                                                  :children (list (make-instance 'html-text
                                                                                 :data "a<b&c"))))))
         (s (serialize doc)))
    (ok (search "a&lt;b&amp;c" s))))

(deftest serialize-script-raw
  (let* ((doc (make-html-document
               :children (list (make-html-element "script"
                                                  :children (list (make-instance 'html-text
                                                                                 :data "a<b"))))))
         (s (serialize doc)))
    (ok (search "a<b" s))
    (ng (search "&lt;" s))))

(deftest parse-serialize-roundtrip-text
  (let* ((doc (parse "<p id=\"n\">hello</p>"))
         (again (parse (serialize doc))))
    (ok (string= "hello" (element-text (first (select again "p")))))
    (ok (string= "n" (element-attr (first (select again "#n")) "id")))))

(defun %text (data)
  (make-instance 'html-text :data data))

(defparameter *hostile* "<script>alert(\"x\" & 'y')</script>")

(defparameter *hostile-escaped*
  "&lt;script&gt;alert(\"x\" &amp; 'y')&lt;/script&gt;")

(deftest serialize-escapes-top-level-text
  (ok (string= *hostile-escaped*
               (serialize (make-html-document :children (list (%text *hostile*)))))))

(deftest serialize-escapes-fragment-text
  ;; A fragment is a document holding a node list: every text node is escaped.
  (ok (string= (concatenate 'string *hostile-escaped* "<b>" *hostile-escaped* "</b>"
                            *hostile-escaped*)
               (serialize (make-html-document
                           :children (list (%text *hostile*)
                                           (make-html-element "b" :children (list (%text *hostile*)))
                                           (%text *hostile*)))))))

(deftest serialize-escapes-nested-text
  (let* ((i (make-html-element "i" :children (list (%text *hostile*))))
         (p (make-html-element "p" :children (list i)))
         (div (make-html-element "div" :children (list p))))
    (ok (string= (concatenate 'string "<div><p><i>" *hostile-escaped* "</i></p></div>")
                 (serialize (make-html-document :children (list div)))))))

(deftest serialize-escapes-attribute-values
  (ok (string= "<a title=\"&lt;script>alert(&quot;x&quot; &amp; 'y')&lt;/script>\"></a>"
               (serialize (make-html-document
                           :children (list (make-html-element "a" :attributes (list (cons "title" *hostile*)))))))))

(deftest serialize-style-raw
  (ok (string= "<style>a > b { content: \"&\" }</style>"
               (serialize (make-html-document
                           :children (list (make-html-element
                                            "style" :children (list (%text "a > b { content: \"&\" }")))))))))

(deftest serialize-attributes-in-given-order
  (ok (string= "<a href=\"x\" id=\"y\" class=\"z\"></a>"
               (serialize (make-html-document
                           :children (list (make-html-element
                                            "a" :attributes '(("href" . "x") ("id" . "y") ("class" . "z")))))))))

(deftest setf-element-attr-appends
  (let ((a (make-html-element "a" :attributes '(("href" . "x")))))
    (setf (element-attr a "id") "y")
    (setf (element-attr a "class") "z")
    (setf (element-attr a "href") "w")
    (ok (string= "<a href=\"w\" id=\"y\" class=\"z\"></a>"
                 (serialize (make-html-document :children (list a)))))))

(deftest parse-serialize-preserves-attribute-order
  (dolist (src '("<a href=\"x\" id=\"y\" class=\"z\" title=\"t\">k</a>"
                 "<a title=\"t\" class=\"z\" id=\"y\" href=\"x\">k</a>"
                 "<div data-b=\"2\" data-a=\"1\" data-d=\"4\" data-c=\"3\" data-f=\"6\" data-e=\"5\"></div>"))
    (ok (string= src (serialize (parse src))) src)))

(deftest setf-element-attr-leaves-caller-alist-alone
  (let* ((given (list (cons "href" "x")))
         (a (make-html-element "a" :attributes given)))
    (setf (element-attr a "href") "w")
    (ok (string= "x" (cdr (first given))))
    (ok (string= "w" (element-attr a "href")))))

;;; SVG camelCase names (issue: viewBox -> viewbox)

(deftest canonical-names
  (ok (string= "viewBox" (canonical-attribute-name "viewbox")))
  (ok (string= "viewBox" (canonical-attribute-name "VIEWBOX")))
  (ok (string= "preserveAspectRatio" (canonical-attribute-name :preserveaspectratio)))
  (ok (string= "gradientUnits" (canonical-attribute-name "gradientUnits")))
  (ok (string= "class" (canonical-attribute-name "CLASS")))
  (ok (string= "data-x" (canonical-attribute-name :data-x)))
  (ok (string= "linearGradient" (canonical-element-name "LINEARGRADIENT")))
  (ok (string= "clipPath" (canonical-element-name :clippath)))
  (ok (string= "div" (canonical-element-name "DIV"))))

(defun %svg-doc ()
  (make-html-document
   :children (list (make-html-element
                    "svg"
                    :attributes '(("viewBox" . "0 0 10 10")
                                  ("preserveAspectRatio" . "xMidYMid meet"))
                    :children (list (make-html-element
                                     "lineargradient"
                                     :attributes '(("id" . "g")
                                                   ("gradientUnits" . "userSpaceOnUse"))))))))

(deftest svg-names-serialize-with-case
  (let ((s (serialize (%svg-doc))))
    (ok (string= (concatenate 'string
                              "<svg viewBox=\"0 0 10 10\" preserveAspectRatio=\"xMidYMid meet\">"
                              "<linearGradient id=\"g\" gradientUnits=\"userSpaceOnUse\"></linearGradient>"
                              "</svg>")
                 s))))

(deftest svg-names-round-trip-through-parse
  (let* ((text (serialize (%svg-doc)))
         (again (parse text)))
    (ok (string= text (serialize again)))
    (let ((svg (first (select again "svg"))))
      (ok (equal '("viewBox" "preserveAspectRatio")
                 (mapcar #'car (html-element-attributes svg))))
      (ok (string= "linearGradient" (html-element-name (first (html-element-children svg))))))
    (ok (select again "lineargradient") "select is case-insensitive"))
  ;; Lowercased input (what a lowercasing serializer wrote) is restored.
  (let ((svg (first (select (parse "<svg viewbox=\"0 0 1 1\"><lineargradient gradientunits=\"x\"></lineargradient></svg>") "svg"))))
    (ok (string= "viewBox" (car (first (html-element-attributes svg)))))
    (ok (string= "gradientUnits"
                 (car (first (html-element-attributes (first (html-element-children svg)))))))))

(deftest setf-element-attr-svg-case
  (let ((e (make-html-element "svg")))
    (setf (element-attr e "VIEWBOX") "0 0 1 1")
    (setf (element-attr e "ID") "x")
    (ok (equal '(("viewBox" . "0 0 1 1") ("id" . "x")) (html-element-attributes e)))
    (ok (string= "0 0 1 1" (element-attr e "viewbox")))))

;;; #5: comment data cannot close the comment early.

(defun %comment-doc (data)
  (make-html-document
   :children (list (make-html-element
                    "div" :children (list (make-instance 'html-comment :data data))))))

(defun %comment-body (s)
  "Text between the first <!-- and the last -->, or NIL."
  (let ((start (search "<!--" s))
        (end (search "-->" s :from-end t)))
    (and start end (subseq s (+ start 4) end))))

(deftest-parametrize serialize-comment-neutralizes
    ((data)
     ("x --> <script>alert(1)</script> <!--")
     ("x --!> <img src=x onerror=1>")
     (">")
     ("->")
     ("a<!-")
     ("a-")
     ("<!-- nested")
     ("---->"))
  (let* ((s (serialize (%comment-doc data)))
         (body (%comment-body s)))
    (ok body)
    (ng (search "--" body))
    (ng (search "<!-" body :start2 (max 0 (- (length body) 3))))
    (ng (and (plusp (length body)) (char= #\> (char body 0))))
    (ng (search "->" body :end2 (min 2 (length body))))
    ;; one comment open, one close, nothing after it but </div>
    (ok (eql (search "<!--" s) (search "<!--" s :from-end t)))
    (ok (string= "</div>" (subseq s (+ 3 (search "-->" s :from-end t)))))))

(deftest serialize-comment-plain-unchanged
  (ok (string= "<div><!-- a - b --></div>"
               (serialize (%comment-doc " a - b ")))))
