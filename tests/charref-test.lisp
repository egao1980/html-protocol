(in-package #:html-protocol/tests)

;;; 0.4.0: character references (#15), the WHATWG tokenizer rules. 0.5.0
;;; (#18): the decoder is encoding-protocol's :html family; the WHATWG table
;;; and html5lib corpora are tested there. These cases check the wrappers.

(defun issue-codes (thunk)
  "(values RESULT CODES): THUNK's value and the codes of the parse issues it
signalled, in order."
  (let ((codes '()))
    (handler-bind ((html-parse-issue
                     (lambda (c) (push (html-parse-issue-code c) codes))))
      (values (funcall thunk) (nreverse codes)))))

(deftest-parametrize decode-text
    ((input expected codes)
     ("a &amp; b" "a & b" '())
     ("&lt;&gt;&quot;&apos;" "<>\"'" '())
     ("&#65;&#x42;&#X43;" "ABC" '())
     ("&#65" "A" '(:missing-semicolon-after-character-reference))
     ("&#97a" "aa" '(:missing-semicolon-after-character-reference))
     ("&#x61g" "ag" '(:missing-semicolon-after-character-reference))
     ("&amp" "&" '(:missing-semicolon-after-character-reference))
     ("&notit;" "¬it;" '(:missing-semicolon-after-character-reference))
     ("&notin;" "∉" '())
     ("&ampx" "&x" '(:missing-semicolon-after-character-reference))
     ("&bogus;" "&bogus;" '(:unknown-named-character-reference))
     ("&bogus" "&bogus" '())
     ("?a=1&b=2" "?a=1&b=2" '())
     ("& &; &#; &#x;" "& &; &#; &#x;"
      '(:absence-of-digits-in-numeric-character-reference
        :absence-of-digits-in-numeric-character-reference))
     ("&#0;" (string (code-char #xFFFD)) '(:null-character-reference))
     ("&#x110000;" (string (code-char #xFFFD)) '(:character-reference-outside-unicode-range))
     ("&#xD800;" (string (code-char #xFFFD)) '(:surrogate-character-reference))
     ("&#x80;" (string (code-char #x20AC)) '(:control-character-reference))
     ("&#x81;" (string (code-char #x81)) '(:control-character-reference))
     ("&#13;" (string (code-char 13)) '(:control-character-reference))
     ("&#9;" (string #\Tab) '())
     ("&#xFFFF;" (string (code-char #xFFFF)) '(:noncharacter-character-reference))
     ("&#99999999999999999999;" (string (code-char #xFFFD))
      '(:character-reference-outside-unicode-range))
     ("&#x20000;" (string (code-char #x20000)) '())
     ("&NotNestedLessLess;" (coerce (list (code-char 10913) (code-char 824)) 'string) '())
     ("&" "&" '())
     ("" "" '()))
  (multiple-value-bind (result issues)
      (issue-codes (lambda () (decode-character-references input)))
    (ok (string= expected result) input)
    (ok (equal codes issues) input)))

(deftest-parametrize decode-attribute
    ((input expected codes)
     ("&amp;" "&" '())
     ("&ampx" "&ampx" '())
     ("&amp=" "&amp=" '())
     ("&not=" "&not=" '())
     ("&lang=" "&lang=" '())
     ("&noti;" "&noti;" '())
     ("&amp " "& " '(:missing-semicolon-after-character-reference))
     ("&amp" "&" '(:missing-semicolon-after-character-reference))
     ("/q?a=1&copy=2" "/q?a=1&copy=2" '())
     ("&#58x" ":x" '(:missing-semicolon-after-character-reference)))
  (multiple-value-bind (result issues)
      (issue-codes (lambda () (decode-character-references input :attribute t)))
    (ok (string= expected result) input)
    (ok (equal codes issues) input)))

(deftest decode-bounds
  (ok (string= "<" (decode-character-references "x&lt;y" :start 1 :end 5)))
  (ok (string= "&l" (decode-character-references "&lt;" :end 2)))
  (ok (signals (decode-character-references 42) 'type-error)))

(deftest character-reference-at-values
  (ok (equal '("<" 4) (multiple-value-list (character-reference-at "&lt;x" 0))))
  (ok (equal '("&" 7) (multiple-value-list (character-reference-at "a &amp;" 2))))
  (ok (equal '("A" 4) (multiple-value-list (character-reference-at "&#65x" 0))))
  (ok (null (character-reference-at "&bogus;" 0)))
  (ok (null (character-reference-at "&ampx" 0 :attribute t)))
  (ok (null (character-reference-at "a" 0)))
  (ok (null (character-reference-at "&" 0))))

(deftest parse-issue-condition
  (let ((c (handler-case (progn (decode-character-references "ab&#0;") nil)
             (html-parse-issue (c) c))))
    (ok c)
    (ng (typep c 'error) "an issue is not an error: unhandled, decoding goes on")
    (ok (eq :null-character-reference (html-parse-issue-code c)))
    (ok (eql 2 (html-parse-issue-position c)))
    (ok (search "null-character-reference" (princ-to-string c)))))

(deftest named-character-reference-lookup
  (ok (string= "&" (named-character-reference "amp;")))
  (ok (string= "&" (named-character-reference "amp")))
  (ok (null (named-character-reference "lang")))
  (ok (string= "⟨" (named-character-reference "lang;"))))

(deftest parse-issue-is-encoding-protocol-condition
  (ok (eq 'html-protocol:html-parse-issue 'encoding-protocol:html-parse-issue))
  (ok (eq :missing-semicolon-after-character-reference
          (handler-case (progn (encoding-protocol:decode "&amp" :encoding :html) nil)
            (html-protocol:html-parse-issue (c) (html-parse-issue-code c))))
      "handler-bind on stack-html:html-parse-issue sees encoding-protocol's decoder"))

;;; html5lib tokenizer tests. A Data state case whose output is characters
;;; decodes in text mode; a <h a=VALUE> case decodes VALUE in attribute mode.
