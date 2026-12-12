(in-package #:html-protocol/tests)

;;; 0.4.0: character references (#15), the WHATWG tokenizer rules.
;;; Corpora: data/entities.json (every entry) and the html5lib tokenizer
;;; tests (tests/data/html5lib, see data/NOTICE).

(defun issue-codes (thunk)
  "(values RESULT CODES): THUNK's value and the codes of the parse issues it
signalled, in order."
  (let ((codes '()))
    (handler-bind ((html-parse-issue
                     (lambda (c) (push (html-parse-issue-code c) codes))))
      (values (funcall thunk) (nreverse codes)))))

(defun data-file (name)
  (asdf:system-relative-pathname "html-protocol" name))

(defun read-json (name)
  ;; yason: jzon 1.1.4 joins surrogate pairs from \ud840 up wrongly
  (let ((json-protocol:*json-backend* (json-backend-yason:make-yason-backend)))
    (json-protocol:decode
     (uiop:read-file-string (data-file name) :external-format :utf-8))))

(defun json-key (table key)
  (gethash key table))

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

;;; Every entry of the WHATWG table.

(deftest whatwg-entities-json
  (let ((table (read-json "data/entities.json"))
        (count 0) (bad '()))
    (maphash
     (lambda (key entry)
       (incf count)
       (let* ((expected (json-key entry "characters"))
              (points (coerce (json-key entry "codepoints") 'list))
              (legacy (char/= #\; (char key (1- (length key))))))
         (multiple-value-bind (text codes)
             (issue-codes (lambda () (decode-character-references key)))
           (unless (and (string= expected text)
                        (equal points (map 'list #'char-code text))
                        (string= expected (named-character-reference (subseq key 1)))
                        (equal codes (if legacy
                                         '(:missing-semicolon-after-character-reference)
                                         '()))
                        ;; attribute mode: a legacy name before = stays
                        (or (not legacy)
                            (string= (concatenate 'string key "=")
                                     (decode-character-references
                                      (concatenate 'string key "=") :attribute t))))
             (push key bad)))))
     table)
    (ok (= 2231 count))
    (ok (null bad) (format nil "~D of ~D agree; first bad: ~S"
                           (- count (length bad)) count (first bad)))))

;;; html5lib tokenizer tests. A Data state case whose output is characters
;;; decodes in text mode; a <h a=VALUE> case decodes VALUE in attribute mode.
;;; Only the character-reference parse errors are compared.

(defun html5lib-case (test)
  "(values INPUT ATTRIBUTE-P EXPECTED CODES) for TEST, or NIL when it is
neither shape."
  (let* ((input (json-key test "input"))
         (output (coerce (json-key test "output") 'list))
         (codes (loop for e across (or (json-key test "errors") #())
                      for code = (json-key e "code")
                      when (search "character-reference" code)
                        collect (intern (string-upcase code) :keyword))))
    (cond
      ((every (lambda (token) (equal "Character" (aref token 0))) output)
       (values input nil
               (apply #'concatenate 'string
                      (mapcar (lambda (token) (aref token 1)) output))
               codes))
      ((and (= 1 (length output))
            (equal "StartTag" (aref (first output) 0))
            (eql 0 (search "<h a=" input)))
       (let* ((value (subseq input 5 (1- (length input))))
              (quoted (and (plusp (length value))
                           (member (char value 0) '(#\" #\')))))
         (values (if quoted (subseq value 1 (1- (length value))) value)
                 t
                 (json-key (aref (first output) 2) "a")
                 codes))))))

(defun check-html5lib (file)
  (let ((tests (json-key (read-json file) "tests"))
        (count 0) (bad '()))
    (loop for test across tests
          do (multiple-value-bind (input attribute-p expected codes) (html5lib-case test)
               (when input
                 (incf count)
                 (multiple-value-bind (text issues)
                     (issue-codes (lambda ()
                                    (decode-character-references input :attribute attribute-p)))
                   (unless (and (string= expected text) (equal codes issues))
                     (push (json-key test "description") bad))))))
    (values count (length tests) bad)))

(deftest-parametrize html5lib-tokenizer
    ((file) :ids ("entities" "numeric" "named")
     ("tests/data/html5lib/entities.test")
     ("tests/data/html5lib/numericEntities.test")
     ("tests/data/html5lib/namedEntities.test"))
  (multiple-value-bind (count total bad) (check-html5lib file)
    (ok (= count total) (format nil "~D of ~D cases have a known shape" count total))
    (ok (null bad) (format nil "~A: ~D of ~D agree; first bad: ~S"
                           file (- count (length bad)) count (first bad)))))
