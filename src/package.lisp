(defpackage #:html-protocol
  (:use #:cl)
  (:nicknames #:stack-html)
  ;; 0.5.0: character references live in encoding-protocol. The condition is
  ;; its symbol, so handler-bind on stack-html:html-parse-issue sees it.
  (:import-from #:encoding-protocol
                #:html-parse-issue
                #:html-parse-issue-code
                #:html-parse-issue-position)
  (:export #:html-error
           #:html-parse-error
           #:html-encode-error
           #:html-error-message

           #:*html-backend*
           #:html-backend
           #:backend-parse
           #:backend-serialize
           #:parse
           #:serialize

           #:html-node
           #:html-document
           #:html-document-p
           #:html-document-children
           #:html-element
           #:html-element-p
           #:html-element-name
           #:html-element-attributes
           #:html-element-children
           #:html-element-void-p
           #:html-text
           #:html-text-p
           #:html-text-data
           #:html-comment
           #:html-comment-p
           #:html-comment-data
           #:html-doctype
           #:html-doctype-p
           #:html-doctype-name

           #:make-html-document
           #:make-html-element
           #:canonical-element-name
           #:canonical-attribute-name
           #:document-root
           #:element-attr
           #:element-text
           #:opaque-text-element-p
           #:void-element-p

           #:select
           #:escape-text
           #:escape-attribute
           #:safe-html
           #:safe-html-p
           #:safe-html-string
           #:safe-url
           #:safe-url-p
           #:safe-url-string

           ;; 0.6.0: safe values by context (template-backend-html#13)
           #:safe-in-context-p
           #:safe-markup
           #:safe-markup-p
           #:safe-attribute
           #:safe-attribute-p
           #:safe-attribute-string
           #:safe-value-string
           #:escape-markup
           #:markup-concat

           #:html-parse-issue
           #:html-parse-issue-code
           #:html-parse-issue-position
           #:decode-character-references
           #:character-reference-at
           #:named-character-reference
           #:valid-html-name-p
           #:*max-nesting-depth*))

(in-package #:html-protocol)
