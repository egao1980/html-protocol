(in-package #:html-protocol)

;;; Character references (0.4.0, #15; 0.5.0, #18): thin wrappers over
;;; encoding-protocol's :html family (decode-html and friends), which holds
;;; the WHATWG tables, the tokenizer rules and the corpus tests. Parse errors
;;; are SIGNALled as HTML-PARSE-ISSUE (encoding-protocol's condition,
;;; re-exported here) and decoding goes on, as in a browser.

(defun named-character-reference (name)
  "The characters (a string) of the WHATWG named reference NAME (without
\"&\", with its \";\": \"amp;\"), or NIL.
ENCODING-PROTOCOL:HTML-NAMED-CHARACTER-REFERENCE."
  (encoding-protocol:html-named-character-reference name))

(defun character-reference-at (string start &key (end (length string)) attribute)
  "The character reference at START of STRING (the index of its \"&\"),
read by the WHATWG rules up to END: (values DECODED NEXT), or NIL when the
\"&\" is literal text. ATTRIBUTE: the attribute-value rules. Parse errors
are signalled as HTML-PARSE-ISSUE.
ENCODING-PROTOCOL:HTML-CHARACTER-REFERENCE-AT."
  (encoding-protocol:html-character-reference-at string start :end end :attribute attribute))

(defun decode-character-references (string &key (start 0) end attribute)
  "STRING from START to END with its character references decoded by the
WHATWG rules: named (the full table, legacy names without \";\"), decimal
and hex. ATTRIBUTE: the attribute-value rules. Parse errors are signalled as
HTML-PARSE-ISSUE (not an error: unhandled, decoding goes on).
ENCODING-PROTOCOL:DECODE-HTML."
  (encoding-protocol:decode-html string :start start :end end :attribute attribute))
