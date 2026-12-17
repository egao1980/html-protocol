# html-protocol

Lenient **HTML** parse / serialize / query for [cl-stack](https://github.com/egao1980/cl-stack). Not XML Infoset — that is [`xml-protocol`](https://github.com/egao1980/xml-protocol).

| System | Role | OCI |
|--------|------|-----|
| `html-protocol` (`stack-html`) | CLOS nodes, `parse` / `serialize`, tiny CSS `select`, `escape-text` / `escape-attribute`, `safe-html`, `safe-url`, `safe-markup`, `safe-attribute`, `safe-in-context-p`, `escape-markup`, `markup-concat`, `decode-character-references`, `valid-html-name-p`, `*max-nesting-depth*` | **0.7.0** |
| `html-backend-plump` | Default — [plump](https://shinmera.com/docs/plump/) | **0.2.0** |

**CSS/JS stay opaque text.** `<style>` / `<script>` / `style=` / `href` / `src` are not interpreted. No cascade, no VM. `select` is a tree match (`tag`, `#id`, `.class`, descendant, `>`), one pass over the tree per compound, results in document order.

**Serialize escapes by construction.** Every text node is written with `&` `<` `>` escaped, at any depth (document-level text and fragments included); only the text children of `<script>` / `<style>` are written raw. Attribute values escape `&` `"` `<`. Attributes print in the order given to `make-html-element` or parsed; `(setf element-attr)` replaces in place or appends. Comment data is written so it cannot close the comment early: a space goes between adjacent dashes, before a leading `>` or `->`, and after a trailing `-` (data without those is unchanged).

**Names and raw text are checked (0.7.0).** Names cannot be escaped, so an element or attribute name that fails `(valid-html-name-p name)` (empty, whitespace, control characters, `"` `'` `<` `>` `/` `=`) signals `html-encode-error` in `make-html-element`, `(setf element-attr)` and `serialize`. A doctype name may not hold `<` `>` or NUL. `<script>` / `<style>` text that holds `</` + the element's name (any case), or in a script `<!--` followed by `<script`, signals `html-encode-error`: written raw, it would end the element early.

**Escaping and safe markup (0.2.0).** `(escape-text s [stream])` escapes `&` `<` `>`; `(escape-attribute s [stream])` escapes `&` `"` `<` (the serializer's own rules). With a stream they write there and return `nil`. `(safe-html "<b>x</b>")` marks markup as trusted: a `safe-html` value is an `html-node`, so it can sit in an element's children, and `serialize` writes its string verbatim. `element-text` skips it. Template emitters (template-backend-html) and canvas-protocol share it.

**Trusted URLs (0.3.0).** `(safe-url "javascript:void(0)")` marks a URL as trusted: template-backend-html skips its scheme check (`javascript:`, `data:` ...) for a `safe-url` value. It is still escaped as attribute text. A plain value, not an `html-node`. `safe-url-p`, `safe-url-string`.

```lisp
(stack-html:escape-text "a<b")            ; "a&lt;b"
(stack-html:safe-html-string (stack-html:safe-html "<em>ok</em>"))
```

**Safe values by context (0.6.0).** A safe value says where it may be written as is: `(safe-in-context-p value context)` (contexts `:text`, `:attribute`, `:url`; default `nil`) is the one extension point. `safe-html` is `:text` only, `safe-markup` (a `safe-html` subclass) is `:text` and `:attribute`, `safe-attribute` is `:attribute` only, `safe-url` is `:url` only. `serialize` writes an attribute value as is when the GF says `:attribute`; any other safe value has its string escaped. `(escape-markup s)` is markupsafe's `escape` (encoding-protocol `encode-html :quotes t`); `(markup-concat &rest parts)` joins strings and safe values and keeps the contexts all parts share. `safe-value-string` reads any safe value's string. Extend with a subclass plus a `safe-in-context-p` method.

```lisp
(stack-html:escape-markup "<a href=\"x\">")                ; safe-markup "&lt;a href=&#34;x&#34;&gt;"
(stack-html:markup-concat (stack-html:safe-markup "<b>") "\"&") ; safe-markup "<b>&#34;&amp;"
```

**Character references (0.4.0).** `(decode-character-references s &key attribute start end)` decodes named (the full WHATWG table, legacy names without `;`), decimal and hex references by the WHATWG tokenizer rules. `:attribute t` applies the attribute-value rule: a legacy name followed by `=` or an alphanumeric stays as written (`?a=1&copy=2`). Parse errors are signalled as `html-parse-issue` (a condition, not an error: unhandled, decoding goes on; `html-parse-issue-code` is the spec code as a keyword). `(character-reference-at s i)` reads one reference at the `&` at `i`: `(values decoded next)` or `nil`. `(named-character-reference "amp;")` looks up the table.

```lisp
(stack-html:decode-character-references "a &amp; b &#x3C; &notin;")   ; "a & b < ∉"
(stack-html:decode-character-references "?a=1&copy=2" :attribute t) ; unchanged
```

Since 0.5.0 these functions, `escape-text` and `escape-attribute` are thin wrappers over [encoding-protocol](https://github.com/egao1980/encoding-protocol)'s `:html` / `:html-attribute` family (`decode-html`, `encode-html`, `html-character-reference-at`, `html-named-character-reference`). `html-parse-issue` and its readers are encoding-protocol's symbols, re-exported, so a handler on `stack-html:html-parse-issue` sees issues from either API. The WHATWG table, the html5lib corpora and their tests live there.

**Parse drops empty text nodes**, so `<script src="x.js"></script>` has no children.

**Parse limits and WHATWG fixes (0.7.0, plump backend 0.2.0).** Nesting deeper than `*max-nesting-depth*` (default 512) signals `html-parse-error`. A repeated attribute keeps its first value. An end tag with no open element is dropped, and a `/` after a tag name reads as whitespace (`<img/src=x>` is an `img`). Attributes whose names cannot be serialized (a quote or `<` in them) are dropped.

```lisp
(asdf:load-system "html-backend-plump")

(let* ((doc (stack-html:parse "<div class='x'><p>hi</p></div>"))
       (p (first (stack-html:select doc "div.x p"))))
  (stack-html:element-text p)           ; "hi"
  (stack-html:serialize doc))
```

## License

MIT — see [LICENSE](LICENSE). Plump is zlib.
