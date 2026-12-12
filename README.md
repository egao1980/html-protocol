# html-protocol

Lenient **HTML** parse / serialize / query for [cl-stack](https://github.com/egao1980/cl-stack). Not XML Infoset — that is [`xml-protocol`](https://github.com/egao1980/xml-protocol).

| System | Role | OCI |
|--------|------|-----|
| `html-protocol` (`stack-html`) | CLOS nodes, `parse` / `serialize`, tiny CSS `select`, `escape-text` / `escape-attribute`, `safe-html`, `safe-url` | **0.3.0** |
| `html-backend-plump` | Default — [plump](https://shinmera.com/docs/plump/) | **0.1.3** |

**CSS/JS stay opaque text.** `<style>` / `<script>` / `style=` / `href` / `src` are not interpreted. No cascade, no VM. `select` is a tree match (`tag`, `#id`, `.class`, descendant, `>`).

**Serialize escapes by construction.** Every text node is written with `&` `<` `>` escaped, at any depth (document-level text and fragments included); only the text children of `<script>` / `<style>` are written raw. Attribute values escape `&` `"` `<`. Attributes print in the order given to `make-html-element` or parsed; `(setf element-attr)` replaces in place or appends. Comment data is written so it cannot close the comment early: a space goes between adjacent dashes, before a leading `>` or `->`, and after a trailing `-` (data without those is unchanged).

**Escaping and safe markup (0.2.0).** `(escape-text s [stream])` escapes `&` `<` `>`; `(escape-attribute s [stream])` escapes `&` `"` `<` (the serializer's own rules). With a stream they write there and return `nil`. `(safe-html "<b>x</b>")` marks markup as trusted: a `safe-html` value is an `html-node`, so it can sit in an element's children, and `serialize` writes its string verbatim. `element-text` skips it. Template emitters (template-backend-html) and canvas-protocol share it.

**Trusted URLs (0.3.0).** `(safe-url "javascript:void(0)")` marks a URL as trusted: template-backend-html skips its scheme check (`javascript:`, `data:` ...) for a `safe-url` value. It is still escaped as attribute text. A plain value, not an `html-node`. `safe-url-p`, `safe-url-string`.

```lisp
(stack-html:escape-text "a<b")            ; "a&lt;b"
(stack-html:safe-html-string (stack-html:safe-html "<em>ok</em>"))
```

**Parse drops empty text nodes**, so `<script src="x.js"></script>` has no children.

```lisp
(asdf:load-system "html-backend-plump")

(let* ((doc (stack-html:parse "<div class='x'><p>hi</p></div>"))
       (p (first (stack-html:select doc "div.x p"))))
  (stack-html:element-text p)           ; "hi"
  (stack-html:serialize doc))
```

## License

MIT — see [LICENSE](LICENSE). Plump is zlib.
