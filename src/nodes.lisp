(in-package #:html-protocol)

(defparameter *void-elements*
  '("area" "base" "br" "col" "embed" "hr" "img" "input" "link" "meta"
    "param" "source" "track" "wbr"))

(defparameter *opaque-text-elements*
  '("script" "style"))

(defclass html-node () ())

(defclass html-document (html-node)
  ((children :initarg :children :accessor html-document-children :initform nil)))

(defun html-document-p (object)
  (typep object 'html-document))

(defclass html-element (html-node)
  ((name :initarg :name :accessor html-element-name :initform "")
   (attributes :initarg :attributes :accessor html-element-attributes :initform nil)
   (children :initarg :children :accessor html-element-children :initform nil)))

(defun html-element-p (object)
  (typep object 'html-element))

(defclass html-text (html-node)
  ((data :initarg :data :accessor html-text-data :initform "")))

(defun html-text-p (object)
  (typep object 'html-text))

(defclass html-comment (html-node)
  ((data :initarg :data :accessor html-comment-data :initform "")))

(defun html-comment-p (object)
  (typep object 'html-comment))

(defclass html-doctype (html-node)
  ((name :initarg :name :accessor html-doctype-name :initform "html")))

(defun html-doctype-p (object)
  (typep object 'html-doctype))

(defclass safe-html (html-node)
  ((string :initarg :string :reader safe-html-string :type string))
  (:documentation "Markup trusted as is: serializers and escaping emitters
write its string verbatim. Not text: ELEMENT-TEXT skips it."))

(defun safe-html (markup)
  "MARKUP (a string) as a SAFE-HTML value; a SAFE-HTML value is returned as is."
  (etypecase markup
    (safe-html markup)
    (string (make-instance 'safe-html :string markup))))

(defun safe-html-p (object)
  (typep object 'safe-html))

(defclass safe-url ()
  ((string :initarg :string :reader safe-url-string :type string))
  (:documentation "A URL trusted as is (0.3.0): template emitters skip their
scheme check for it (javascript:, data: ...). Still escaped as attribute text.
A plain value, not an HTML-NODE."))

(defmethod print-object ((url safe-url) stream)
  (print-unreadable-object (url stream :type t)
    (prin1 (safe-url-string url) stream)))

(defun safe-url (url)
  "URL (a string) as a SAFE-URL value; a SAFE-URL value is returned as is."
  (etypecase url
    (safe-url url)
    (string (make-instance 'safe-url :string url))))

(defun safe-url-p (object)
  (typep object 'safe-url))

(defun make-html-document (&key children)
  (make-instance 'html-document :children children))

;;; Name case. HTML names are case-insensitive and stored lowercase. SVG
;;; (and MathML's one) camelCase names are not: an HTML parser restores their
;;; case in foreign content (WHATWG HTML 13.2.6.5, "adjust SVG attributes",
;;; the SVG tag-name table, "adjust MathML attributes"), but XML readers
;;; (XHTML, an <svg> copied out to a .svg file) do not. So html-protocol
;;; keeps the spec's camelCase spelling for exactly the names in those tables,
;;; whatever case they arrive in, and lowercases every other name. None of
;;; the table names is an HTML element or attribute, so this needs no
;;; namespace context.
;;;
;;; CANONICAL-ELEMENT-NAME name     -> the SVG camelCase tag name, or NAME downcased.
;;; CANONICAL-ATTRIBUTE-NAME name   -> the SVG/MathML camelCase attribute name,
;;;                                    or NAME downcased.
;;; MAKE-HTML-ELEMENT, (SETF ELEMENT-ATTR) for a new attribute, and the plump
;;; backend's parse go through them.

(defparameter *svg-camel-case-elements*
  '("altGlyph" "altGlyphDef" "altGlyphItem" "animateColor" "animateMotion"
    "animateTransform" "clipPath" "feBlend" "feColorMatrix" "feComponentTransfer"
    "feComposite" "feConvolveMatrix" "feDiffuseLighting" "feDisplacementMap"
    "feDistantLight" "feDropShadow" "feFlood" "feFuncA" "feFuncB" "feFuncG"
    "feFuncR" "feGaussianBlur" "feImage" "feMerge" "feMergeNode" "feMorphology"
    "feOffset" "fePointLight" "feSpecularLighting" "feSpotLight" "feTile"
    "feTurbulence" "foreignObject" "glyphRef" "linearGradient" "radialGradient"
    "textPath")
  "SVG element names with uppercase letters (WHATWG HTML SVG tag-name table).")

(defparameter *svg-camel-case-attributes*
  '("attributeName" "attributeType" "baseFrequency" "baseProfile" "calcMode"
    "clipPathUnits" "diffuseConstant" "edgeMode" "filterUnits" "glyphRef"
    "gradientTransform" "gradientUnits" "kernelMatrix" "kernelUnitLength"
    "keyPoints" "keySplines" "keyTimes" "lengthAdjust" "limitingConeAngle"
    "markerHeight" "markerUnits" "markerWidth" "maskContentUnits" "maskUnits"
    "numOctaves" "pathLength" "patternContentUnits" "patternTransform"
    "patternUnits" "pointsAtX" "pointsAtY" "pointsAtZ" "preserveAlpha"
    "preserveAspectRatio" "primitiveUnits" "refX" "refY" "repeatCount"
    "repeatDur" "requiredExtensions" "requiredFeatures" "specularConstant"
    "specularExponent" "spreadMethod" "startOffset" "stdDeviation" "stitchTiles"
    "surfaceScale" "systemLanguage" "tableValues" "targetX" "targetY"
    "textLength" "viewBox" "viewTarget" "xChannelSelector" "yChannelSelector"
    "zoomAndPan"
    ;; MathML ("adjust MathML attributes")
    "definitionURL")
  "Attribute names with uppercase letters (WHATWG HTML adjust SVG / MathML attributes).")

(defun %canonical-name (name table)
  (let ((name (string name)))
    (or (find name table :test #'string-equal)
        (string-downcase name))))

(defun canonical-element-name (name)
  "NAME (a string designator) as html-protocol stores it: the SVG camelCase
spelling for a name in *SVG-CAMEL-CASE-ELEMENTS*, else lowercased."
  (%canonical-name name *svg-camel-case-elements*))

(defun canonical-attribute-name (name)
  "NAME (a string designator) as html-protocol stores it: the camelCase
spelling for a name in *SVG-CAMEL-CASE-ATTRIBUTES*, else lowercased."
  (%canonical-name name *svg-camel-case-attributes*))

;;; Names. Text and attribute values are escaped; names cannot be, so a name
;;; that would end the tag or start another attribute is refused
;;; (html-encode-error) when an element is built and when it is written.

(defun %name-char-ok-p (char)
  (let ((code (char-code char)))
    (not (or (< code #x20)
             (<= #x7F code #x9F)
             (find char " \"'<>/=")))))

(defun valid-html-name-p (name)
  "True when NAME is a non-empty string that can be written as an element or
attribute name: no whitespace, control characters, or any of \" ' < > / =."
  (and (stringp name)
       (plusp (length name))
       (every #'%name-char-ok-p name)))

(defun %check-name (name kind)
  (unless (valid-html-name-p name)
    (error 'html-encode-error
           :message (format nil "invalid ~A name ~S" kind name)))
  name)

(defun %check-attribute-names (attributes)
  (dolist (pair attributes attributes)
    (%check-name (car pair) "attribute")))

(defun make-html-element (name &key attributes children)
  "An element named (CANONICAL-ELEMENT-NAME NAME). ATTRIBUTES are kept as given.
Signals HTML-ENCODE-ERROR for a name that fails VALID-HTML-NAME-P."
  (make-instance 'html-element
                 :name (%check-name (canonical-element-name name) "element")
                 :attributes (%check-attribute-names attributes)
                 :children children))

(defun void-element-p (name)
  (and (stringp name)
       (find name *void-elements* :test #'string-equal)))

(defun html-element-void-p (element)
  (void-element-p (html-element-name element)))

(defun opaque-text-element-p (name-or-element)
  (let ((name (if (html-element-p name-or-element)
                  (html-element-name name-or-element)
                  name-or-element)))
    (and (stringp name)
         (find name *opaque-text-elements* :test #'string-equal))))

(defun document-root (document)
  "First html-element child of DOCUMENT (usually html)."
  (find-if #'html-element-p (html-document-children document)))

(defun element-attr (element name)
  (cdr (assoc name (html-element-attributes element) :test #'string-equal)))

(defun (setf element-attr) (value element name)
  (let* ((key (%check-name (canonical-attribute-name name) "attribute"))
         (cell (assoc key (html-element-attributes element) :test #'string-equal)))
    ;; Non-destructive: the alist may be shared with the caller (or a literal).
    ;; New attributes go at the end, so serialization keeps insertion order.
    (setf (html-element-attributes element)
          (if cell
              (mapcar (lambda (pair)
                        (if (eq pair cell) (cons (car pair) value) pair))
                      (html-element-attributes element))
              (append (html-element-attributes element)
                      (list (cons key value)))))
    value))

(defun %walk-html (root enter-element visit-leaf &optional leave-element)
  "Walk in document order. ENTER-ELEMENT returns NIL to skip the subtree,
or a value passed to VISIT-LEAF for direct children and to LEAVE-ELEMENT
after the last child. Documents have no enclosing tag."
  (let ((siblings (list root))
        (parent nil)
        (stack nil))
    ;; Keep tails of the original lists. A wide node costs one stack frame.
    (flet ((descend (children tag)
             (push (cons parent siblings) stack)
             (setf parent tag
                   siblings children)))
      (loop
        (cond
          (siblings
           (let ((node (pop siblings)))
             (typecase node
               (html-document (descend (html-document-children node) nil))
               (html-element
                (let ((tag (funcall enter-element node)))
                  (when tag (descend (html-element-children node) tag))))
               (t (funcall visit-leaf node parent)))))
          (stack
           (when (and parent leave-element)
             (funcall leave-element parent))
           (destructuring-bind (tag . rest) (pop stack)
             (setf parent tag
                   siblings rest)))
          (t (return)))))))

(defun element-text (node)
  "Concatenated descendant text. For script/style, include direct text only."
  (with-output-to-string (out)
    (labels ((write-text (child &optional parent)
               (declare (ignore parent))
               (when (html-text-p child)
                 (write-string (html-text-data child) out)))
             (enter (element)
               (if (opaque-text-element-p element)
                   (dolist (child (html-element-children element))
                     (write-text child))
                   t)))
      (%walk-html node #'enter #'write-text))))
