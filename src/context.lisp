(in-package #:html-protocol)

;;; 0.6.0: safe values by context (template-backend-html#13).
;;; Brief: cl-stack docs/capabilities/html-protocol.md, "Safe values by
;;; context (0.6.0)". Tests: tests/context-test.lisp.

(defclass safe-markup (safe-html) ()
  (:documentation "Escaped text (quotes included): safe in :text and :attribute.
A subclass of SAFE-HTML; its string is SAFE-HTML-STRING."))

(defclass safe-attribute ()
  ((string :initarg :string :reader safe-attribute-string :type string))
  (:documentation "A string safe in a double-quoted attribute value only.
A plain value, not an HTML-NODE."))

(defmethod print-object ((value safe-attribute) stream)
  (print-unreadable-object (value stream :type t)
    (prin1 (safe-attribute-string value) stream)))

(defun safe-markup (markup)
  "MARKUP (a string the caller vouches for) as SAFE-MARKUP.
A SAFE-MARKUP comes back as is; anything else signals TYPE-ERROR."
  (etypecase markup
    (safe-markup markup)
    (string (make-instance 'safe-markup :string markup))))

(defun safe-markup-p (object)
  "True when OBJECT is a SAFE-MARKUP."
  (typep object 'safe-markup))

(defun safe-attribute (string)
  "STRING as SAFE-ATTRIBUTE. A SAFE-ATTRIBUTE comes back as is; anything
else signals TYPE-ERROR."
  (etypecase string
    (safe-attribute string)
    (string (make-instance 'safe-attribute :string string))))

(defun safe-attribute-p (object)
  "True when OBJECT is a SAFE-ATTRIBUTE."
  (typep object 'safe-attribute))

(defgeneric safe-in-context-p (value context)
  (:documentation "True when VALUE may be written as is at a CONTEXT position
(:text, :attribute, :url, ...). The one extension point; default NIL.
A value safe somewhere should subclass SAFE-HTML, SAFE-ATTRIBUTE or SAFE-URL,
so SAFE-VALUE-STRING can read it.")
  (:method (value context)
    (declare (ignore value context))
    nil))

(defmethod safe-in-context-p ((value safe-html) (context (eql :text)))
  t)

(defmethod safe-in-context-p ((value safe-markup) (context (eql :attribute)))
  t)

(defmethod safe-in-context-p ((value safe-attribute) (context (eql :attribute)))
  t)

(defmethod safe-in-context-p ((value safe-url) (context (eql :url)))
  t)

(defun safe-value-string (value)
  "The string of a SAFE-HTML (subclasses included), SAFE-ATTRIBUTE or SAFE-URL.
Anything else signals TYPE-ERROR."
  (etypecase value
    (safe-html (safe-html-string value))
    (safe-attribute (safe-attribute-string value))
    (safe-url (safe-url-string value))))

(defun escape-markup (value)
  "markupsafe's escape. A string -> SAFE-MARKUP of ENCODING-PROTOCOL:ENCODE-HTML
with :QUOTES T; a value safe in :text -> VALUE (EQ); else TYPE-ERROR."
  (cond ((stringp value)
         (safe-markup (encoding-protocol:encode-html value :quotes t)))
        ((safe-in-context-p value :text) value)
        (t (error 'type-error :datum value :expected-type '(or string safe-html)))))

(defun markup-concat (&rest parts)
  "Join PARTS: strings go through ESCAPE-MARKUP, safe values are written as
SAFE-VALUE-STRING. The result keeps the contexts (:text, :attribute) every part
is safe in: SAFE-MARKUP, SAFE-HTML or SAFE-ATTRIBUTE; none shared ->
HTML-ENCODE-ERROR. A part safe in neither signals TYPE-ERROR."
  (let ((text t) (attribute t) (strings '()))
    (dolist (part parts)
      (if (stringp part)
          (push (safe-html-string (escape-markup part)) strings)
          (let ((text-p (safe-in-context-p part :text))
                (attribute-p (safe-in-context-p part :attribute)))
            (unless (or text-p attribute-p)
              (error 'type-error :datum part
                                 :expected-type '(or string safe-html safe-attribute)))
            (setf text (and text text-p)
                  attribute (and attribute attribute-p))
            (push (safe-value-string part) strings))))
    (let ((string (with-output-to-string (out)
                    (dolist (s (nreverse strings))
                      (write-string s out)))))
      (cond ((and text attribute) (make-instance 'safe-markup :string string))
            (text (make-instance 'safe-html :string string))
            (attribute (make-instance 'safe-attribute :string string))
            (t (error 'html-encode-error
                      :message (format nil "markup-concat: ~D parts share no context"
                                       (length parts))))))))
