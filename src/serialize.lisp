(in-package #:html-protocol)

(defun escape-text (string &optional stream)
  "STRING with & < > written as character references, for text content.
With STREAM: write there and return NIL; else return a new string.
ENCODING-PROTOCOL:ENCODE-HTML."
  (encoding-protocol:encode-html string :stream stream))

(defun %escape-text (string &optional stream)
  (escape-text string stream))

(defun escape-attribute (string &optional stream)
  "STRING with & \" < written as character references, for a double-quoted
attribute value. With STREAM: write there and return NIL; else return a new
string. ENCODING-PROTOCOL:ENCODE-HTML with :ATTRIBUTE T."
  (encoding-protocol:encode-html string :attribute t :stream stream))

(defun %escape-attr (string)
  (escape-attribute (if (stringp string) string (princ-to-string string))))

;;; Comment data. WHATWG HTML 13.1.6: comment text must not start with ">"
;;; or "->", contain "<!--", "-->" or "--!>", or end with "<!-". Data that
;;; breaks a rule would end the comment early and turn the rest into live
;;; markup, so the serializer writes it in a safe form:
;;;   - a space goes between any two adjacent dashes ("--" -> "- -"),
;;;     which covers "<!--", "-->" and "--!>";
;;;   - a leading ">" or "->" gets a space in front;
;;;   - a trailing "-" gets a space after (covers "<!-" and a dash that
;;;     would run into the closing "-->").
;;; Data with no "--", no leading ">" or "->" and no trailing "-" is
;;; written unchanged.

(defun %write-comment-data (data stream)
  (let ((data (if (stringp data) data (princ-to-string data)))
        (prev nil))
    (when (and (plusp (length data))
               (or (char= #\> (char data 0))
                   (and (>= (length data) 2)
                        (string= "->" data :end2 2))))
      (write-char #\Space stream))
    (loop for ch across data
          do (when (and (char= ch #\-) (eql prev #\-))
               (write-char #\Space stream))
             (write-char ch stream)
             (setf prev ch))
    (when (eql prev #\-)
      (write-char #\Space stream))))

(defun %write-attr-value (value stream)
  "Write attribute VALUE: as is when SAFE-IN-CONTEXT-P :attribute; a safe value
not safe there has its string escaped; anything else as before."
  (cond ((safe-in-context-p value :attribute)
         (write-string (safe-value-string value) stream))
        ((typep value '(or safe-html safe-attribute safe-url))
         (escape-attribute (safe-value-string value) stream))
        (t (write-string (%escape-attr value) stream))))

(defun %write-attrs (element stream)
  (dolist (pair (html-element-attributes element))
    (write-char #\Space stream)
    (write-string (%check-name (car pair) "attribute") stream)
    (write-string "=\"" stream)
    (%write-attr-value (cdr pair) stream)
    (write-char #\" stream)))

;;; Doctype. The name slot also holds a legacy doctype's public and system
;;; ids (spaces and quotes), so only what ends the doctype early is refused.

(defun %check-doctype-name (name)
  (unless (and (stringp name)
               (notany (lambda (c) (or (find c "<>") (char= c (code-char 0))))
                       name))
    (error 'html-encode-error
           :message (format nil "invalid doctype name ~S" name)))
  name)

;;; Raw text. The text of script / style is written as is, so text that
;;; would end the element early cannot be written: "</" + its name (any
;;; case), and in script "<!--" followed later by "<script", which puts the
;;; tokenizer in the double-escaped state where "</script>" no longer ends
;;; the element. Checked on the joined text of all text children.

(defun %check-opaque-text (name children)
  (let ((text (with-output-to-string (out)
                (dolist (child children)
                  (when (html-text-p child)
                    (write-string (html-text-data child) out))))))
    (when (or (search (concatenate 'string "</" name) text :test #'char-equal)
              (and (string-equal name "script")
                   (let ((open (search "<!--" text)))
                     (and open (search "<script" text :start2 open
                                                      :test #'char-equal)))))
      (error 'html-encode-error
             :message (format nil "~A text would end the element early: ~S"
                              name text)))))

(defun %write-start-tag (element stream)
  "Write the start tag and return the name to close, or NIL for a void element."
  (let ((name (%check-name (html-element-name element) "element")))
    (when (opaque-text-element-p name)
      (%check-opaque-text name (html-element-children element)))
    (write-char #\< stream)
    (write-string name stream)
    (%write-attrs element stream)
    (write-char #\> stream)
    (unless (html-element-void-p element) name)))

(defun %serialize-node (node stream)
  (flet ((start (element)
           (%write-start-tag element stream))
         (end (name)
           (write-string "</" stream)
           (write-string name stream)
           (write-char #\> stream))
         (write-leaf (leaf parent)
           (etypecase leaf
             (html-doctype
              (format stream "<!DOCTYPE ~A>" (%check-doctype-name (html-doctype-name leaf))))
             (html-comment
              (write-string "<!--" stream)
              (%write-comment-data (html-comment-data leaf) stream)
              (write-string "-->" stream))
             (html-text
              (if (opaque-text-element-p parent)
                  (write-string (html-text-data leaf) stream)
                  (%escape-text (html-text-data leaf) stream)))
             (safe-html
              (write-string (safe-html-string leaf) stream)))))
    (%walk-html node #'start #'write-leaf #'end)))

(defun serialize-document (document &key stream)
  "Serialize DOCUMENT to a string, or STREAM."
  (unless (html-document-p document)
    (error 'html-encode-error :message "serialize expects an html-document"))
  (if stream
      (progn (%serialize-node document stream) stream)
      (with-output-to-string (s)
        (%serialize-node document s))))
