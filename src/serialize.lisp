(in-package #:html-protocol)

(defun %escape-text (string)
  (with-output-to-string (out)
    (loop for ch across string
          do (case ch
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (t (write-char ch out))))))

(defun %escape-attr (string)
  (with-output-to-string (out)
    (loop for ch across (if (stringp string) string (princ-to-string string))
          do (case ch
               (#\& (write-string "&amp;" out))
               (#\" (write-string "&quot;" out))
               (#\< (write-string "&lt;" out))
               (t (write-char ch out))))))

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

(defun %write-attrs (element stream)
  (dolist (pair (html-element-attributes element))
    (format stream " ~A=\"~A\""
            (car pair)
            (%escape-attr (cdr pair)))))

(defun %serialize-node (node stream)
  (etypecase node
    (html-document
     (dolist (child (html-document-children node))
       (%serialize-node child stream)))
    (html-doctype
     (format stream "<!DOCTYPE ~A>" (html-doctype-name node)))
    (html-comment
     (write-string "<!--" stream)
     (%write-comment-data (html-comment-data node) stream)
     (write-string "-->" stream))
    (html-text
     (write-string (%escape-text (html-text-data node)) stream))
    (html-element
     (let ((name (html-element-name node))
           (opaque (opaque-text-element-p node)))
       (write-char #\< stream)
       (write-string name stream)
       (%write-attrs node stream)
       (cond
         ((html-element-void-p node)
          (write-string ">" stream))
         (t
          (write-char #\> stream)
          (dolist (child (html-element-children node))
            (cond
              ((and opaque (html-text-p child))
               (write-string (html-text-data child) stream))
              (t
               (%serialize-node child stream))))
          (format stream "</~A>" name)))))))

(defun serialize-document (document &key stream)
  "Serialize DOCUMENT to a string, or STREAM."
  (unless (html-document-p document)
    (error 'html-encode-error :message "serialize expects an html-document"))
  (if stream
      (progn (%serialize-node document stream) stream)
      (with-output-to-string (s)
        (%serialize-node document s))))
