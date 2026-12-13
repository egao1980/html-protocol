(in-package #:html-protocol)

;;; 0.6.0 contract stubs: safe values by context (template-backend-html#13).
;;; Brief: cl-stack docs/capabilities/html-protocol.md, "Safe values by
;;; context (0.6.0)". Tests: tests/context-test.lisp. Not implemented yet.

(defgeneric safe-in-context-p (value context)
  (:documentation "True when VALUE may be written as is at a CONTEXT position
(:text, :attribute, :url, ...). The one extension point; default NIL."))

(defun safe-markup (markup)
  (declare (ignore markup))
  (error "not implemented"))

(defun safe-markup-p (object)
  (declare (ignore object))
  (error "not implemented"))

(defun safe-attribute (string)
  (declare (ignore string))
  (error "not implemented"))

(defun safe-attribute-p (object)
  (declare (ignore object))
  (error "not implemented"))

(defun safe-attribute-string (value)
  (declare (ignore value))
  (error "not implemented"))

(defun safe-value-string (value)
  (declare (ignore value))
  (error "not implemented"))

(defun escape-markup (value)
  (declare (ignore value))
  (error "not implemented"))

(defun markup-concat (&rest parts)
  (declare (ignore parts))
  (error "not implemented"))
