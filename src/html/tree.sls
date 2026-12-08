(library (html tree)
  (export
    ;; Document
    make-html-document html-document? html-document-children
    make-html-doctype html-doctype? html-doctype-name html-doctype-public-id
    html-doctype-system-id
    ;; Elements
    make-html-element html-element? html-element-namespace html-element-name
    html-element-attributes html-element-children
    make-html-attribute html-attribute? html-attribute-namespace html-attribute-name
    html-attribute-value
    make-html-template-contents html-template-contents? html-template-contents-children
    ;; Character data
    make-html-text html-text? html-text-data
    make-html-comment html-comment? html-comment-data
    make-html-processing-instruction html-processing-instruction?
    html-processing-instruction-target html-processing-instruction-data
    ;; Any node an element holds
    html-node?)
  (import (chezscheme)
    (only (html nodes) make-document html-document? html-document-children
      make-doctype html-doctype? html-doctype-name html-doctype-public-id html-doctype-system-id
      make-element html-element? html-element-namespace html-element-name
      html-element-attributes html-element-children
      make-template-contents html-template-contents? html-template-contents-children
      make-text html-text? html-text-data make-comment html-comment? html-comment-data
      make-processing-instruction html-processing-instruction?
      html-processing-instruction-target html-processing-instruction-data))

  (define (check who ok? value what)
    (unless (ok? value) (assertion-violationf who "~s is not ~a" value what)))

  (define (check-list who ok? items what)
    (unless (and (list? items) (for-all ok? items))
      (assertion-violationf who "~s is not a list of ~a" items what)))

  (define (optional-string? x) (or (not x) (string? x)))

  (define (element-namespace? x) (memq x '(html svg mathml)))

  (define (attribute-namespace? x) (memq x '(#f xlink xml xmlns)))

  (define (make-html-document children)
    (check-list 'make-html-document
      (lambda (x) (or (html-node? x) (html-doctype? x))) children
      "nodes and doctypes")
    (make-document children))

  ;; A missing identifier is #f, which the standard tells apart from "".
  (define (make-html-doctype name public-id system-id)
    (check 'make-html-doctype string? name "a string")
    (check 'make-html-doctype optional-string? public-id "a string or #f")
    (check 'make-html-doctype optional-string? system-id "a string or #f")
    (make-doctype #f #f #f name public-id system-id))

  (define (make-html-element namespace name attributes children)
    (check 'make-html-element element-namespace? namespace "html, svg or mathml")
    (check 'make-html-element string? name "a string")
    (check-list 'make-html-element html-attribute? attributes "attributes")
    (check-list 'make-html-element html-node? children "nodes")
    (make-element #f #f #f #f #f namespace name attributes children 0 #f))

  (define-record-type html-attribute
    (sealed #t)
    (fields namespace name value)
    (protocol
      (lambda (new)
        (lambda (namespace name value)
          (check 'make-html-attribute attribute-namespace? namespace "#f, xlink, xml or xmlns")
          (check 'make-html-attribute string? name "a string")
          (check 'make-html-attribute string? value "a string")
          (new namespace name value)))))

  ;; An HTML template element holds its contents in one of these, its only
  ;; child, so that code walking the children of elements passes over the
  ;; contents, which browsers do not render.
  (define (make-html-template-contents children)
    (check-list 'make-html-template-contents html-node? children "nodes")
    (make-template-contents #f #f #f #f #f children #f))

  (define (make-html-text data)
    (check 'make-html-text string? data "a string")
    (make-text #f #f #f data))

  (define (make-html-comment data)
    (check 'make-html-comment string? data "a string")
    (make-comment #f #f #f data))

  (define (make-html-processing-instruction target data)
    (check 'make-html-processing-instruction string? target "a string")
    (check 'make-html-processing-instruction string? data "a string")
    (make-processing-instruction #f #f #f target data))

  (define (html-node? x)
    (or (html-element? x) (html-text? x) (html-comment? x) (html-processing-instruction? x)
        (html-template-contents? x))))
