(library (html tree)
  (export
    make-html-document html-document? html-document-children
    make-html-doctype html-doctype? html-doctype-name html-doctype-public-id
    html-doctype-system-id
    make-html-element html-element? html-element-namespace html-element-name
    html-element-attributes html-element-children
    make-html-attribute html-attribute? html-attribute-namespace html-attribute-name
    html-attribute-value
    make-html-template-contents html-template-contents? html-template-contents-children
    make-html-text html-text? html-text-data
    make-html-comment html-comment? html-comment-data
    make-html-processing-instruction html-processing-instruction?
    html-processing-instruction-target html-processing-instruction-data
    html-node?)
  (import (html read) (html tokenizer)))
