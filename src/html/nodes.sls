(library (html nodes)
  (export
    linked? linked-parent linked-parent-set! linked-previous linked-previous-set!
    linked-next linked-next-set!
    container? node-first node-first-set! node-last node-last-set!
    make-element html-element? html-element-namespace html-element-name
    html-element-attributes html-element-attributes-set! html-element-children
    html-element-children-set! node-flags node-flags-set! atom-shift node-atom node-contents
    node-contents-set!
    make-template-contents html-template-contents? html-template-contents-children
    html-template-contents-children-set! contents-template
    make-document-node document-node?
    make-text html-text? html-text-data html-text-data-set!
    make-comment html-comment? html-comment-data
    make-processing-instruction html-processing-instruction?
    html-processing-instruction-target html-processing-instruction-data
    make-doctype html-doctype? html-doctype-name html-doctype-public-id html-doctype-system-id
    make-document html-document? html-document-children)
  (import (chezscheme))

  ;; The tree builder moves nodes (the adoption agency, foster parenting), so
  ;; it links each node to its parent and siblings and each parent to its
  ;; first and last child. The records it builds are the tree it returns:
  ;; the collector copies every object that survives, so one record per node
  ;; costs less than a builder node and a separate node of the tree. The
  ;; builder clears the links of the nodes it has finished, so that keeping
  ;; one node does not keep the whole tree.
  (define-record-type linked
    (fields (mutable parent) (mutable previous) (mutable next)))

  (define-record-type container
    (parent linked)
    (fields (mutable first node-first node-first-set!) (mutable last node-last node-last-set!)))

  ;; flags holds, from bit atom-shift up, the atom of the element's start
  ;; tag name: a field of its own would make every element two words
  ;; longer, as records take an even number of words. contents is a
  ;; template element's contents.
  (define-record-type (html-element make-element html-element?)
    (parent container)
    (sealed #t)
    (fields (immutable namespace html-element-namespace)
      (immutable name html-element-name)
      (mutable attributes html-element-attributes html-element-attributes-set!)
      (mutable children html-element-children html-element-children-set!)
      (mutable flags node-flags node-flags-set!)
      (mutable contents node-contents node-contents-set!)))

  (define atom-shift 20)

  (define (node-atom element)
    (fxsrl (node-flags element) atom-shift))

  (define-record-type (html-template-contents make-template-contents html-template-contents?)
    (parent container)
    (sealed #t)
    (fields (mutable children html-template-contents-children
              html-template-contents-children-set!)
      (immutable template contents-template)))

  (define-record-type document-node
    (parent container)
    (sealed #t))

  ;; While the builder works, a text node's data can be a list of strings,
  ;; newest first.
  (define-record-type (html-text make-text html-text?)
    (parent linked)
    (sealed #t)
    (fields (mutable data html-text-data html-text-data-set!)))

  (define-record-type (html-comment make-comment html-comment?)
    (parent linked)
    (sealed #t)
    (fields (immutable data html-comment-data)))

  (define-record-type (html-processing-instruction make-processing-instruction
                        html-processing-instruction?)
    (parent linked)
    (sealed #t)
    (fields (immutable target html-processing-instruction-target)
      (immutable data html-processing-instruction-data)))

  (define-record-type (html-doctype make-doctype html-doctype?)
    (parent linked)
    (sealed #t)
    (fields (immutable name html-doctype-name) (immutable public-id html-doctype-public-id)
      (immutable system-id html-doctype-system-id)))

  (define-record-type (html-document make-document html-document?)
    (sealed #t)
    (fields (immutable children html-document-children))))
