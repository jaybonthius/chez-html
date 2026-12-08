#!chezscheme
(library (html read)
  (export
    read-html read-html-fragment
    html-read-option html-read-options
    &html-nesting-limit make-html-nesting-limit-condition html-nesting-limit-condition?
    html-nesting-limit-offset)
  (import (chezscheme) (html rules) (html tree) (html tokenizer) (html names))

  (define-enumeration html-read-option (scripting) html-read-options)

  (define-condition-type &html-nesting-limit &error
    make-html-nesting-limit-condition html-nesting-limit-condition?
    (offset html-nesting-limit-offset))

  ;; The stack of open elements and the list of active formatting elements
  ;; hold at most this many entries, so that every search of either is
  ;; bounded; past it the parse fails, as Go's golang.org/x/net/html does.
  (define max-open-elements 512)

  ;; element flags

  (define flag-special 1)
  (define flag-scope 2)
  (define flag-list-scope 4)
  (define flag-button-scope 8)
  (define flag-table-scope 16)
  (define flag-implied 32)
  (define flag-thorough 64)
  (define flag-text-point 128)
  (define flag-html-point 256)
  (define flag-foster 512)
  (define flag-heading 1024)
  (define flag-cell 2048)
  (define flag-section 4096)
  (define category-flags 8191)
  ;; Set on an open element when an HTML p is in button scope while it is the
  ;; current node (set-p-scope!), so that the start tags that close a p need
  ;; not search the stack.
  (define flag-p-scope 8192)
  (define flag-open 16384)
  (define flag-formatting 32768)
  (define flag-document 65536)
  (define flag-contents 131072)

  (define list-scope (fxior flag-scope flag-list-scope))
  (define button-scope (fxior flag-scope flag-button-scope))

  (define html-flags
    (let ([flags (make-fxvector (fx+ known-atom-count 1) 0)])
      (do ([tag 1 (fx+ tag 1)]) ((fx> tag known-atom-count) flags)
        (let ([name (atom-name tag)])
          (define (bit test flag) (if (test 'html name) flag 0))
          (fxvector-set! flags tag
            (fxior
              (bit html-special-element? flag-special)
              (bit html-scope-boundary? flag-scope)
              (bit html-list-item-scope-boundary? flag-list-scope)
              (bit html-button-scope-boundary? flag-button-scope)
              (bit html-table-scope-boundary? flag-table-scope)
              (bit html-implied-end-tag-element? flag-implied)
              (bit html-thoroughly-implied-end-tag-element? flag-thorough)
              (atom-case tag
                [(table tbody tfoot thead tr) flag-foster]
                [else 0])
              (atom-case tag
                [(h1 h2 h3 h4 h5 h6) flag-heading]
                [(td th) flag-cell]
                [else 0])
              (atom-case tag
                [(tbody tfoot thead) flag-section]
                [else 0])))))))

  (define (html-element-flags tag)
    (fxvector-ref html-flags tag))

  (define (foreign-element-flags namespace name encoding)
    (fxior
      (if (html-special-element? namespace name) flag-special 0)
      (if (html-scope-boundary? namespace name) flag-scope 0)
      (if (mathml-text-integration-point? namespace name) flag-text-point 0)
      (if (html-integration-point? namespace name encoding) flag-html-point 0)))

  ;; nodes under construction

  ;; The tree builder moves nodes (the adoption agency, foster parenting), so
  ;; it works on mutable nodes with parent pointers and doubly linked
  ;; children, and freezes them into (html tree) records at the end. Most of
  ;; the builder's memory is these nodes, which the collector copies as they
  ;; age, so text and other leaves get a record without the fields of
  ;; elements.
  (define-record-type linked
    (fields (mutable parent) (mutable previous) (mutable next)))

  ;; A text leaf's data is a string or a list of strings, newest first;
  ;; another leaf's is the comment, processing instruction or DOCTYPE
  ;; record.
  (define-record-type leaf
    (parent linked)
    (sealed #t)
    (fields text? (mutable data)))

  (define (new-leaf text? data)
    (make-leaf #f #f #f text? data))

  ;; An element, the document or a template's contents, told apart by
  ;; flag-document and flag-contents. atom is the atom of an element's start
  ;; tag name. contents is a template element's contents, and the contents'
  ;; template element.
  (define-record-type node
    (parent linked)
    (sealed #t)
    (fields (mutable flags) namespace atom name attributes (mutable contents)
      (mutable first) (mutable last)))

  (define (new-node flags namespace tag name attributes)
    (make-node #f #f #f flags namespace tag name attributes #f #f #f))

  (define (new-element namespace tag flags name attributes)
    (let ([node (new-node flags namespace tag name attributes)])
      (when (and (fx= tag (atom template)) (eq? namespace 'html))
        (let ([contents (new-node flag-contents 'html 0 #f '())])
          (node-contents-set! contents node)
          (node-contents-set! node contents)))
      node))

  (define (clone-element node)
    (new-element (node-namespace node) (node-atom node) (fxand (node-flags node) category-flags)
      (node-name node) (node-attributes node)))

  (define (is? node tag)
    (and (fx= (node-atom node) tag) (eq? (node-namespace node) 'html)))

  (define (flag? node mask)
    (not (fx= 0 (fxand (node-flags node) mask))))

  (define (flag-set! node flag on?)
    (node-flags-set! node
      (if on? (fxior (node-flags node) flag) (fxand (node-flags node) (fxnot flag)))))

  (define (node-open? node) (flag? node flag-open))
  (define (node-open?-set! node on?) (flag-set! node flag-open on?))
  (define (node-formatting? node) (flag? node flag-formatting))
  (define (node-formatting?-set! node on?) (flag-set! node flag-formatting on?))
  (define (node-p-scope? node) (flag? node flag-p-scope))
  (define (node-p-scope?-set! node on?) (flag-set! node flag-p-scope on?))

  (define (text-leaf? x)
    (and (leaf? x) (leaf-text? x)))

  (define (container-of node)
    (if (is? node (atom template)) (node-contents node) node))

  (define (insert-before! parent node before)
    (linked-parent-set! node parent)
    (linked-next-set! node before)
    (if before
        (begin
          (linked-previous-set! node (linked-previous before))
          (linked-previous-set! before node))
        (begin
          (linked-previous-set! node (node-last parent))
          (node-last-set! parent node)))
    (if (linked-previous node)
        (linked-next-set! (linked-previous node) node)
        (node-first-set! parent node)))

  (define (append-child! parent node)
    (insert-before! parent node #f))

  (define (detach! node)
    (let ([parent (linked-parent node)])
      (when parent
        (if (linked-previous node)
            (linked-next-set! (linked-previous node) (linked-next node))
            (node-first-set! parent (linked-next node)))
        (if (linked-next node)
            (linked-previous-set! (linked-next node) (linked-previous node))
            (node-last-set! parent (linked-previous node)))
        (linked-parent-set! node #f)
        (linked-previous-set! node #f)
        (linked-next-set! node #f))))

  ;; True when a, an open element, is b or an ancestor of b. An open
  ;; element's open ancestors are older than it in the stack, so the walk
  ;; stops at the first open node other than a.
  (define (inclusive-ancestor? a b)
    (let loop ([node b])
      (cond
        [(eq? node a) #t]
        [(flag? node flag-contents) (loop (node-contents node))]
        [(node-open? node) #f]
        [else (let ([parent (linked-parent node)]) (and parent (loop parent)))])))

  ;; parser state

  (define mode-initial 0)
  (define mode-before-html 1)
  (define mode-before-head 2)
  (define mode-in-head 3)
  (define mode-in-head-noscript 4)
  (define mode-after-head 5)
  (define mode-in-body 6)
  (define mode-text 7)
  (define mode-in-table 8)
  (define mode-in-table-text 9)
  (define mode-in-caption 10)
  (define mode-in-column-group 11)
  (define mode-in-table-body 12)
  (define mode-in-row 13)
  (define mode-in-cell 14)
  (define mode-in-template 15)
  (define mode-after-body 16)
  (define mode-in-frameset 17)
  (define mode-after-frameset 18)
  (define mode-after-after-body 19)
  (define mode-after-after-frameset 20)

  ;; tag and tag-name are the current start or end tag's atom and name; text
  ;; is the current character token's text, which some modes split.
  ;; place-parent and place-before are the appropriate place for inserting a
  ;; node (appropriate-place!), before #f to append. merged holds the
  ;; attributes that html and body start tags add to those elements, as
  ;; (element attribute-list ...), newest first, joined when the tree is
  ;; frozen.
  (define-record-type parser
    (sealed #t)
    (fields who (mutable tokenizer) scripting? document
      (mutable mode) (mutable original-mode)
      (mutable stack) (mutable top)
      (mutable formatting) (mutable formatting-count)
      (mutable template-modes) (mutable templates)
      (mutable head) (mutable form) (mutable context)
      (mutable frameset-ok?) (mutable foster?) (mutable quirks?) (mutable skip-newline?)
      (mutable text) (mutable tag) (mutable tag-name)
      (mutable pending) (mutable pending-space?) (mutable pending-start)
      (mutable place-parent) (mutable place-before)
      (mutable merged) (mutable sorted)))

  (define (new-parser who tz scripting?)
    (make-parser who tz scripting? (new-node flag-document 'html 0 #f '())
      mode-initial mode-initial
      (make-vector 64 #f) -1
      (make-vector 16 #f) 0
      '() 0
      #f #f #f
      #t #f #f #f
      "" 0 #f
      '() #t 0
      #f #f
      '() #f))

  (define (token-attributes p)
    (html-token-attributes (parser-tokenizer p)))

  (define (attribute-value attributes name)
    (cond
      [(find (lambda (a) (and (not (html-attribute-namespace a))
                              (string=? (html-attribute-name a) name)))
             attributes)
       => html-attribute-value]
      [else #f]))

  (define (ascii-downcase-char c)
    (if (char<=? #\A c #\Z) (integer->char (fx+ (char->integer c) 32)) c))

  (define (ascii-ci=? a b)
    (and (fx= (string-length a) (string-length b))
         (let loop ([k 0])
           (or (fx= k (string-length a))
               (and (char=? (ascii-downcase-char (string-ref a k))
                            (ascii-downcase-char (string-ref b k)))
                    (loop (fx+ k 1)))))))

  ;; True when node's name, ASCII lower case, is the tag name of atom tag
  ;; and name.
  (define (named? node tag name)
    (if (fx> tag 0)
        (fx= (node-atom node) tag)
        (and (fx= (node-atom node) 0) (ascii-ci=? (node-name node) name))))

  (define (space-char? c)
    (or (char=? c #\space) (char=? c #\newline) (char=? c #\tab) (char=? c #\page)
        (char=? c #\return)))

  (define (space-prefix-end str)
    (let ([n (string-length str)])
      (let loop ([k 0])
        (if (and (fx< k n) (space-char? (string-ref str k))) (loop (fx+ k 1)) k))))

  (define (space-string? str)
    (fx= (space-prefix-end str) (string-length str)))

  (define (only-space str)
    (if (space-string? str)
        str
        (list->string (filter space-char? (string->list str)))))

  ;; Raised at the token that would open an element or formatting entry past
  ;; max-open-elements; for text in a table, which opens elements only when
  ;; the token after it ends it, at the text.
  (define (raise-nesting-error p)
    (let ([offset (if (fx= (parser-mode p) mode-in-table-text)
                      (parser-pending-start p)
                      (html-token-start (parser-tokenizer p)))])
      (raise
        (condition
          (make-html-nesting-limit-condition offset)
          (make-who-condition (parser-who p))
          (make-message-condition
            (format "elements nested deeper than ~a at byte ~a" max-open-elements offset))
          (make-irritants-condition (list offset))))))

  ;; stack of open elements

  (define (current p)
    (vector-ref (parser-stack p) (parser-top p)))

  (define (p-scope-after node below?)
    (cond
      [(is? node (atom p)) #t]
      [below? (fx= (fxand (node-flags node) button-scope) 0)]
      [else #f]))

  (define (set-p-scope! node below?)
    (node-p-scope?-set! node (p-scope-after node below?)))

  ;; Sets the record of the open elements from index k up, after the stack
  ;; changed there.
  (define (set-p-scope-from! p k)
    (let ([stack (parser-stack p)]
          [top (parser-top p)])
      (let loop ([j k]
                 [below? (and (fx> k 0) (node-p-scope? (vector-ref stack (fx- k 1))))])
        (when (fx<= j top)
          (let ([node (vector-ref stack j)])
            (set-p-scope! node below?)
            (loop (fx+ j 1) (node-p-scope? node)))))))

  (define (grow vector n)
    (let ([new (make-vector (fxmax n (fx* 2 (vector-length vector))) #f)])
      (vector-for-each-index (lambda (k x) (vector-set! new k x)) vector)
      new))

  (define (vector-for-each-index f vector)
    (do ([k 0 (fx+ k 1)]) ((fx= k (vector-length vector)))
      (f k (vector-ref vector k))))

  (define (push! p node)
    (let ([top (fx+ (parser-top p) 1)])
      (when (fx>= top max-open-elements) (raise-nesting-error p))
      (when (fx= top (vector-length (parser-stack p)))
        (parser-stack-set! p (grow (parser-stack p) (fx+ top 1))))
      (vector-set! (parser-stack p) top node)
      (set-p-scope! node (and (fx> top 0) (node-p-scope? (vector-ref (parser-stack p) (fx- top 1)))))
      (parser-top-set! p top)
      (node-open?-set! node #t)
      (when (is? node (atom template))
        (parser-templates-set! p (fx+ (parser-templates p) 1)))))

  (define (closed! p node)
    (node-open?-set! node #f)
    (when (is? node (atom template))
      (parser-templates-set! p (fx- (parser-templates p) 1))))

  (define (pop! p)
    (let* ([top (parser-top p)]
           [node (vector-ref (parser-stack p) top)])
      (vector-set! (parser-stack p) top #f)
      (parser-top-set! p (fx- top 1))
      (closed! p node)
      node))

  ;; Pops the elements from the current node down to index k, included.
  (define (pop-to! p k)
    (let loop ()
      (when (fx>= (parser-top p) k)
        (pop! p)
        (loop))))

  (define (stack-remove! p node)
    (let ([stack (parser-stack p)]
          [top (parser-top p)])
      (let find ([k top])
        (when (fx>= k 0)
          (if (eq? (vector-ref stack k) node)
              (begin
                (do ([j k (fx+ j 1)]) ((fx= j top))
                  (vector-set! stack j (vector-ref stack (fx+ j 1))))
                (vector-set! stack top #f)
                (parser-top-set! p (fx- top 1))
                (set-p-scope-from! p k)
                (closed! p node))
              (find (fx- k 1)))))))

  ;; The index of the newest open element that match? accepts, within the
  ;; scope that elements with a flag of boundary end; or -1.
  (define (scope-search p match? boundary)
    (let ([stack (parser-stack p)])
      (let loop ([k (parser-top p)])
        (if (fx< k 0)
            -1
            (let ([node (vector-ref stack k)])
              (cond
                [(match? node) k]
                [(flag? node boundary) -1]
                [else (loop (fx- k 1))]))))))

  (define (scope-index p tag boundary)
    (scope-search p (lambda (node) (is? node tag)) boundary))

  (define (scope-flag-index p flag boundary)
    (scope-search p (lambda (node) (flag? node flag)) boundary))

  (define (scope-node-index p target boundary)
    (scope-search p (lambda (node) (eq? node target)) boundary))

  (define (in-scope? p tag boundary)
    (fx>= (scope-index p tag boundary) 0))

  (define (p-in-button-scope? p)
    (and (fx>= (parser-top p) 0) (node-p-scope? (current p))))

  (define (current-is? p tag)
    (and (fx>= (parser-top p) 0) (is? (current p) tag)))

  (define (adjusted-current p)
    (if (and (parser-context p) (fx= (parser-top p) 0))
        (parser-context p)
        (current p)))

  (define (parsing-template-contents? p)
    (or (fx> (parser-templates p) 0)
        (let ([context (parser-context p)])
          (and context (is? context (atom template))))))

  ;; Pops while the current node is closed by implied end tags, except an
  ;; HTML element with atom except (0: none).
  (define (generate-implied-end-tags! p except)
    (let loop ()
      (let ([node (current p)])
        (when (and (flag? node flag-implied) (not (is? node except)))
          (pop! p)
          (loop)))))

  (define (generate-implied-end-tags-thoroughly! p)
    (let loop ()
      (when (flag? (current p) flag-thorough)
        (pop! p)
        (loop))))

  ;; Pops until an HTML element with atom tag has been popped.
  (define (pop-until! p tag)
    (let loop ()
      (when (fx>= (parser-top p) 0)
        (unless (is? (pop! p) tag)
          (loop)))))

  ;; Clears the stack back to a table, table body or row context: pops while
  ;; the current node is not html, template or one of the HTML elements of
  ;; atoms.
  (define (clear-stack-back! p atoms)
    (let loop ()
      (let ([node (current p)])
        (unless (or (is? node (atom html)) (is? node (atom template))
                    (and (eq? (node-namespace node) 'html) (memv (node-atom node) atoms)))
          (pop! p)
          (loop)))))

  (define (close-p! p)
    (generate-implied-end-tags! p (atom p))
    (pop-until! p (atom p)))

  (define (close-p-in-button-scope! p)
    (when (p-in-button-scope? p)
      (close-p! p)))

  (define (form-ignored? p)
    (and (parser-form p) (not (parsing-template-contents? p))))

  ;; list of active formatting elements; #f is a marker

  (define (formatting-push! p node)
    (let ([n (parser-formatting-count p)])
      (when (fx>= n max-open-elements) (raise-nesting-error p))
      (when (fx= n (vector-length (parser-formatting p)))
        (parser-formatting-set! p (grow (parser-formatting p) (fx+ n 1))))
      (vector-set! (parser-formatting p) n node)
      (parser-formatting-count-set! p (fx+ n 1))
      (when node (node-formatting?-set! node #t))))

  (define (formatting-index p node)
    (let ([list (parser-formatting p)])
      (let loop ([k (fx- (parser-formatting-count p) 1)])
        (cond
          [(fx< k 0) -1]
          [(eq? (vector-ref list k) node) k]
          [else (loop (fx- k 1))]))))

  (define (formatting-remove-at! p k)
    (let* ([list (parser-formatting p)]
           [n (fx- (parser-formatting-count p) 1)]
           [node (vector-ref list k)])
      (do ([j k (fx+ j 1)]) ((fx= j n))
        (vector-set! list j (vector-ref list (fx+ j 1))))
      (vector-set! list n #f)
      (parser-formatting-count-set! p n)
      (when node (node-formatting?-set! node #f))))

  (define (formatting-insert-at! p k node)
    (formatting-push! p #f)
    (let ([list (parser-formatting p)])
      (do ([j (fx- (parser-formatting-count p) 1) (fx- j 1)]) ((fx= j k))
        (vector-set! list j (vector-ref list (fx- j 1))))
      (vector-set! list k node)
      (node-formatting?-set! node #t)))

  ;; The index of the newest HTML element with atom tag after the last marker,
  ;; or -1.
  (define (formatting-find p tag)
    (let ([list (parser-formatting p)])
      (let loop ([k (fx- (parser-formatting-count p) 1)])
        (if (fx< k 0)
            -1
            (let ([node (vector-ref list k)])
              (cond
                [(not node) -1]
                [(is? node tag) k]
                [else (loop (fx- k 1))]))))))

  ;; The attributes of node sorted by name, kept for later comparisons.
  (define (sorted-attributes p node)
    (let ([table (or (parser-sorted p)
                     (let ([table (make-eq-hashtable)])
                       (parser-sorted-set! p table)
                       table))])
      (or (hashtable-ref table node #f)
          (let ([sorted (list->vector
                          (list-sort (lambda (a b) (string<? (html-attribute-name a)
                                                             (html-attribute-name b)))
                            (node-attributes node)))])
            (hashtable-set! table node sorted)
            sorted))))

  (define (same-attribute? a b)
    (and (string=? (html-attribute-name a) (html-attribute-name b))
         (string=? (html-attribute-value a) (html-attribute-value b))))

  ;; Whether a and b, HTML elements, have the same attributes. Names are
  ;; distinct within each element, so equal counts and each attribute of a
  ;; found in b suffice; past pairwise-attribute-limit, sorted copies are
  ;; compared instead, so that a formatting start tag costs at most the
  ;; entries of the list times its attributes.
  (define (same-attributes? p a b)
    (let ([as (node-attributes a)]
          [bs (node-attributes b)])
      (and (fx= (length as) (length bs))
           (if (fx<= (length as) pairwise-attribute-limit)
               (for-all (lambda (x) (exists (lambda (y) (same-attribute? x y)) bs)) as)
               (let ([va (sorted-attributes p a)]
                     [vb (sorted-attributes p b)])
                 (let loop ([k 0])
                   (or (fx= k (vector-length va))
                       (and (same-attribute? (vector-ref va k) (vector-ref vb k))
                            (loop (fx+ k 1))))))))))

  ;; Pushes node onto the list of active formatting elements, first removing
  ;; the earliest of three entries with its name and attributes (Noah's Ark).
  (define (push-formatting! p node)
    (let ([list (parser-formatting p)])
      (let loop ([k (fx- (parser-formatting-count p) 1)] [count 0] [earliest -1])
        (let ([entry (and (fx>= k 0) (vector-ref list k))])
          (if entry
              (if (and (fx= (node-atom entry) (node-atom node))
                       (eq? (node-namespace entry) 'html)
                       (same-attributes? p entry node))
                  (loop (fx- k 1) (fx+ count 1) k)
                  (loop (fx- k 1) count earliest))
              (when (fx>= count 3)
                (formatting-remove-at! p earliest))))))
    (formatting-push! p node))

  (define (clear-formatting-to-marker! p)
    (let loop ()
      (let ([k (fx- (parser-formatting-count p) 1)])
        (when (fx>= k 0)
          (let ([entry (vector-ref (parser-formatting p) k)])
            (formatting-remove-at! p k)
            (when entry (loop)))))))

  (define (reconstruct-formatting! p)
    (let* ([list (parser-formatting p)]
           [last (fx- (parser-formatting-count p) 1)])
      (define (stop? k)
        (let ([entry (vector-ref list k)])
          (or (not entry) (node-open? entry))))
      (unless (or (fx< last 0) (stop? last))
        (let rewind ([k last])
          (if (and (fx> k 0) (not (stop? (fx- k 1))))
              (rewind (fx- k 1))
              (let create ([k k])
                (when (fx<= k last)
                  (let* ([entry (vector-ref list k)]
                         [node (clone-element entry)])
                    (insert-element! p node)
                    (push! p node)
                    (node-formatting?-set! entry #f)
                    (vector-set! list k node)
                    (node-formatting?-set! node #t)
                    (create (fx+ k 1))))))))))

  ;; inserting nodes

  (define (appropriate-place! p target)
    (if (and (parser-foster? p) (flag? target flag-foster))
        (foster-place! p)
        (begin
          (parser-place-parent-set! p (container-of target))
          (parser-place-before-set! p #f))))

  ;; Foster parenting: before the last table, or in the last template. A #f
  ;; entry is one the adoption agency removed and has not compacted yet.
  (define (foster-place! p)
    (let ([stack (parser-stack p)])
      (let loop ([k (parser-top p)])
        (if (fx< k 0)
            (begin
              (parser-place-parent-set! p (vector-ref stack 0))
              (parser-place-before-set! p #f))
            (let ([node (vector-ref stack k)])
              (cond
                [(not node) (loop (fx- k 1))]
                [(is? node (atom template))
                 (parser-place-parent-set! p (node-contents node))
                 (parser-place-before-set! p #f)]
                [(is? node (atom table))
                 (let ([parent (linked-parent node)])
                   (if parent
                       (begin
                         (parser-place-parent-set! p parent)
                         (parser-place-before-set! p node))
                       (begin
                         (parser-place-parent-set! p (container-of (vector-ref stack (fx- k 1))))
                         (parser-place-before-set! p #f))))]
                [else (loop (fx- k 1))]))))))

  (define (insert-element! p node)
    (appropriate-place! p (current p))
    (insert-before! (parser-place-parent p) node (parser-place-before p)))

  (define (insert-html-element! p tag name attributes)
    (let ([node (new-element 'html tag (html-element-flags tag) name attributes)])
      (insert-element! p node)
      (push! p node)
      node))

  (define (insert-token-element! p)
    (insert-html-element! p (parser-tag p) (parser-tag-name p) (token-attributes p)))

  (define (insert-implied-element! p tag)
    (insert-html-element! p tag (atom-name tag) '()))

  (define (adjusted-attributes namespace attributes)
    (map (lambda (a)
           (let ([name (html-attribute-name a)])
             (let-values ([(foreign-namespace local)
                           (adjusted-foreign-attribute
                             (case namespace
                               [(svg) (adjusted-svg-attribute-name name)]
                               [(mathml) (adjusted-mathml-attribute-name name)]
                               [else name]))])
               (if (and (eq? local name) (not foreign-namespace))
                   a
                   (make-html-attribute foreign-namespace local (html-attribute-value a))))))
         attributes))

  (define (insert-foreign-element! p namespace)
    (let* ([token-name (parser-tag-name p)]
           [name (if (eq? namespace 'svg) (adjusted-svg-element-name token-name) token-name)]
           [attributes (adjusted-attributes namespace (token-attributes p))]
           [encoding (and (eq? namespace 'mathml) (fx= (parser-tag p) (atom annotation-xml))
                          (attribute-value attributes "encoding"))]
           [node (new-element namespace (parser-tag p)
                   (foreign-element-flags namespace name encoding) name attributes)])
      (insert-element! p node)
      (push! p node)
      node))

  ;; Inserts characters at the appropriate place, appending to a text node
  ;; just before it.
  (define (insert-text! p str)
    (appropriate-place! p (current p))
    (let ([parent (parser-place-parent p)]
          [before (parser-place-before p)])
      (unless (flag? parent flag-document)
        (let ([previous (if before (linked-previous before) (node-last parent))])
          (if (text-leaf? previous)
              (leaf-text-append! previous str)
              (insert-before! parent (new-leaf #t str) before))))))

  (define (token-other p kind)
    (let ([tz (parser-tokenizer p)])
      (if (eq? kind 'comment)
          (make-html-comment (html-token-data tz))
          (make-html-processing-instruction (html-token-name tz) (html-token-data tz)))))

  ;; Inserts the current comment or processing instruction into parent, or
  ;; at the appropriate place when parent is #f.
  (define (insert-other! p kind parent)
    (let ([node (new-leaf #f (token-other p kind))])
      (if parent
          (append-child! parent node)
          (begin
            (appropriate-place! p (current p))
            (insert-before! (parser-place-parent p) node (parser-place-before p))))))

  ;; Adds the current start tag's attributes to the html or body element
  ;; when the tree is frozen (join-merged-attributes): an attribute it
  ;; already has is ignored there, which costs a sort of the attributes once
  ;; instead of a search for each.
  (define (merge-attributes! p element)
    (let ([attributes (token-attributes p)])
      (unless (null? attributes)
        (let ([entry (assq element (parser-merged p))])
          (if entry
              (set-cdr! entry (cons attributes (cdr entry)))
              (parser-merged-set! p (cons (list element attributes) (parser-merged p))))))))

  (define (merged-attributes p node)
    (let ([entry (assq node (parser-merged p))])
      (if entry
          (unique-by-name (apply append (node-attributes node) (reverse (cdr entry)))
            html-attribute-name)
          (node-attributes node))))

  (define (characters? kind)
    (or (eq? kind 'characters) (eq? kind 'null-character)))

  (define (other? kind)
    (or (eq? kind 'comment) (eq? kind 'processing-instruction)))

  ;; Splits the current character token: calls space with its leading
  ;; whitespace, if any, then rest, if any is left, with the text set to it.
  (define (split-space p kind space rest)
    (if (eq? kind 'null-character)
        (rest)
        (let* ([str (parser-text p)]
               [n (space-prefix-end str)]
               [len (string-length str)])
          (if (fx= n len)
              (space str)
              (begin
                (when (fx> n 0) (space (substring str 0 n)))
                (parser-text-set! p (if (fx= n 0) str (substring str n len)))
                (rest))))))

  (define (ignore-space space) (void))

  ;; dispatch

  ;; True when the token goes to the insertion mode (HTML content), false
  ;; for the rules for foreign content.
  (define (html-content? p kind)
    (or (fx< (parser-top p) 0)
        (eq? kind 'end-of-file)
        (let ([node (adjusted-current p)])
          (or (eq? (node-namespace node) 'html)
              (cond
                [(eq? kind 'start-tag)
                 (let ([tag (parser-tag p)])
                   (or (and (flag? node flag-text-point)
                            (not (fx= tag (atom mglyph)))
                            (not (fx= tag (atom malignmark))))
                       (and (eq? (node-namespace node) 'mathml)
                            (fx= (node-atom node) (atom annotation-xml))
                            (fx= tag (atom svg)))
                       (flag? node flag-html-point)))]
                [(characters? kind) (flag? node (fxior flag-text-point flag-html-point))]
                [else #f])))))

  (define (dispatch p kind)
    (if (html-content? p kind)
        (process-in-mode p kind)
        (in-foreign-content p kind)))

  (define (process-in-mode p kind)
    (let ([mode (parser-mode p)])
      (cond
        [(fx= mode mode-in-body) (in-body p kind)]
        [(fx= mode mode-text) (in-text p kind)]
        [(fx= mode mode-in-cell) (in-cell p kind)]
        [(fx= mode mode-in-row) (in-row p kind)]
        [(fx= mode mode-in-table-body) (in-table-body p kind)]
        [(fx= mode mode-in-table) (in-table p kind)]
        [(fx= mode mode-in-table-text) (in-table-text p kind)]
        [(fx= mode mode-in-head) (in-head p kind)]
        [(fx= mode mode-after-head) (after-head p kind)]
        [(fx= mode mode-before-head) (before-head p kind)]
        [(fx= mode mode-before-html) (before-html p kind)]
        [(fx= mode mode-initial) (initial p kind)]
        [(fx= mode mode-in-caption) (in-caption p kind)]
        [(fx= mode mode-in-column-group) (in-column-group p kind)]
        [(fx= mode mode-in-template) (in-template p kind)]
        [(fx= mode mode-in-head-noscript) (in-head-noscript p kind)]
        [(fx= mode mode-after-body) (after-body p kind)]
        [(fx= mode mode-in-frameset) (in-frameset p kind)]
        [(fx= mode mode-after-frameset) (after-frameset p kind)]
        [(fx= mode mode-after-after-body) (after-after-body p kind)]
        [else (after-after-frameset p kind)])))

  (define (reset-insertion-mode! p)
    (let ([stack (parser-stack p)])
      (let loop ([k (parser-top p)])
        (let* ([last? (fx= k 0)]
               [node (if (and last? (parser-context p)) (parser-context p) (vector-ref stack k))])
          (define (next)
            (if last?
                (parser-mode-set! p mode-in-body)
                (loop (fx- k 1))))
          (define (switch! mode) (parser-mode-set! p mode))
          (if (eq? (node-namespace node) 'html)
              (atom-case (node-atom node)
                [(td th) (if last? (next) (switch! mode-in-cell))]
                [(tr) (switch! mode-in-row)]
                [(tbody thead tfoot) (switch! mode-in-table-body)]
                [(caption) (switch! mode-in-caption)]
                [(colgroup) (switch! mode-in-column-group)]
                [(table) (switch! mode-in-table)]
                [(template)
                 (let ([modes (parser-template-modes p)])
                   (switch! (if (pair? modes) (car modes) mode-in-body)))]
                [(head) (if last? (next) (switch! mode-in-head))]
                [(body) (switch! mode-in-body)]
                [(frameset) (switch! mode-in-frameset)]
                [(html) (switch! (if (parser-head p) mode-after-head mode-before-head))]
                [else (next)])
              (next))))))

  ;; the "initial" insertion mode

  ;; HTML §13.2.6.4.1, the public identifiers that set quirks mode, as
  ;; prefixes.
  (define quirks-public-prefixes
    '("+//silmaril//dtd html pro v0r11 19970101//"
      "-//as//dtd html 3.0 aswedit + extensions//"
      "-//advasoft ltd//dtd html 3.0 aswedit + extensions//"
      "-//ietf//dtd html 2.0 level 1//"
      "-//ietf//dtd html 2.0 level 2//"
      "-//ietf//dtd html 2.0 strict level 1//"
      "-//ietf//dtd html 2.0 strict level 2//"
      "-//ietf//dtd html 2.0 strict//"
      "-//ietf//dtd html 2.0//"
      "-//ietf//dtd html 2.1e//"
      "-//ietf//dtd html 3.0//"
      "-//ietf//dtd html 3.2 final//"
      "-//ietf//dtd html 3.2//"
      "-//ietf//dtd html 3//"
      "-//ietf//dtd html level 0//"
      "-//ietf//dtd html level 1//"
      "-//ietf//dtd html level 2//"
      "-//ietf//dtd html level 3//"
      "-//ietf//dtd html strict level 0//"
      "-//ietf//dtd html strict level 1//"
      "-//ietf//dtd html strict level 2//"
      "-//ietf//dtd html strict level 3//"
      "-//ietf//dtd html strict//"
      "-//ietf//dtd html//"
      "-//metrius//dtd metrius presentational//"
      "-//microsoft//dtd internet explorer 2.0 html strict//"
      "-//microsoft//dtd internet explorer 2.0 html//"
      "-//microsoft//dtd internet explorer 2.0 tables//"
      "-//microsoft//dtd internet explorer 3.0 html strict//"
      "-//microsoft//dtd internet explorer 3.0 html//"
      "-//microsoft//dtd internet explorer 3.0 tables//"
      "-//netscape comm. corp.//dtd html//"
      "-//netscape comm. corp.//dtd strict html//"
      "-//o'reilly and associates//dtd html 2.0//"
      "-//o'reilly and associates//dtd html extended 1.0//"
      "-//o'reilly and associates//dtd html extended relaxed 1.0//"
      "-//sq//dtd html 2.0 hotmetal + extensions//"
      "-//softquad software//dtd hotmetal pro 6.0::19990601::extensions to html 4.0//"
      "-//softquad//dtd hotmetal pro 4.0::19971010::extensions to html 4.0//"
      "-//spyglass//dtd html 2.0 extended//"
      "-//sun microsystems corp.//dtd hotjava html//"
      "-//sun microsystems corp.//dtd hotjava strict html//"
      "-//w3c//dtd html 3 1995-03-24//"
      "-//w3c//dtd html 3.2 draft//"
      "-//w3c//dtd html 3.2 final//"
      "-//w3c//dtd html 3.2//"
      "-//w3c//dtd html 3.2s draft//"
      "-//w3c//dtd html 4.0 frameset//"
      "-//w3c//dtd html 4.0 transitional//"
      "-//w3c//dtd html experimental 19960712//"
      "-//w3c//dtd html experimental 970421//"
      "-//w3c//dtd w3 html//"
      "-//w3o//dtd w3 html 3.0//"
      "-//webtechs//dtd mozilla html 2.0//"
      "-//webtechs//dtd mozilla html//"))

  (define (ascii-ci-prefix? prefix str)
    (and (fx<= (string-length prefix) (string-length str))
         (ascii-ci=? prefix (substring str 0 (string-length prefix)))))

  (define (quirks-doctype? p)
    (let* ([tz (parser-tokenizer p)]
           [name (html-token-name tz)]
           [public (html-token-public-id tz)]
           [system (html-token-system-id tz)])
      (or (html-token-force-quirks? tz)
          (not (equal? name "html"))
          (and public
               (or (ascii-ci=? public "-//W3O//DTD W3 HTML Strict 3.0//EN//")
                   (ascii-ci=? public "-/W3C/DTD HTML 4.0 Transitional/EN")
                   (ascii-ci=? public "HTML")
                   (exists (lambda (prefix) (ascii-ci-prefix? prefix public)) quirks-public-prefixes)
                   (and (not system)
                        (or (ascii-ci-prefix? "-//W3C//DTD HTML 4.01 Frameset//" public)
                            (ascii-ci-prefix? "-//W3C//DTD HTML 4.01 Transitional//" public)))))
          (and system
               (ascii-ci=? system "http://www.ibm.com/data/dtd/v11/ibmxhtml1-transitional.dtd")))))

  (define (initial p kind)
    (cond
      [(characters? kind)
       (split-space p kind ignore-space (lambda () (initial-anything p kind)))]
      [(other? kind) (insert-other! p kind (parser-document p))]
      [(eq? kind 'doctype)
       (let ([tz (parser-tokenizer p)])
         (append-child! (parser-document p)
           (new-leaf #f
             (make-html-doctype (or (html-token-name tz) "") (html-token-public-id tz)
               (html-token-system-id tz)))))
       (parser-quirks?-set! p (quirks-doctype? p))
       (parser-mode-set! p mode-before-html)]
      [else (initial-anything p kind)]))

  (define (initial-anything p kind)
    (parser-quirks?-set! p #t)
    (parser-mode-set! p mode-before-html)
    (dispatch p kind))

  ;; the "before html" insertion mode

  (define (before-html p kind)
    (cond
      [(eq? kind 'doctype) (void)]
      [(other? kind) (insert-other! p kind (parser-document p))]
      [(characters? kind)
       (split-space p kind ignore-space (lambda () (before-html-anything p kind)))]
      [(and (eq? kind 'start-tag) (fx= (parser-tag p) (atom html)))
       (let ([node (new-element 'html (atom html) (html-element-flags (atom html))
                     (atom-name (atom html)) (token-attributes p))])
         (append-child! (parser-document p) node)
         (push! p node)
         (parser-mode-set! p mode-before-head))]
      [(eq? kind 'end-tag)
       (atom-case (parser-tag p)
         [(head body html br) (before-html-anything p kind)]
         [else (void)])]
      [else (before-html-anything p kind)]))

  (define (before-html-anything p kind)
    (let ([node (new-element 'html (atom html) (html-element-flags (atom html))
                  (atom-name (atom html)) '())])
      (append-child! (parser-document p) node)
      (push! p node)
      (parser-mode-set! p mode-before-head)
      (dispatch p kind)))

  ;; the "before head" insertion mode

  (define (before-head p kind)
    (cond
      [(characters? kind)
       (split-space p kind ignore-space (lambda () (before-head-anything p kind)))]
      [(other? kind) (insert-other! p kind #f)]
      [(eq? kind 'doctype) (void)]
      [(eq? kind 'start-tag)
       (atom-case (parser-tag p)
         [(html) (in-body p kind)]
         [(head)
          (parser-head-set! p (insert-token-element! p))
          (parser-mode-set! p mode-in-head)]
         [else (before-head-anything p kind)])]
      [(eq? kind 'end-tag)
       (atom-case (parser-tag p)
         [(head body html br) (before-head-anything p kind)]
         [else (void)])]
      [else (before-head-anything p kind)]))

  (define (before-head-anything p kind)
    (parser-head-set! p (insert-implied-element! p (atom head)))
    (parser-mode-set! p mode-in-head)
    (dispatch p kind))

  ;; the "in head" insertion mode

  (define (switch-tokenizer! p state)
    (html-tokenizer-state-set! (parser-tokenizer p) state))

  ;; The generic raw text (state rawtext) and RCDATA (rcdata) element
  ;; parsing algorithms.
  (define (raw-text-element! p state)
    (insert-token-element! p)
    (switch-tokenizer! p state)
    (parser-original-mode-set! p (parser-mode p))
    (parser-mode-set! p mode-text))

  (define (in-head p kind)
    (cond
      [(characters? kind)
       (split-space p kind (lambda (space) (insert-text! p space))
         (lambda () (in-head-anything p kind)))]
      [(other? kind) (insert-other! p kind #f)]
      [(eq? kind 'doctype) (void)]
      [(eq? kind 'start-tag)
       (atom-case (parser-tag p)
         [(html) (in-body p kind)]
         [(base basefont bgsound link meta)
          (insert-token-element! p)
          (pop! p)]
         [(title) (raw-text-element! p (html-tokenizer-state rcdata))]
         [(noscript)
          (if (parser-scripting? p)
              (raw-text-element! p (html-tokenizer-state rawtext))
              (begin
                (insert-token-element! p)
                (parser-mode-set! p mode-in-head-noscript)))]
         [(noframes style) (raw-text-element! p (html-tokenizer-state rawtext))]
         [(script) (raw-text-element! p (html-tokenizer-state script-data))]
         [(template)
          (formatting-push! p #f)
          (parser-frameset-ok?-set! p #f)
          (parser-mode-set! p mode-in-template)
          (parser-template-modes-set! p (cons mode-in-template (parser-template-modes p)))
          (insert-token-element! p)]
         [(head) (void)]
         [else (in-head-anything p kind)])]
      [(eq? kind 'end-tag)
       (atom-case (parser-tag p)
         [(head)
          (pop! p)
          (parser-mode-set! p mode-after-head)]
         [(body html br) (in-head-anything p kind)]
         [(template) (end-template! p)]
         [else (void)])]
      [else (in-head-anything p kind)]))

  (define (in-head-anything p kind)
    (pop! p)
    (parser-mode-set! p mode-after-head)
    (dispatch p kind))

  (define (end-template! p)
    (when (fx> (parser-templates p) 0)
      (generate-implied-end-tags-thoroughly! p)
      (pop-until! p (atom template))
      (clear-formatting-to-marker! p)
      (let ([modes (parser-template-modes p)])
        (when (pair? modes)
          (parser-template-modes-set! p (cdr modes))))
      (reset-insertion-mode! p)))

  ;; the "in head noscript" insertion mode

  (define (in-head-noscript p kind)
    (cond
      [(eq? kind 'doctype) (void)]
      [(eq? kind 'start-tag)
       (atom-case (parser-tag p)
         [(html) (in-body p kind)]
         [(basefont bgsound link meta noframes style) (in-head p kind)]
         [(head noscript) (void)]
         [else (in-head-noscript-anything p kind)])]
      [(eq? kind 'end-tag)
       (atom-case (parser-tag p)
         [(noscript)
          (pop! p)
          (parser-mode-set! p mode-in-head)]
         [(br) (in-head-noscript-anything p kind)]
         [else (void)])]
      [(characters? kind)
       (split-space p kind (lambda (space) (insert-text! p space))
         (lambda () (in-head-noscript-anything p kind)))]
      [(other? kind) (insert-other! p kind #f)]
      [else (in-head-noscript-anything p kind)]))

  (define (in-head-noscript-anything p kind)
    (pop! p)
    (parser-mode-set! p mode-in-head)
    (dispatch p kind))

  ;; the "after head" insertion mode

  (define (after-head p kind)
    (cond
      [(characters? kind)
       (split-space p kind (lambda (space) (insert-text! p space))
         (lambda () (after-head-anything p kind)))]
      [(other? kind) (insert-other! p kind #f)]
      [(eq? kind 'doctype) (void)]
      [(eq? kind 'start-tag)
       (atom-case (parser-tag p)
         [(html) (in-body p kind)]
         [(body)
          (insert-token-element! p)
          (parser-frameset-ok?-set! p #f)
          (parser-mode-set! p mode-in-body)]
         [(frameset)
          (insert-token-element! p)
          (parser-mode-set! p mode-in-frameset)]
         [(base basefont bgsound link meta noframes script style template title)
          (let ([head (parser-head p)])
            (push! p head)
            (in-head p kind)
            (stack-remove! p head))]
         [(head) (void)]
         [else (after-head-anything p kind)])]
      [(eq? kind 'end-tag)
       (atom-case (parser-tag p)
         [(template) (in-head p kind)]
         [(body html br) (after-head-anything p kind)]
         [else (void)])]
      [else (after-head-anything p kind)]))

  (define (after-head-anything p kind)
    (insert-implied-element! p (atom body))
    (parser-frameset-ok?-set! p #t)
    (parser-mode-set! p mode-in-body)
    (dispatch p kind))

  ;; the "in body" insertion mode

  (define (in-body p kind)
    (cond
      [(eq? kind 'characters)
       (let ([str (parser-text p)])
         (reconstruct-formatting! p)
         (insert-text! p str)
         (when (and (parser-frameset-ok? p) (not (space-string? str)))
           (parser-frameset-ok?-set! p #f)))]
      [(eq? kind 'start-tag) (in-body-start-tag p kind (parser-tag p))]
      [(eq? kind 'end-tag) (in-body-end-tag p kind (parser-tag p))]
      [(other? kind) (insert-other! p kind #f)]
      [(eq? kind 'end-of-file)
       (when (pair? (parser-template-modes p))
         (in-template p kind))]
      [else (void)]))

  ;; HTML §13.2.6.4.7, the start tags that close a p element in button scope
  ;; whatever the context; table and form decide by the context, and li, dd
  ;; and dt close it after the list item steps.
  (define (start-tag-closes-p? p tag)
    (atom-case tag
      [(address article aside blockquote center details dialog dir div dl fieldset figcaption
        figure footer header hgroup main menu nav ol p search section summary ul h1 h2 h3 h4 h5
        h6 pre listing li dd dt plaintext hr xmp)
       #t]
      [(table) (not (parser-quirks? p))]
      [(form) (not (form-ignored? p))]
      [else #f]))

  ;; The start tag of the HTML element with atom tag: its attributes are the current
  ;; token's, which has none when it is a br end tag.
  (define (in-body-start-tag p kind tag)
    (when (start-tag-closes-p? p tag)
      (atom-case tag
        [(li) (list-item-steps! p (atom li) (atom li))]
        [(dd dt) (list-item-steps! p (atom dd) (atom dt))]
        [else (void)])
      (close-p-in-button-scope! p))
    (atom-case tag
      [(html)
       (when (fx= (parser-templates p) 0)
         (merge-attributes! p (vector-ref (parser-stack p) 0)))]
      [(base basefont bgsound link meta noframes script style template title)
       (in-head p kind)]
      [(body)
       (let ([stack (parser-stack p)])
         (unless (or (fx= (parser-top p) 0)
                     (not (is? (vector-ref stack 1) (atom body)))
                     (fx> (parser-templates p) 0))
           (parser-frameset-ok?-set! p #f)
           (merge-attributes! p (vector-ref stack 1))))]
      [(frameset)
       (let ([stack (parser-stack p)])
         (unless (or (fx= (parser-top p) 0)
                     (not (is? (vector-ref stack 1) (atom body)))
                     (not (parser-frameset-ok? p)))
           (detach! (vector-ref stack 1))
           (pop-to! p 1)
           (insert-token-element! p)
           (parser-mode-set! p mode-in-frameset)))]
      [(address article aside blockquote center details dialog dir div dl fieldset figcaption
        figure footer header hgroup main menu nav ol p search section summary ul)
       (insert-token-element! p)]
      [(h1 h2 h3 h4 h5 h6)
       (when (flag? (current p) flag-heading)
         (pop! p))
       (insert-token-element! p)]
      [(pre listing)
       (insert-token-element! p)
       (parser-skip-newline?-set! p #t)
       (parser-frameset-ok?-set! p #f)]
      [(form)
       (unless (form-ignored? p)
         (let ([node (insert-token-element! p)])
           (unless (parsing-template-contents? p)
             (parser-form-set! p node))))]
      [(li dd dt)
       (parser-frameset-ok?-set! p #f)
       (insert-token-element! p)]
      [(plaintext)
       (insert-token-element! p)
       (switch-tokenizer! p (html-tokenizer-state plaintext))]
      [(button)
       (when (in-scope? p (atom button) flag-scope)
         (generate-implied-end-tags! p 0)
         (pop-until! p (atom button)))
       (reconstruct-formatting! p)
       (insert-token-element! p)
       (parser-frameset-ok?-set! p #f)]
      [(a)
       (let ([k (formatting-find p (atom a))])
         (when (fx>= k 0)
           (let ([node (vector-ref (parser-formatting p) k)])
             (adoption-agency! p (atom a))
             (when (node-formatting? node)
               (formatting-remove-at! p (formatting-index p node)))
             (when (node-open? node)
               (stack-remove! p node)))))
       (reconstruct-formatting! p)
       (push-formatting! p (insert-token-element! p))]
      [(b big code em font i s small strike strong tt u)
       (reconstruct-formatting! p)
       (push-formatting! p (insert-token-element! p))]
      [(nobr)
       (reconstruct-formatting! p)
       (when (in-scope? p (atom nobr) flag-scope)
         (adoption-agency! p (atom nobr))
         (reconstruct-formatting! p))
       (push-formatting! p (insert-token-element! p))]
      [(applet marquee object)
       (reconstruct-formatting! p)
       (insert-token-element! p)
       (formatting-push! p #f)
       (parser-frameset-ok?-set! p #f)]
      [(table)
       (insert-token-element! p)
       (parser-frameset-ok?-set! p #f)
       (parser-mode-set! p mode-in-table)]
      [(area br embed img keygen wbr)
       (reconstruct-formatting! p)
       (insert-html-element! p tag (atom-name tag) (token-attributes p))
       (pop! p)
       (parser-frameset-ok?-set! p #f)]
      [(input)
       (unless (let ([context (parser-context p)]) (and context (is? context (atom select))))
         (let ([k (scope-index p (atom select) flag-scope)])
           (when (fx>= k 0)
             (pop-to! p k)))
         (reconstruct-formatting! p)
         (insert-token-element! p)
         (pop! p)
         (unless (let ([type (attribute-value (token-attributes p) "type")])
                   (and type (ascii-ci=? type "hidden")))
           (parser-frameset-ok?-set! p #f)))]
      [(param source track)
       (insert-token-element! p)
       (pop! p)]
      [(hr)
       (when (in-scope? p (atom select) flag-scope)
         (generate-implied-end-tags! p 0))
       (insert-token-element! p)
       (pop! p)
       (parser-frameset-ok?-set! p #f)]
      [(image)
       (parser-tag-set! p (atom img))
       (parser-tag-name-set! p (atom-name (atom img)))
       (dispatch p kind)]
      [(textarea)
       (insert-token-element! p)
       (parser-skip-newline?-set! p #t)
       (switch-tokenizer! p (html-tokenizer-state rcdata))
       (parser-original-mode-set! p (parser-mode p))
       (parser-frameset-ok?-set! p #f)
       (parser-mode-set! p mode-text)]
      [(xmp)
       (reconstruct-formatting! p)
       (parser-frameset-ok?-set! p #f)
       (raw-text-element! p (html-tokenizer-state rawtext))]
      [(iframe)
       (parser-frameset-ok?-set! p #f)
       (raw-text-element! p (html-tokenizer-state rawtext))]
      [(noembed) (raw-text-element! p (html-tokenizer-state rawtext))]
      [(noscript)
       (if (parser-scripting? p)
           (raw-text-element! p (html-tokenizer-state rawtext))
           (begin
             (reconstruct-formatting! p)
             (insert-token-element! p)))]
      [(select)
       (unless (let ([context (parser-context p)]) (and context (is? context (atom select))))
         (let ([k (scope-index p (atom select) flag-scope)])
           (if (fx>= k 0)
               (pop-to! p k)
               (begin
                 (reconstruct-formatting! p)
                 (insert-token-element! p)
                 (parser-frameset-ok?-set! p #f)))))]
      [(option)
       (if (in-scope? p (atom select) flag-scope)
           (generate-implied-end-tags! p (atom optgroup))
           (when (current-is? p (atom option))
             (pop! p)))
       (reconstruct-formatting! p)
       (insert-token-element! p)]
      [(optgroup)
       (if (in-scope? p (atom select) flag-scope)
           (generate-implied-end-tags! p 0)
           (when (current-is? p (atom option))
             (pop! p)))
       (reconstruct-formatting! p)
       (insert-token-element! p)]
      [(rb rtc)
       (when (in-scope? p (atom ruby) flag-scope)
         (generate-implied-end-tags! p 0))
       (insert-token-element! p)]
      [(rp rt)
       (when (in-scope? p (atom ruby) flag-scope)
         (generate-implied-end-tags! p (atom rtc)))
       (insert-token-element! p)]
      [(math)
       (reconstruct-formatting! p)
       (insert-foreign-element! p 'mathml)
       (when (html-token-self-closing? (parser-tokenizer p))
         (pop! p))]
      [(svg)
       (reconstruct-formatting! p)
       (insert-foreign-element! p 'svg)
       (when (html-token-self-closing? (parser-tokenizer p))
         (pop! p))]
      [(caption col colgroup frame head tbody td tfoot th thead tr) (void)]
      [else
       (reconstruct-formatting! p)
       (insert-token-element! p)]))

  ;; The list item steps of an li (a and b li) or dd or dt (dd, dt) start tag.
  (define (list-item-steps! p a b)
    (let ([stack (parser-stack p)])
      (let loop ([k (parser-top p)])
        (when (fx>= k 0)
          (let ([node (vector-ref stack k)])
            (cond
              [(or (is? node a) (is? node b))
               (generate-implied-end-tags! p (node-atom node))
               (pop-until! p (node-atom node))]
              [(and (flag? node flag-special)
                    (not (is? node (atom address)))
                    (not (is? node (atom div)))
                    (not (is? node (atom p))))
               (void)]
              [else (loop (fx- k 1))]))))))

  (define (in-body-end-tag p kind tag)
    (atom-case tag
      [(template) (in-head p kind)]
      [(body)
       (when (in-scope? p (atom body) flag-scope)
         (parser-mode-set! p mode-after-body))]
      [(html)
       (when (in-scope? p (atom body) flag-scope)
         (parser-mode-set! p mode-after-body)
         (dispatch p kind))]
      [(address article aside blockquote button center details dialog dir div dl fieldset
        figcaption figure footer header hgroup listing main menu nav ol pre search section select
        summary ul)
       (let ([k (scope-index p tag flag-scope)])
         (when (fx>= k 0)
           (generate-implied-end-tags! p 0)
           (pop-to! p k)))]
      [(form)
       (if (parsing-template-contents? p)
           (let ([k (scope-index p (atom form) flag-scope)])
             (when (fx>= k 0)
               (generate-implied-end-tags! p 0)
               (pop-to! p k)))
           (let ([node (parser-form p)])
             (parser-form-set! p #f)
             (when (and node (fx>= (scope-node-index p node flag-scope) 0))
               (generate-implied-end-tags! p 0)
               (stack-remove! p node))))]
      [(p)
       (unless (p-in-button-scope? p)
         (insert-implied-element! p (atom p)))
       (close-p! p)]
      [(li)
       (let ([k (scope-index p (atom li) list-scope)])
         (when (fx>= k 0)
           (generate-implied-end-tags! p (atom li))
           (pop-to! p k)))]
      [(dd dt)
       (let ([k (scope-index p tag flag-scope)])
         (when (fx>= k 0)
           (generate-implied-end-tags! p tag)
           (pop-to! p k)))]
      [(h1 h2 h3 h4 h5 h6)
       (let ([k (scope-flag-index p flag-heading flag-scope)])
         (when (fx>= k 0)
           (generate-implied-end-tags! p 0)
           (pop-to! p k)))]
      [(a b big code em font i nobr s small strike strong tt u)
       (adoption-agency! p tag)]
      [(applet marquee object)
       (let ([k (scope-index p tag flag-scope)])
         (when (fx>= k 0)
           (generate-implied-end-tags! p 0)
           (pop-to! p k)
           (clear-formatting-to-marker! p)))]
      [(br) (in-body-start-tag p 'start-tag (atom br))]
      [else (any-other-end-tag! p tag (parser-tag-name p))]))

  ;; "Any other end tag" in the "in body" insertion mode.
  (define (any-other-end-tag! p tag name)
    (let ([stack (parser-stack p)])
      (let loop ([k (parser-top p)])
        (when (fx>= k 0)
          (let ([node (vector-ref stack k)])
            (cond
              [(and (eq? (node-namespace node) 'html) (named? node tag name))
               (generate-implied-end-tags! p tag)
               (pop-to! p k)]
              [(flag? node flag-special) (void)]
              [else (loop (fx- k 1))]))))))

  ;; The adoption agency algorithm for subject, the atom of a formatting
  ;; element's tag.
  (define (adoption-agency! p subject)
    (let ([node (current p)])
      (if (and (is? node subject) (not (node-formatting? node)))
          (pop! p)
          (let outer ([count 0])
            (when (fx< count 8)
              (let ([fk (formatting-find p subject)])
                (if (fx< fk 0)
                    (any-other-end-tag! p subject (atom-name subject))
                    (let ([fe (vector-ref (parser-formatting p) fk)])
                      (if (not (node-open? fe))
                          (formatting-remove-at! p fk)
                          (let ([fe-index (scope-node-index p fe flag-scope)])
                            (when (fx>= fe-index 0)
                              (let ([fb-index (furthest-block-index p fe-index)])
                                (if (fx< fb-index 0)
                                    (begin
                                      (pop-to! p fe-index)
                                      (formatting-remove-at! p fk))
                                    (begin
                                      (adopt! p fe fe-index fk fb-index)
                                      (outer (fx+ count 1))))))))))))))))

  ;; The index of the oldest special element newer than the element at k,
  ;; or -1.
  (define (furthest-block-index p k)
    (let ([stack (parser-stack p)]
          [top (parser-top p)])
      (let loop ([j (fx+ k 1)])
        (cond
          [(fx> j top) -1]
          [(flag? (vector-ref stack j) flag-special) j]
          [else (loop (fx+ j 1))]))))

  ;; One turn of the adoption agency's outer loop that has a furthest block:
  ;; fe is the formatting element at stack index fe-index and list index fk;
  ;; the furthest block is at stack index fb-index. The inner loop leaves #f
  ;; in the stack for the entries it removes until adopt-finish! compacts it.
  (define (adopt! p fe fe-index fk fb-index)
    (let* ([stack (parser-stack p)]
           [fb (vector-ref stack fb-index)]
           [common-ancestor (vector-ref stack (fx- fe-index 1))])
      (let inner ([count 1] [k (fx- fb-index 1)] [last-node fb] [bookmark fk] [moved? #f])
        (let ([node (vector-ref stack k)])
          (if (eq? node fe)
              (adopt-finish! p fe fe-index fb common-ancestor last-node bookmark)
              (let ([bookmark (if (and (fx> count 3) (node-formatting? node))
                                  (let ([r (formatting-index p node)])
                                    (formatting-remove-at! p r)
                                    (if (fx< r bookmark) (fx- bookmark 1) bookmark))
                                  bookmark)])
                (if (not (node-formatting? node))
                    (begin
                      (vector-set! stack k #f)
                      (closed! p node)
                      (inner (fx+ count 1) (fx- k 1) last-node bookmark moved?))
                    (let ([r (formatting-index p node)]
                          [new (clone-element node)])
                      (vector-set! (parser-formatting p) r new)
                      (node-formatting?-set! node #f)
                      (node-formatting?-set! new #t)
                      (vector-set! stack k new)
                      (node-open?-set! node #f)
                      (node-open?-set! new #t)
                      (detach! last-node)
                      (append-child! new last-node)
                      (inner (fx+ count 1) (fx- k 1) new (if moved? bookmark (fx+ r 1)) #t)))))))))

  (define (adopt-finish! p fe fe-index fb common-ancestor last-node bookmark)
    (appropriate-place! p common-ancestor)
    (detach! last-node)
    (let ([parent (parser-place-parent p)]
          [before (parser-place-before p)])
      (unless (or (inclusive-ancestor? last-node parent)
                  (and before (not (eq? (linked-parent before) parent))))
        (insert-before! parent last-node before)))
    (let ([new (clone-element fe)])
      (let move ()
        (let ([child (node-first fb)])
          (when child
            (detach! child)
            (append-child! new child)
            (move))))
      (append-child! (container-of fb) new)
      (let* ([r (formatting-index p fe)]
             [bookmark (if (fx< r bookmark) (fx- bookmark 1) bookmark)])
        (formatting-remove-at! p r)
        (formatting-insert-at! p bookmark new))
      (let ([stack (parser-stack p)]
            [top (parser-top p)])
        (let loop ([k fe-index] [w fe-index])
          (if (fx> k top)
              (begin
                (do ([j w (fx+ j 1)]) ((fx> j top))
                  (vector-set! stack j #f))
                (parser-top-set! p (fx- w 1)))
              (let ([entry (vector-ref stack k)])
                (cond
                  [(or (not entry) (eq? entry fe)) (loop (fx+ k 1) w)]
                  [(eq? entry fb)
                   (vector-set! stack w fb)
                   (vector-set! stack (fx+ w 1) new)
                   (loop (fx+ k 1) (fx+ w 2))]
                  [else
                   (vector-set! stack w entry)
                   (loop (fx+ k 1) (fx+ w 1))])))))
      (set-p-scope-from! p fe-index)
      (node-open?-set! fe #f)
      (node-open?-set! new #t)))

  ;; the "text" insertion mode

  (define (in-text p kind)
    (cond
      [(eq? kind 'characters) (insert-text! p (parser-text p))]
      [(eq? kind 'end-of-file)
       (pop! p)
       (parser-mode-set! p (parser-original-mode p))
       (dispatch p kind)]
      [(eq? kind 'end-tag)
       (pop! p)
       (parser-mode-set! p (parser-original-mode p))]
      [else (void)]))

  ;; the "in table" insertion mode

  (define (in-table p kind)
    (cond
      [(characters? kind)
       (let ([node (current p)])
         (if (or (is? node (atom table)) (is? node (atom tbody)) (is? node (atom template))
                 (is? node (atom tfoot)) (is? node (atom thead)) (is? node (atom tr)))
             (begin
               (parser-pending-set! p '())
               (parser-pending-space?-set! p #t)
               (parser-pending-start-set! p (html-token-start (parser-tokenizer p)))
               (parser-original-mode-set! p (parser-mode p))
               (parser-mode-set! p mode-in-table-text)
               (dispatch p kind))
             (in-table-anything p kind)))]
      [(other? kind) (insert-other! p kind #f)]
      [(eq? kind 'doctype) (void)]
      [(eq? kind 'start-tag)
       (atom-case (parser-tag p)
         [(caption)
          (clear-stack-back! p (list (atom table)))
          (formatting-push! p #f)
          (insert-token-element! p)
          (parser-mode-set! p mode-in-caption)]
         [(colgroup)
          (clear-stack-back! p (list (atom table)))
          (insert-token-element! p)
          (parser-mode-set! p mode-in-column-group)]
         [(col)
          (clear-stack-back! p (list (atom table)))
          (insert-implied-element! p (atom colgroup))
          (parser-mode-set! p mode-in-column-group)
          (dispatch p kind)]
         [(tbody tfoot thead)
          (clear-stack-back! p (list (atom table)))
          (insert-token-element! p)
          (parser-mode-set! p mode-in-table-body)]
         [(td th tr)
          (clear-stack-back! p (list (atom table)))
          (insert-implied-element! p (atom tbody))
          (parser-mode-set! p mode-in-table-body)
          (dispatch p kind)]
         [(table)
          (let ([k (scope-index p (atom table) flag-table-scope)])
            (when (fx>= k 0)
              (pop-to! p k)
              (reset-insertion-mode! p)
              (dispatch p kind)))]
         [(style script template) (in-head p kind)]
         [(input)
          (if (let ([type (attribute-value (token-attributes p) "type")])
                (and type (ascii-ci=? type "hidden")))
              (begin
                (insert-token-element! p)
                (pop! p))
              (in-table-anything p kind))]
         [(form)
          (let ([template? (parsing-template-contents? p)])
            (unless (and (parser-form p) (not template?))
              (let ([node (insert-token-element! p)])
                (unless template?
                  (parser-form-set! p node))
                (pop! p))))]
         [else (in-table-anything p kind)])]
      [(eq? kind 'end-tag)
       (atom-case (parser-tag p)
         [(table)
          (let ([k (scope-index p (atom table) flag-table-scope)])
            (when (fx>= k 0)
              (pop-to! p k)
              (reset-insertion-mode! p)))]
         [(body caption col colgroup html tbody td tfoot th thead tr) (void)]
         [(template) (in-head p kind)]
         [else (in-table-anything p kind)])]
      [(eq? kind 'end-of-file) (in-body p kind)]
      [else (in-table-anything p kind)]))

  (define (in-table-anything p kind)
    (parser-foster?-set! p #t)
    (in-body p kind)
    (parser-foster?-set! p #f))

  ;; the "in table text" insertion mode

  (define (in-table-text p kind)
    (cond
      [(eq? kind 'null-character) (void)]
      [(eq? kind 'characters)
       (let ([str (parser-text p)])
         (parser-pending-set! p (cons str (parser-pending p)))
         (when (and (parser-pending-space? p) (not (space-string? str)))
           (parser-pending-space?-set! p #f)))]
      [else
       (let ([pending (parser-pending p)])
         (unless (null? pending)
           (let ([str (if (null? (cdr pending))
                          (car pending)
                          (apply string-append (reverse pending)))])
             (parser-pending-set! p '())
             (if (parser-pending-space? p)
                 (insert-text! p str)
                 (begin
                   (parser-foster?-set! p #t)
                   (reconstruct-formatting! p)
                   (insert-text! p str)
                   (parser-frameset-ok?-set! p #f)
                   (parser-foster?-set! p #f))))))
       (parser-mode-set! p (parser-original-mode p))
       (dispatch p kind)]))

  ;; the "in caption" insertion mode

  (define (close-caption! p)
    (let ([k (scope-index p (atom caption) flag-table-scope)])
      (and (fx>= k 0)
           (begin
             (generate-implied-end-tags! p 0)
             (pop-until! p (atom caption))
             (clear-formatting-to-marker! p)
             (parser-mode-set! p mode-in-table)
             #t))))

  (define (in-caption p kind)
    (cond
      [(eq? kind 'start-tag)
       (atom-case (parser-tag p)
         [(caption col colgroup tbody td tfoot th thead tr)
          (when (close-caption! p)
            (dispatch p kind))]
         [else (in-body p kind)])]
      [(eq? kind 'end-tag)
       (atom-case (parser-tag p)
         [(caption) (close-caption! p)]
         [(table)
          (when (close-caption! p)
            (dispatch p kind))]
         [(body col colgroup html tbody td tfoot th thead tr) (void)]
         [else (in-body p kind)])]
      [else (in-body p kind)]))

  ;; the "in column group" insertion mode

  (define (in-column-group p kind)
    (cond
      [(characters? kind)
       (split-space p kind (lambda (space) (insert-text! p space))
         (lambda () (in-column-group-anything p kind)))]
      [(other? kind) (insert-other! p kind #f)]
      [(eq? kind 'doctype) (void)]
      [(eq? kind 'start-tag)
       (atom-case (parser-tag p)
         [(html) (in-body p kind)]
         [(col)
          (insert-token-element! p)
          (pop! p)]
         [(template) (in-head p kind)]
         [else (in-column-group-anything p kind)])]
      [(eq? kind 'end-tag)
       (atom-case (parser-tag p)
         [(colgroup)
          (when (current-is? p (atom colgroup))
            (pop! p)
            (parser-mode-set! p mode-in-table))]
         [(col) (void)]
         [(template) (in-head p kind)]
         [else (in-column-group-anything p kind)])]
      [(eq? kind 'end-of-file) (in-body p kind)]
      [else (in-column-group-anything p kind)]))

  (define (in-column-group-anything p kind)
    (when (current-is? p (atom colgroup))
      (pop! p)
      (parser-mode-set! p mode-in-table)
      (dispatch p kind)))

  ;; the "in table body" insertion mode

  (define table-body-context (list (atom tbody) (atom tfoot) (atom thead)))

  (define (in-table-body p kind)
    (define (close-section!)
      (clear-stack-back! p table-body-context)
      (pop! p)
      (parser-mode-set! p mode-in-table))
    (cond
      [(eq? kind 'start-tag)
       (atom-case (parser-tag p)
         [(tr)
          (clear-stack-back! p table-body-context)
          (insert-token-element! p)
          (parser-mode-set! p mode-in-row)]
         [(th td)
          (clear-stack-back! p table-body-context)
          (insert-implied-element! p (atom tr))
          (parser-mode-set! p mode-in-row)
          (dispatch p kind)]
         [(caption col colgroup tbody tfoot thead)
          (when (fx>= (scope-flag-index p flag-section flag-table-scope) 0)
            (close-section!)
            (dispatch p kind))]
         [else (in-table p kind)])]
      [(eq? kind 'end-tag)
       (let ([tag (parser-tag p)])
         (atom-case tag
           [(tbody tfoot thead)
            (when (in-scope? p tag flag-table-scope)
              (close-section!))]
           [(table)
            (when (fx>= (scope-flag-index p flag-section flag-table-scope) 0)
              (close-section!)
              (dispatch p kind))]
           [(body caption col colgroup html td th tr) (void)]
           [else (in-table p kind)]))]
      [else (in-table p kind)]))

  ;; the "in row" insertion mode

  (define (in-row p kind)
    (define (close-row!)
      (and (in-scope? p (atom tr) flag-table-scope)
           (begin
             (clear-stack-back! p (list (atom tr)))
             (pop! p)
             (parser-mode-set! p mode-in-table-body)
             #t)))
    (cond
      [(eq? kind 'start-tag)
       (atom-case (parser-tag p)
         [(th td)
          (clear-stack-back! p (list (atom tr)))
          (insert-token-element! p)
          (parser-mode-set! p mode-in-cell)
          (formatting-push! p #f)]
         [(caption col colgroup tbody tfoot thead tr)
          (when (close-row!)
            (dispatch p kind))]
         [else (in-table p kind)])]
      [(eq? kind 'end-tag)
       (let ([tag (parser-tag p)])
         (atom-case tag
           [(tr) (close-row!)]
           [(table)
            (when (close-row!)
              (dispatch p kind))]
           [(tbody tfoot thead)
            (when (and (in-scope? p tag flag-table-scope) (close-row!))
              (dispatch p kind))]
           [(body caption col colgroup html td th) (void)]
           [else (in-table p kind)]))]
      [else (in-table p kind)]))

  ;; the "in cell" insertion mode

  (define (close-cell! p)
    (generate-implied-end-tags! p 0)
    (let loop ()
      (when (fx>= (parser-top p) 0)
        (unless (flag? (pop! p) flag-cell)
          (loop))))
    (clear-formatting-to-marker! p)
    (parser-mode-set! p mode-in-row))

  (define (in-cell p kind)
    (cond
      [(eq? kind 'end-tag)
       (let ([tag (parser-tag p)])
         (atom-case tag
           [(td th)
            (when (in-scope? p tag flag-table-scope)
              (generate-implied-end-tags! p 0)
              (pop-until! p tag)
              (clear-formatting-to-marker! p)
              (parser-mode-set! p mode-in-row))]
           [(body caption col colgroup html) (void)]
           [(table tbody tfoot thead tr)
            (when (in-scope? p tag flag-table-scope)
              (close-cell! p)
              (dispatch p kind))]
           [else (in-body p kind)]))]
      [(eq? kind 'start-tag)
       (atom-case (parser-tag p)
         [(caption col colgroup tbody td tfoot th thead tr)
          (when (fx>= (scope-flag-index p flag-cell flag-table-scope) 0)
            (close-cell! p)
            (dispatch p kind))]
         [else (in-body p kind)])]
      [else (in-body p kind)]))

  ;; the "in template" insertion mode

  (define (in-template p kind)
    (define (switch! mode)
      (let ([modes (parser-template-modes p)])
        (parser-template-modes-set! p (cons mode (if (pair? modes) (cdr modes) modes))))
      (parser-mode-set! p mode)
      (dispatch p kind))
    (cond
      [(eq? kind 'start-tag)
       (atom-case (parser-tag p)
         [(base basefont bgsound link meta noframes script style template title)
          (in-head p kind)]
         [(caption colgroup tbody tfoot thead) (switch! mode-in-table)]
         [(col) (switch! mode-in-column-group)]
         [(tr) (switch! mode-in-table-body)]
         [(td th) (switch! mode-in-row)]
         [else (switch! mode-in-body)])]
      [(eq? kind 'end-tag)
       (when (fx= (parser-tag p) (atom template))
         (in-head p kind))]
      [(eq? kind 'end-of-file)
       (when (fx> (parser-templates p) 0)
         (pop-until! p (atom template))
         (clear-formatting-to-marker! p)
         (let ([modes (parser-template-modes p)])
           (when (pair? modes)
             (parser-template-modes-set! p (cdr modes))))
         (reset-insertion-mode! p)
         (dispatch p kind))]
      [else (in-body p kind)]))

  ;; the "after body" insertion mode

  ;; Processes whitespace as in body, keeping the rest of the text.
  (define (space-in-body! p space)
    (let ([saved (parser-text p)])
      (parser-text-set! p space)
      (in-body p 'characters)
      (parser-text-set! p saved)))

  (define (after-body p kind)
    (cond
      [(characters? kind)
       (split-space p kind (lambda (space) (space-in-body! p space))
         (lambda () (after-body-anything p kind)))]
      [(other? kind) (insert-other! p kind (vector-ref (parser-stack p) 0))]
      [(eq? kind 'doctype) (void)]
      [(eq? kind 'start-tag)
       (if (fx= (parser-tag p) (atom html))
           (in-body p kind)
           (after-body-anything p kind))]
      [(eq? kind 'end-tag)
       (if (fx= (parser-tag p) (atom html))
           (unless (parser-context p)
             (parser-mode-set! p mode-after-after-body))
           (after-body-anything p kind))]
      [(eq? kind 'end-of-file) (void)]
      [else (after-body-anything p kind)]))

  (define (after-body-anything p kind)
    (parser-mode-set! p mode-in-body)
    (dispatch p kind))

  ;; the "in frameset" and "after frameset" insertion modes

  (define (insert-space-only! p kind)
    (when (eq? kind 'characters)
      (let ([str (only-space (parser-text p))])
        (unless (fx= (string-length str) 0)
          (insert-text! p str)))))

  (define (in-frameset p kind)
    (cond
      [(characters? kind) (insert-space-only! p kind)]
      [(other? kind) (insert-other! p kind #f)]
      [(eq? kind 'start-tag)
       (atom-case (parser-tag p)
         [(html) (in-body p kind)]
         [(frameset) (insert-token-element! p)]
         [(frame)
          (insert-token-element! p)
          (pop! p)]
         [(noframes) (in-head p kind)]
         [else (void)])]
      [(eq? kind 'end-tag)
       (when (and (fx= (parser-tag p) (atom frameset)) (fx> (parser-top p) 0))
         (pop! p)
         (unless (or (parser-context p) (current-is? p (atom frameset)))
           (parser-mode-set! p mode-after-frameset)))]
      [else (void)]))

  (define (after-frameset p kind)
    (cond
      [(characters? kind) (insert-space-only! p kind)]
      [(other? kind) (insert-other! p kind #f)]
      [(eq? kind 'start-tag)
       (atom-case (parser-tag p)
         [(html) (in-body p kind)]
         [(noframes) (in-head p kind)]
         [else (void)])]
      [(eq? kind 'end-tag)
       (when (fx= (parser-tag p) (atom html))
         (parser-mode-set! p mode-after-after-frameset))]
      [else (void)]))

  ;; the "after after body" and "after after frameset" insertion modes

  (define (after-after-body p kind)
    (cond
      [(other? kind) (insert-other! p kind (parser-document p))]
      [(eq? kind 'doctype) (in-body p kind)]
      [(characters? kind)
       (split-space p kind (lambda (space) (space-in-body! p space))
         (lambda () (after-body-anything p kind)))]
      [(and (eq? kind 'start-tag) (fx= (parser-tag p) (atom html))) (in-body p kind)]
      [(eq? kind 'end-of-file) (void)]
      [else (after-body-anything p kind)]))

  (define (after-after-frameset p kind)
    (cond
      [(other? kind) (insert-other! p kind (parser-document p))]
      [(eq? kind 'characters)
       (let ([str (only-space (parser-text p))])
         (unless (fx= (string-length str) 0)
           (parser-text-set! p str)
           (in-body p kind)))]
      [(eq? kind 'start-tag)
       (atom-case (parser-tag p)
         [(html) (in-body p kind)]
         [(noframes) (in-head p kind)]
         [else (void)])]
      [else (void)]))

  ;; foreign content

  (define (breakout-start-tag? p)
    (or (foreign-content-breakout-element? (parser-tag-name p))
        (and (fx= (parser-tag p) (atom font))
             (exists (lambda (a) (foreign-content-breakout-font-attribute? (html-attribute-name a)))
                     (token-attributes p)))))

  (define (in-foreign-content p kind)
    (cond
      [(eq? kind 'null-character) (insert-text! p (string #\xfffd))]
      [(eq? kind 'characters)
       (let ([str (parser-text p)])
         (insert-text! p str)
         (when (and (parser-frameset-ok? p) (not (space-string? str)))
           (parser-frameset-ok?-set! p #f)))]
      [(other? kind) (insert-other! p kind #f)]
      [(eq? kind 'doctype) (void)]
      [(eq? kind 'start-tag)
       (if (breakout-start-tag? p)
           (foreign-breakout! p kind)
           (let ([node (insert-foreign-element! p (node-namespace (adjusted-current p)))])
             (when (html-token-self-closing? (parser-tokenizer p))
               (pop! p))
             node))]
      [(eq? kind 'end-tag)
       (let ([tag (parser-tag p)])
         (cond
           [(or (fx= tag (atom br)) (fx= tag (atom p))) (foreign-breakout! p kind)]
           [(and (fx= tag (atom script))
                 (let ([node (current p)])
                   (and (eq? (node-namespace node) 'svg) (fx= (node-atom node) (atom script)))))
            (pop! p)]
           [else (foreign-end-tag! p kind tag (parser-tag-name p))]))]
      [else (process-in-mode p kind)]))

  ;; Pops until the current node is HTML or an integration point, then
  ;; processes the token as HTML content.
  (define (foreign-breakout! p kind)
    (let loop ()
      (let ([node (current p)])
        (unless (or (eq? (node-namespace node) 'html)
                    (flag? node (fxior flag-text-point flag-html-point)))
          (pop! p)
          (loop))))
    (process-in-mode p kind))

  ;; "Any other end tag" in foreign content.
  (define (foreign-end-tag! p kind tag name)
    (let ([stack (parser-stack p)])
      (let loop ([k (parser-top p)])
        (unless (fx= k 0)
          (let ([node (vector-ref stack k)])
            (if (named? node tag name)
                (pop-to! p k)
                (let ([k (fx- k 1)])
                  (if (eq? (node-namespace (vector-ref stack k)) 'html)
                      (process-in-mode p kind)
                      (loop k)))))))))

  ;; running

  (define (process-token! p kind)
    (let ([kind (if (and (eq? kind 'characters)
                         (fx> (string-length (parser-text p)) 0)
                         (char=? (string-ref (parser-text p) 0) #\nul))
                    'null-character
                    kind)])
      (if (parser-skip-newline? p)
          (begin
            (parser-skip-newline?-set! p #f)
            (if (and (eq? kind 'characters)
                     (fx> (string-length (parser-text p)) 0)
                     (char=? (string-ref (parser-text p) 0) #\newline))
                (let ([str (parser-text p)])
                  (unless (fx= (string-length str) 1)
                    (parser-text-set! p (substring str 1 (string-length str)))
                    (dispatch p kind)))
                (dispatch p kind)))
          (dispatch p kind))))

  (define (run! p)
    (let ([tz (parser-tokenizer p)])
      (let loop ()
        (let ([kind (html-tokenizer-next! tz)])
          (case kind
            [(characters) (parser-text-set! p (html-token-data tz))]
            [(start-tag end-tag)
             (let ([name (html-token-name tz)])
               (parser-tag-name-set! p name)
               (parser-tag-set! p (name-atom name)))]
            [else (void)])
          (process-token! p kind)
          (unless (eq? kind 'end-of-file)
            (html-tokenizer-cdata-allowed-set! tz
              (and (fx>= (parser-top p) 0)
                   (not (eq? (node-namespace (adjusted-current p)) 'html))))
            (loop))))))

  ;; freezing

  (define (text-string data)
    (if (string? data) data (apply string-append (reverse data))))

  (define (leaf-text-append! leaf str)
    (let ([data (leaf-data leaf)])
      (leaf-data-set! leaf (if (string? data) (list str data) (cons str data)))))

  ;; The (html tree) children of parent, adjacent text merged. Each child is
  ;; unlinked once frozen, so that the collections the frozen tree's
  ;; allocation causes do not copy the nodes it replaces.
  (define (freeze-children p parent)
    (let ([last (node-last parent)])
      (node-first-set! parent #f)
      (node-last-set! parent #f)
      (let loop ([node last] [result '()] [texts '()])
        (define (flush)
          (if (null? texts)
              result
              (cons (make-html-text (if (null? (cdr texts)) (car texts) (apply string-append texts)))
                    result)))
        (if (not node)
            (flush)
            (let ([previous (linked-previous node)])
              (when previous (linked-next-set! previous #f))
              (cond
                [(node? node) (loop previous (cons (freeze-element p node) (flush)) '())]
                [(leaf-text? node) (loop previous result (cons (text-string (leaf-data node)) texts))]
                [else (loop previous (cons (leaf-data node) (flush)) '())]))))))

  (define (freeze-element p node)
    (make-html-element (node-namespace node) (node-name node) (merged-attributes p node)
      (if (is? node (atom template))
          (list (make-html-template-contents (freeze-children p (node-contents node))))
          (freeze-children p node))))

  ;; Drops what the parse needed and the frozen tree does not, so that the
  ;; collector need not copy it while the tree is frozen.
  (define (release-parse-state! p)
    (parser-tokenizer-set! p #f)
    (parser-stack-set! p '#())
    (parser-formatting-set! p '#())
    (parser-head-set! p #f)
    (parser-form-set! p #f)
    (parser-context-set! p #f)
    (parser-place-parent-set! p #f)
    (parser-place-before-set! p #f)
    (parser-sorted-set! p #f))

  ;; entry points

  (define (check-options who options)
    (unless (and (enum-set? options)
                 (enum-set-subset? options (enum-set-universe (html-read-options))))
      (assertion-violationf who "~s is not a set of html-read-options" options)))

  ;; The UTF-8 bytes of source and the index of the first one to read: a byte
  ;; order mark leading bytes is skipped, as decoding UTF-8 does; a string
  ;; is already decoded.
  (define (source-bytes who source)
    (cond
      [(bytevector? source)
       (values source
         (if (and (fx>= (bytevector-length source) 3)
                  (fx= (bytevector-u8-ref source 0) #xef)
                  (fx= (bytevector-u8-ref source 1) #xbb)
                  (fx= (bytevector-u8-ref source 2) #xbf))
             3
             0))]
      [(string? source) (values (string->utf8 source) 0)]
      [else (assertion-violationf who "~s is neither a bytevector nor a string" source)]))

  ;; Reports the nesting limit's offset in characters for string input.
  (define (with-string-offsets source thunk)
    (if (string? source)
        (guard (c [(html-nesting-limit-condition? c)
                   (raise (string-offset-condition c (string->utf8 source)))])
          (thunk))
        (thunk)))

  (define (string-offset-condition c bytes)
    (let* ([offset (html-nesting-limit-offset c)]
           [characters (let loop ([k 0] [count 0])
                         (if (fx= k offset)
                             count
                             (loop (fx+ k 1)
                               (if (fx= (fxand (bytevector-u8-ref bytes k) #xc0) #x80)
                                   count
                                   (fx+ count 1)))))])
      (condition
        (make-html-nesting-limit-condition characters)
        (make-who-condition (condition-who c))
        (make-message-condition
          (format "elements nested deeper than ~a at character ~a" max-open-elements characters))
        (make-irritants-condition (list characters)))))

  (define read-html
    (case-lambda
      [(source) (read-html source (html-read-options))]
      [(source options)
       (check-options 'read-html options)
       (let-values ([(bytes start) (source-bytes 'read-html source)])
         (with-string-offsets source
           (lambda ()
             (let ([p (new-parser 'read-html (make-html-tokenizer bytes start)
                        (enum-set-member? 'scripting options))])
               (run! p)
               (release-parse-state! p)
               (make-html-document (freeze-children p (parser-document p)))))))]))

  ;; HTML §13.4, the tokenizer state for the content of a context element.
  (define (context-state name scripting?)
    (atom-case (name-atom name)
      [(title textarea) (html-tokenizer-state rcdata)]
      [(style xmp iframe noembed noframes) (html-tokenizer-state rawtext)]
      [(script) (html-tokenizer-state script-data)]
      [(noscript) (if scripting? (html-tokenizer-state rawtext) (html-tokenizer-state data))]
      [(plaintext) (html-tokenizer-state plaintext)]
      [else (html-tokenizer-state data)]))

  ;; context is an HTML element's name or an html-element.
  (define read-html-fragment
    (case-lambda
      [(source context) (read-html-fragment source context (html-read-options))]
      [(source context options)
       (check-options 'read-html-fragment options)
       (unless (or (and (string? context) (fx> (string-length context) 0)) (html-element? context))
         (assertion-violationf 'read-html-fragment
           "~s is neither an element name nor an html-element" context))
       (let-values ([(bytes start) (source-bytes 'read-html-fragment source)])
         (with-string-offsets source
           (lambda ()
             (let* ([scripting? (enum-set-member? 'scripting options)]
                    [tz (make-html-tokenizer bytes start)]
                    [p (new-parser 'read-html-fragment tz scripting?)]
                    [namespace (if (string? context) 'html (html-element-namespace context))]
                    [name (if (string? context) context (html-element-name context))]
                    [attributes (if (string? context) '() (html-element-attributes context))]
                    [lower-name (list->string (map ascii-downcase-char (string->list name)))]
                    [tag (name-atom lower-name)]
                    [element (new-element namespace tag
                               (if (eq? namespace 'html)
                                   (html-element-flags tag)
                                   (foreign-element-flags namespace name
                                     (attribute-value attributes "encoding")))
                               name attributes)]
                    [root (insert-implied-root p)])
               (parser-context-set! p element)
               (when (eq? namespace 'html)
                 (html-tokenizer-state-set! tz (context-state lower-name scripting?))
                 (when (fx= tag (atom template))
                   (parser-template-modes-set! p (list mode-in-template)))
                 (when (fx= tag (atom form))
                   (parser-form-set! p element)))
               (reset-insertion-mode! p)
               (html-tokenizer-cdata-allowed-set! tz (not (eq? namespace 'html)))
               (run! p)
               (release-parse-state! p)
               (freeze-children p root)))))]))

  (define (insert-implied-root p)
    (let ([root (new-element 'html (atom html) (html-element-flags (atom html))
                  (atom-name (atom html)) '())])
      (append-child! (parser-document p) root)
      (push! p root)
      root)))
