#!chezscheme
(library (html names)
  (export known-atom-count atom-name name-atom bytes-atom atom atom-case
    pairwise-attribute-limit unique-by-name
    random-key keyed-string-hash make-name-interner name-bytes-hash interned-bytes-atom
    intern-new-name! intern-name-string! interned-name)
  (import (chezscheme) (html rules))

  ;; Atoms number the names the tree builder dispatches on and the names
  ;; most tags carry, so that the tokenizer can share one string per name and
  ;; the tree builder can index tables by name. Atom 0 is any other name.
  ;; The order comes from (html rules) when this library is expanded, so the
  ;; numbers that atom and atom-case put in code agree with known-names.
  (meta define known-name-list
    (let ([seen (make-hashtable string-hash string=?)])
      (let loop ([names (append (vector->list html-element-names)
                                (vector->list html-obsolete-element-names)
                                '("annotation-xml" "desc" "foreignobject" "image" "malignmark"
                                  "mglyph" "mi" "mn" "mo" "ms" "mtext" "param")
                                (vector->list html-attribute-names)
                                (vector->list html-event-handler-attribute-names)
                                ;; Outside the indexes, but still found in pages or read
                                ;; by the tree builder.
                                '("align" "background" "bgcolor" "border" "cellpadding"
                                  "cellspacing" "clear" "encoding" "face" "frameborder"
                                  "hspace" "language" "marginheight" "marginwidth" "noshade"
                                  "nowrap" "onabort" "role" "rules" "scrolling" "text"
                                  "valign" "vlink" "vspace" "xmlns"))]
                 [out '()])
        (cond
          [(null? names) (reverse out)]
          [(hashtable-contains? seen (car names)) (loop (cdr names) out)]
          [else
           (hashtable-set! seen (car names) #t)
           (loop (cdr names) (cons (car names) out))]))))

  (meta define (expand-time-atom who form name)
    (let ([str (symbol->string (syntax->datum name))])
      (let loop ([names known-name-list] [k 1])
        (cond
          [(null? names) (syntax-violation who "not a known HTML name" form name)]
          [(string=? (car names) str) k]
          [else (loop (cdr names) (fx+ k 1))]))))

  (define-syntax known-name-literal
    (lambda (x)
      (syntax-case x ()
        [(k) (with-syntax ([names (datum->syntax #'k (list->vector known-name-list))])
               #''names)])))

  ;; Index 0 is unused, so that an atom indexes the vector directly.
  (define known-names
    (let* ([names (known-name-literal)]
           [v (make-vector (fx+ (vector-length names) 1) #f)])
      (do ([k 0 (fx+ k 1)]) ((fx= k (vector-length names)) v)
        (vector-set! v (fx+ k 1) (string->immutable-string (vector-ref names k))))))

  (define known-atom-count (fx- (vector-length known-names) 1))

  (define (atom-name a) (vector-ref known-names a))

  (define (bucket n first-byte last-byte)
    (fxand (fx+ (fx* n 7) (fx* first-byte 3) last-byte) 511))

  (define buckets
    (let ([v (make-vector 512 '())])
      (do ([a 1 (fx+ a 1)]) ((fx> a known-atom-count) v)
        (let* ([name (atom-name a)]
               [n (string-length name)]
               [k (bucket n (char->integer (string-ref name 0))
                    (char->integer (string-ref name (fx- n 1))))])
          (vector-set! v k (cons a (vector-ref v k)))))))

  (define (name-atom name)
    (let ([n (string-length name)])
      (if (fx= n 0)
          0
          (let loop ([atoms (vector-ref buckets
                              (bucket n (char->integer (string-ref name 0))
                                (char->integer (string-ref name (fx- n 1)))))])
            (cond
              [(null? atoms) 0]
              [(let ([known (atom-name (car atoms))])
                 (or (eq? known name) (string=? known name)))
               (car atoms)]
              [else (loop (cdr atoms))])))))

  (define (fold-byte b)
    (if (and (fx>= b 65) (fx<= b 90)) (fx+ b 32) b))

  (define (bytes-atom bytes s e)
    (let ([n (fx- e s)])
      (if (fx= n 0)
          0
          (let loop ([atoms (vector-ref buckets
                              (bucket n (fold-byte (bytevector-u8-ref bytes s))
                                (fold-byte (bytevector-u8-ref bytes (fx- e 1)))))])
            (cond
              [(null? atoms) 0]
              [(let ([known (atom-name (car atoms))])
                 (and (fx= (string-length known) n)
                      (let match ([k 0])
                        (or (fx= k n)
                            (and (fx= (fold-byte (bytevector-u8-ref bytes (fx+ s k)))
                                      (char->integer (string-ref known k)))
                                 (match (fx+ k 1)))))))
               (car atoms)]
              [else (loop (cdr atoms))])))))

  ;; Keys are drawn from a generator seeded once per process from
  ;; /dev/urandom, so that input cannot be written to collide in a parse's
  ;; tables; the clock seeds it where that file is missing.
  (define random-key
    (let ([generator #f] [mutex (make-mutex)])
      (define (initial-seed)
        (if (file-exists? "/dev/urandom")
            (call-with-port (open-file-input-port "/dev/urandom")
              (lambda (port)
                (let ([bytes (get-bytevector-n port 7)])
                  (bytevector-uint-ref bytes 0 (endianness little) 7))))
            (let ([t (current-time)])
              (+ (* (time-second t) 1000000000) (time-nanosecond t)))))
      (lambda ()
        (with-mutex mutex
          (unless generator
            (set! generator (make-pseudo-random-generator))
            (pseudo-random-generator-seed! generator (initial-seed)))
          (fxior 1 (pseudo-random-generator-next! generator (expt 2 59)))))))

  (define (keyed-string-hash key seed str)
    (let ([n (string-length str)])
      (let loop ([k 0] [h (fxxor seed key)])
        (if (fx= k n)
            (mix h key)
            (loop (fx+ k 1) (fx*/wraparound (fxxor h (char->integer (string-ref str k))) key))))))

  (define-record-type name-interner
    (sealed #t)
    (fields key (mutable buckets) (mutable keys) (mutable names) (mutable hashes)
      (mutable count))
    (protocol
      (lambda (new)
        (lambda ()
          (new (random-key) (make-vector 64 '()) (make-vector 64 #f) (make-vector 64 #f)
            (make-fxvector 64 0) 0)))))

  (define (mix h key)
    (let ([h (fx*/wraparound (fxxor h (fxsrl (fxand h (most-positive-fixnum)) 29)) key)])
      (fxand (fxxor h (fxsrl (fxand h (most-positive-fixnum)) 32)) (most-positive-fixnum))))

  (define (folded-bytes-hash key bytes s e)
    (let loop ([k s] [h key])
      (if (fx= k e)
          (mix h key)
          (let ([b (bytevector-u8-ref bytes k)])
            (if (fx= b 0)
                -1
                (loop (fx+ k 1) (fx*/wraparound (fxxor h (fold-byte b)) key)))))))

  (define (table-lookup table hash same?)
    (let ([buckets (name-interner-buckets table)])
      (let loop ([atoms (vector-ref buckets (fxand hash (fx- (vector-length buckets) 1)))])
        (cond
          [(null? atoms) #f]
          [(same? (vector-ref (name-interner-keys table) (fx- (car atoms) (fx+ known-atom-count 1))))
           (car atoms)]
          [else (loop (cdr atoms))]))))

  (define (table-add! table hash key name)
    (let* ([k (name-interner-count table)]
           [new-atom (fx+ known-atom-count 1 k)])
      (when (fx= k (vector-length (name-interner-keys table)))
        (table-grow! table))
      (vector-set! (name-interner-keys table) k key)
      (vector-set! (name-interner-names table) k name)
      (fxvector-set! (name-interner-hashes table) k hash)
      (name-interner-count-set! table (fx+ k 1))
      (let* ([buckets (name-interner-buckets table)]
             [b (fxand hash (fx- (vector-length buckets) 1))])
        (vector-set! buckets b (cons new-atom (vector-ref buckets b))))
      new-atom))

  (define (table-grow! table)
    (let* ([n (vector-length (name-interner-keys table))]
           [size (fx* 2 n)])
      (define (copy old new)
        (do ([k 0 (fx+ k 1)]) ((fx= k n) new)
          (vector-set! new k (vector-ref old k))))
      (name-interner-keys-set! table (copy (name-interner-keys table) (make-vector size #f)))
      (name-interner-names-set! table (copy (name-interner-names table) (make-vector size #f)))
      (let ([hashes (make-fxvector size 0)])
        (do ([k 0 (fx+ k 1)]) ((fx= k n))
          (fxvector-set! hashes k (fxvector-ref (name-interner-hashes table) k)))
        (name-interner-hashes-set! table hashes))
      (let ([buckets (make-vector size '())])
        (do ([k 0 (fx+ k 1)]) ((fx= k n))
          (let ([b (fxand (fxvector-ref (name-interner-hashes table) k) (fx- size 1))])
            (vector-set! buckets b (cons (fx+ known-atom-count 1 k) (vector-ref buckets b)))))
        (name-interner-buckets-set! table buckets))))

  (define (name-bytes-hash table bytes s e)
    (folded-bytes-hash (name-interner-key table) bytes s e))

  (define (interned-bytes-atom table hash bytes s e)
    (define (same? key)
      (and (fx= (bytevector-length key) (fx- e s))
           (let loop ([k 0])
             (or (fx= k (fx- e s))
                 (and (fx= (bytevector-u8-ref key k) (fold-byte (bytevector-u8-ref bytes (fx+ s k))))
                      (loop (fx+ k 1)))))))
    (let ([buckets (name-interner-buckets table)]
          [keys (name-interner-keys table)])
      (let loop ([atoms (vector-ref buckets (fxand hash (fx- (vector-length buckets) 1)))])
        (cond
          [(null? atoms) #f]
          [(same? (vector-ref keys (fx- (car atoms) (fx+ known-atom-count 1)))) (car atoms)]
          [else (loop (cdr atoms))]))))

  (define (intern-new-name! table hash name)
    (let ([name (string->immutable-string name)])
      (table-add! table hash (string->utf8 name) name)))

  (define (intern-name-string! table name)
    (let ([known (name-atom name)])
      (if (fx> known 0)
          known
          (let* ([key (string->utf8 name)]
                 [hash (let loop ([k 0] [h (name-interner-key table)])
                         (if (fx= k (bytevector-length key))
                             (mix h (name-interner-key table))
                             (loop (fx+ k 1)
                               (fx*/wraparound (fxxor h (bytevector-u8-ref key k))
                                 (name-interner-key table)))))])
            (or (table-lookup table hash (lambda (other) (bytevector=? other key)))
                (table-add! table hash key (string->immutable-string name)))))))

  (define (interned-name table a)
    (if (fx<= a known-atom-count)
        (atom-name a)
        (vector-ref (name-interner-names table) (fx- a (fx+ known-atom-count 1)))))

  ;; Chez's string-hash reads only some characters of a string longer than
  ;; 16 and is not seeded (s/newhash.ss, string-hash), so untrusted names can
  ;; be chosen to collide in a hashtable. Past this many, names are sorted
  ;; instead, which no choice of names slows.
  (define pairwise-attribute-limit 16)

  (define (unique-by-name items name-of)
    (if (fx<= (length items) pairwise-attribute-limit)
        (let loop ([items items] [kept '()])
          (cond
            [(null? items) (reverse kept)]
            [(exists (lambda (item) (string=? (name-of item) (name-of (car items)))) kept)
             (loop (cdr items) kept)]
            [else (loop (cdr items) (cons (car items) kept))]))
        (let* ([items (list->vector items)]
               [n (vector-length items)]
               [by-name (let ([indexes (make-vector n)])
                          (do ([k 0 (fx+ k 1)]) ((fx= k n))
                            (vector-set! indexes k k))
                          (vector-sort!
                            (lambda (i j)
                              (let ([a (name-of (vector-ref items i))]
                                    [b (name-of (vector-ref items j))])
                                (or (string<? a b) (and (string=? a b) (fx< i j)))))
                            indexes)
                          indexes)]
               [keep (make-bytevector n 0)])
          (do ([k 0 (fx+ k 1)]) ((fx= k n))
            (let ([i (vector-ref by-name k)])
              (when (or (fx= k 0)
                        (not (string=? (name-of (vector-ref items i))
                                       (name-of (vector-ref items (vector-ref by-name (fx- k 1)))))))
                (bytevector-u8-set! keep i 1))))
          (let loop ([k (fx- n 1)] [out '()])
            (cond
              [(fx< k 0) out]
              [(fx= (bytevector-u8-ref keep k) 1) (loop (fx- k 1) (cons (vector-ref items k) out))]
              [else (loop (fx- k 1) out)])))))

  (define-syntax atom
    (lambda (x)
      (syntax-case x ()
        [(_ name) (identifier? #'name) (expand-time-atom 'atom x #'name)]
        [_ (syntax-violation 'atom "expected (atom name)" x)])))

  ;; A table from atom to clause and a binary search over clauses replace
  ;; case's tests of each key in turn, which the tree builder's clauses of
  ;; tens of names make slow.
  (define-syntax atom-case
    (lambda (x)
      (define (clause-index-table clauses-names else-index)
        (let ([table (make-bytevector (fx+ (length known-name-list) 1) else-index)])
          (let loop ([clauses clauses-names] [k 0])
            (unless (null? clauses)
              (for-each
                (lambda (name) (bytevector-u8-set! table (expand-time-atom 'atom-case x name) k))
                (car clauses))
              (loop (cdr clauses) (fx+ k 1))))
          table))
      (define (dispatch index bodies lo hi)
        (if (fx= lo hi)
            (list-ref bodies lo)
            (let ([mid (fxquotient (fx+ lo hi 1) 2)])
              #`(if (fx< #,index #,mid)
                    #,(dispatch index bodies lo (fx- mid 1))
                    #,(dispatch index bodies mid hi)))))
      (syntax-case x (else)
        [(_ e [(name ...) body1 body2 ...] ... [else ebody1 ebody2 ...])
         (let* ([names #'((name ...) ...)]
                [else-index (length names)])
           (unless (fx< else-index 255)
             (syntax-violation 'atom-case "too many clauses" x))
           (with-syntax ([table (clause-index-table names else-index)])
             #`(let* ([a e]
                      [index (if (and (fx> a 0) (fx< a (bytevector-length 'table)))
                                 (bytevector-u8-ref 'table a)
                                 #,else-index)])
                 #,(dispatch #'index
                     (append (map (lambda (body) #`(begin #,@body)) #'((body1 body2 ...) ...))
                       (list #'(begin ebody1 ebody2 ...)))
                     0 else-index))))]
        [_ (syntax-violation 'atom-case
             "expected (atom-case expression [(name ...) body ...] ... [else body ...])" x)]))))
