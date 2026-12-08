#!chezscheme
(library (html names)
  (export known-atom-count atom-name name-atom bytes-atom atom atom-case
    pairwise-attribute-limit unique-by-name)
  (import (chezscheme) (html rules))

  ;; Atoms number the names the tree builder dispatches on and the names
  ;; most tags carry, so that the tokenizer can share one string per name and
  ;; the tree builder can index tables by name. Atom 0 is any other name.
  ;; The order comes from (html rules) when this library is expanded, so the
  ;; numbers that atom and atom-case put in code agree with known-names.
  (meta define known-name-list
    (let ([seen (make-hashtable string-hash string=?)])
      (let loop ([names (append (vector->list html-element-names)
                                '("annotation-xml" "desc" "foreignobject" "malignmark"
                                  "mglyph" "mi" "mn" "mo" "ms" "mtext")
                                (vector->list html-attribute-names))]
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

  (define (bucket length first last)
    (fxand (fx+ (fx* length 7) (fx* first 3) last) 511))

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

  ;; ASCII upper case in the bytes matches the lower case of known names.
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

  ;; Chez's string-hash reads only some characters of a string longer than
  ;; 16 and is not seeded (s/newhash.ss, string-hash), so untrusted names can
  ;; be chosen to collide in a hashtable. Past this many, names are sorted
  ;; instead, which no choice of names slows.
  (define pairwise-attribute-limit 16)

  ;; The items, in order, without those whose name (by name-of) an earlier
  ;; one has.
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
        [(_ name) (identifier? #'name) (expand-time-atom 'atom x #'name)])))

  ;; (atom-case expr [(name ...) body ...] ... [else body ...]): case over
  ;; atoms by name. A table from atom to clause and a binary search over
  ;; clauses replace case's tests of each key in turn, which the tree
  ;; builder's clauses of tens of names make slow.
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
