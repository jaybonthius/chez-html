#!chezscheme
(library (html tokenizer)
  (export
    ;; Tokenizer
    make-html-tokenizer html-tokenizer? html-tokenizer-next!
    ;; The current token
    html-token-kind html-token-start html-token-name html-token-attributes
    html-token-self-closing? html-token-data html-token-public-id html-token-system-id
    html-token-force-quirks?
    ;; State a tree builder sets between tokens
    html-tokenizer-state html-tokenizer-states html-tokenizer-state-set!
    html-tokenizer-last-start-tag-set! html-tokenizer-cdata-allowed-set!)
  (import (chezscheme) (html entities) (html names) (html tree))

  (define-enumeration html-tokenizer-state
    (data rcdata rawtext script-data plaintext cdata-section)
    html-tokenizer-states)

  (define state-data 0)
  (define state-rcdata 1)
  (define state-rawtext 2)
  (define state-script-data 3)
  (define state-plaintext 4)
  (define state-cdata-section 5)

  ;; The input is copied with a 0 byte after it, so that scanning loops stop
  ;; at a byte class instead of testing the index on every byte; a 0 byte is
  ;; also valid input (U+0000), so a loop that stops at one tells the two
  ;; apart by its index. Lookahead compares one byte at a time and stops at
  ;; the first mismatch, so it never reads past the sentinel.
  (define-record-type (tokenizer make-tokenizer html-tokenizer?)
    (sealed #t)
    (fields buf end offset
      (mutable position)
      (mutable state) (mutable last-start-tag) (mutable cdata-allowed?)
      (mutable scratch) (mutable fill)
      (mutable kind html-token-kind token-kind-set!)
      (mutable start token-start token-start-set!)
      (mutable name html-token-name token-name-set!)
      (mutable attributes html-token-attributes token-attributes-set!)
      (mutable self-closing? html-token-self-closing? token-self-closing?-set!)
      (mutable data html-token-data token-data-set!)
      (mutable public-id html-token-public-id token-public-id-set!)
      (mutable system-id html-token-system-id token-system-id-set!)
      (mutable force-quirks? html-token-force-quirks? token-force-quirks?-set!)))

  ;; A byte order mark is the input byte stream's to remove, when it sniffs
  ;; the encoding; the tokenizer passes U+FEFF through as a character.
  (define make-html-tokenizer
    (case-lambda
      [(bytes) (make-html-tokenizer bytes 0)]
      [(bytes start)
       (unless (bytevector? bytes)
         (assertion-violationf 'make-html-tokenizer "~s is not a bytevector" bytes))
       (unless (and (fixnum? start) (fx<= 0 start (bytevector-length bytes)))
         (assertion-violationf 'make-html-tokenizer "~s is not an index of ~s" start bytes))
       (let* ([end (fx- (bytevector-length bytes) start)]
              [buf (make-bytevector (fx+ end 1) 0)])
         (bytevector-copy! bytes start buf 0 end)
         (make-tokenizer buf end start 0 state-data #f #f (make-bytevector 256) 0
           #f 0 #f '() #f #f #f #f #f))]))

  ;; The index in the tokenizer's bytevector of the current token's first
  ;; byte.
  (define (html-token-start tz)
    (fx+ (tokenizer-offset tz) (token-start tz)))

  (define (html-tokenizer-state-set! tz state)
    (unless (html-tokenizer? tz)
      (assertion-violationf 'html-tokenizer-state-set! "~s is not an HTML tokenizer" tz))
    (tokenizer-state-set! tz
      (case state
        [(data) state-data]
        [(rcdata) state-rcdata]
        [(rawtext) state-rawtext]
        [(script-data) state-script-data]
        [(plaintext) state-plaintext]
        [(cdata-section) state-cdata-section]
        [else (assertion-violationf 'html-tokenizer-state-set!
                "~s is not an HTML tokenizer state" state)])))

  ;; The appropriate end tag of RCDATA, RAWTEXT and script data matches this
  ;; name, so it must be what the tokenizer itself makes of a start tag.
  (define (html-tokenizer-last-start-tag-set! tz name)
    (unless (html-tokenizer? tz)
      (assertion-violationf 'html-tokenizer-last-start-tag-set! "~s is not an HTML tokenizer"
        tz))
    (unless (or (not name)
                (and (string? name)
                     (fx> (string-length name) 0)
                     (not (exists (lambda (c) (char<=? #\A c #\Z)) (string->list name)))))
      (assertion-violationf 'html-tokenizer-last-start-tag-set!
        "~s is neither #f nor a lower-case tag name" name))
    (tokenizer-last-start-tag-set! tz name))

  (define (html-tokenizer-cdata-allowed-set! tz allowed?)
    (unless (html-tokenizer? tz)
      (assertion-violationf 'html-tokenizer-cdata-allowed-set! "~s is not an HTML tokenizer"
        tz))
    (unless (boolean? allowed?)
      (assertion-violationf 'html-tokenizer-cdata-allowed-set! "~s is not a boolean" allowed?))
    (tokenizer-cdata-allowed?-set! tz allowed?))

  ;; tokens

  (define (emit-characters! tz str)
    (token-kind-set! tz 'characters)
    (token-data-set! tz str))

  (define (emit-comment-data! tz str)
    (token-kind-set! tz 'comment)
    (token-data-set! tz str))

  ;; bytes

  (define (ascii c) (char->integer c))

  (define (space? b)
    (or (fx= b (ascii #\space)) (fx= b (ascii #\newline)) (fx= b (ascii #\tab))
        (fx= b #x0c) (fx= b (ascii #\return))))

  (define (alpha? b)
    (let ([x (fx- (fxior b #x20) (ascii #\a))])
      (and (fx>= x 0) (fx< x 26))))

  (define (digit? b)
    (and (fx>= b (ascii #\0)) (fx<= b (ascii #\9))))

  (define (alphanumeric? b)
    (or (alpha? b) (digit? b)))

  (define (skip-space buf k)
    (if (space? (bytevector-u8-ref buf k)) (skip-space buf (fx+ k 1)) k))

  (define (bytes-match? buf k str)
    (let ([n (string-length str)])
      (let loop ([m 0])
        (or (fx= m n)
            (and (fx= (bytevector-u8-ref buf (fx+ k m)) (char->integer (string-ref str m)))
                 (loop (fx+ m 1)))))))

  ;; str is lower-case ASCII letters, so or-ing #x20 folds only letters.
  (define (bytes-match-ci? buf k str)
    (let ([n (string-length str)])
      (let loop ([m 0])
        (or (fx= m n)
            (and (fx= (fxior (bytevector-u8-ref buf (fx+ k m)) #x20)
                      (char->integer (string-ref str m)))
                 (loop (fx+ m 1)))))))

  (define (after-cr buf j)
    (if (fx= (bytevector-u8-ref buf (fx+ j 1)) (ascii #\newline)) (fx+ j 2) (fx+ j 1)))

  ;; byte classes

  (define class-plain 0)
  (define class-nul 1)
  (define class-lt 2)
  (define class-amp 3)
  (define class-cr 4)
  (define class-quote 5)
  (define class-space 6)
  (define class-gt 7)
  (define class-bracket 8)
  (define class-dash 9)
  (define class-high 10)

  (define (make-class-table stops)
    (let ([table (make-bytevector 256 class-plain)])
      (bytevector-u8-set! table 0 class-nul)
      (do ([b #x80 (fx+ b 1)]) ((fx= b 256))
        (bytevector-u8-set! table b class-high))
      (for-each (lambda (stop) (bytevector-u8-set! table (char->integer (car stop)) (cdr stop)))
        stops)
      table))

  (define data-class
    (make-class-table `((#\< . ,class-lt) (#\& . ,class-amp) (#\return . ,class-cr))))
  (define rawtext-class
    (make-class-table `((#\< . ,class-lt) (#\return . ,class-cr))))
  (define plaintext-class
    (make-class-table `((#\return . ,class-cr))))
  (define cdata-class
    (make-class-table `((#\] . ,class-bracket) (#\return . ,class-cr))))
  (define double-quoted-class
    (make-class-table `((#\" . ,class-quote) (#\& . ,class-amp) (#\return . ,class-cr))))
  (define single-quoted-class
    (make-class-table `((#\' . ,class-quote) (#\& . ,class-amp) (#\return . ,class-cr))))
  (define unquoted-class
    (make-class-table `((#\& . ,class-amp) (#\> . ,class-gt) (#\space . ,class-space)
                        (#\newline . ,class-space) (#\tab . ,class-space)
                        (#\page . ,class-space) (#\return . ,class-space))))
  (define comment-class
    (make-class-table `((#\- . ,class-dash))))
  (define bogus-comment-class
    (make-class-table `((#\> . ,class-gt))))

  ;; Each byte is read only after the one before it proved plain, so the
  ;; loop never reads past the sentinel. Four bytes a turn measured 3 to 6
  ;; percent faster over the whole tokenizer than one.
  (define (skip-plain buf table j)
    (cond
      [(not (fx= (bytevector-u8-ref table (bytevector-u8-ref buf j)) class-plain)) j]
      [(not (fx= (bytevector-u8-ref table (bytevector-u8-ref buf (fx+ j 1))) class-plain)) (fx+ j 1)]
      [(not (fx= (bytevector-u8-ref table (bytevector-u8-ref buf (fx+ j 2))) class-plain)) (fx+ j 2)]
      [(not (fx= (bytevector-u8-ref table (bytevector-u8-ref buf (fx+ j 3))) class-plain)) (fx+ j 3)]
      [else (skip-plain buf table (fx+ j 4))]))

  (define name-plain 0)
  (define name-nul 1)
  (define name-upper 2)
  (define name-stop 3)
  (define name-high 4)

  (define (make-name-table stops)
    (let ([table (make-bytevector 256 name-plain)])
      (bytevector-u8-set! table 0 name-nul)
      (do ([b (ascii #\A) (fx+ b 1)]) ((fx> b (ascii #\Z)))
        (bytevector-u8-set! table b name-upper))
      (do ([b #x80 (fx+ b 1)]) ((fx= b 256))
        (bytevector-u8-set! table b name-high))
      (for-each (lambda (c) (bytevector-u8-set! table (char->integer c) name-stop)) stops)
      table))

  (define tag-name-class
    (make-name-table '(#\space #\newline #\tab #\page #\return #\/ #\>)))
  (define attribute-name-class
    (make-name-table '(#\space #\newline #\tab #\page #\return #\/ #\> #\=)))

  ;; UTF-8

  ;; The code point of the UTF-8 sequence at k, before e, and the index after
  ;; it; an ill-formed sequence is -1 and ends before the first byte that
  ;; cannot continue it, as the WHATWG decoder reads it.
  (define (decode-sequence bv k e)
    (let ([b (bytevector-u8-ref bv k)])
      (cond
        [(fx< b #xc2) (values -1 (fx+ k 1))]
        [(fx<= b #xdf) (decode-continuation bv (fx+ k 1) e 1 (fxand b #x1f) #x80 #xbf)]
        [(fx<= b #xef)
         (decode-continuation bv (fx+ k 1) e 2 (fxand b #x0f)
           (if (fx= b #xe0) #xa0 #x80) (if (fx= b #xed) #x9f #xbf))]
        [(fx<= b #xf4)
         (decode-continuation bv (fx+ k 1) e 3 (fxand b #x07)
           (if (fx= b #xf0) #x90 #x80) (if (fx= b #xf4) #x8f #xbf))]
        [else (values -1 (fx+ k 1))])))

  ;; Only the first continuation byte has bounds narrower than #x80..#xbf.
  (define (decode-continuation bv j e need code lower upper)
    (cond
      [(fx= need 0) (values code j)]
      [(and (fx< j e)
            (let ([c (bytevector-u8-ref bv j)])
              (and (fx>= c lower) (fx<= c upper))))
       (decode-continuation bv (fx+ j 1) e (fx- need 1)
         (fxior (fxsll code 6) (fxand (bytevector-u8-ref bv j) #x3f)) #x80 #xbf)]
      [else (values -1 j)]))

  (define (well-formed? bv s e)
    (let loop ([k s])
      (cond
        [(fx= k e) #t]
        [(fx< (bytevector-u8-ref bv k) #x80) (loop (fx+ k 1))]
        [else
         (let-values ([(code next) (decode-sequence bv k e)])
           (and (fx>= code 0) (loop next)))])))

  ;; At most one character comes from each byte, so the string is made that
  ;; long and truncated to fit.
  (define (decode-replacing bv s e)
    (let ([str (make-string (fx- e s))])
      (let fill ([k s] [j 0])
        (if (fx= k e)
            (begin
              (string-truncate! str j)
              str)
            (let ([b (bytevector-u8-ref bv k)])
              (if (fx< b #x80)
                  (begin
                    (string-set! str j (integer->char b))
                    (fill (fx+ k 1) (fx+ j 1)))
                  (let-values ([(code next) (decode-sequence bv k e)])
                    (string-set! str j (if (fx< code 0) #\xfffd (integer->char code)))
                    (fill next (fx+ j 1)))))))))

  ;; utf8->string reads ill-formed input differently from the WHATWG decoder
  ;; (one U+FFFD for ED A0 80, where WHATWG has three) and drops a leading
  ;; byte order mark, so it gets only well-formed bytes that do not start
  ;; with one. It is faster than a decoding loop compiled at optimize-level
  ;; 2, even with the copy it needs.
  (define (well-formed-range->string bv s e)
    (if (and (fx<= (fx+ s 3) e)
             (fx= (bytevector-u8-ref bv s) #xef)
             (fx= (bytevector-u8-ref bv (fx+ s 1)) #xbb)
             (fx= (bytevector-u8-ref bv (fx+ s 2)) #xbf))
        (decode-replacing bv s e)
        (let ([bytes (make-bytevector (fx- e s))])
          (bytevector-copy! bv s bytes 0 (fx- e s))
          (utf8->string bytes))))

  (define (utf8-range->string bv s e)
    (if (well-formed? bv s e)
        (well-formed-range->string bv s e)
        (decode-replacing bv s e)))

  ;; Scanning loops stop at each byte of class high and pass the sequence it
  ;; starts here, so that the strings they make skip the well-formed? pass.
  (define (sequence-well-formed? bv k e)
    (let-values ([(code next) (decode-sequence bv k e)])
      (values next (fx>= code 0))))

  ;; scratch: text rewritten for character references, CR and NUL

  (define (scratch-reserve! tz n)
    (let ([scratch (tokenizer-scratch tz)]
          [need (fx+ (tokenizer-fill tz) n)])
      (if (fx<= need (bytevector-length scratch))
          scratch
          (let ([new (make-bytevector (fxmax need (fx* 2 (bytevector-length scratch))))])
            (bytevector-copy! scratch 0 new 0 (tokenizer-fill tz))
            (tokenizer-scratch-set! tz new)
            new))))

  (define (scratch-append! tz bv s e)
    (let* ([n (fx- e s)]
           [scratch (scratch-reserve! tz n)]
           [fill (tokenizer-fill tz)])
      (bytevector-copy! bv s scratch fill n)
      (tokenizer-fill-set! tz (fx+ fill n))))

  (define (scratch-append-byte! tz b)
    (let ([scratch (scratch-reserve! tz 1)]
          [fill (tokenizer-fill tz)])
      (bytevector-u8-set! scratch fill b)
      (tokenizer-fill-set! tz (fx+ fill 1))))

  (define (scratch-append-code-point! tz code)
    (let ([scratch (scratch-reserve! tz 4)]
          [fill (tokenizer-fill tz)])
      (cond
        [(fx< code #x80)
         (bytevector-u8-set! scratch fill code)
         (tokenizer-fill-set! tz (fx+ fill 1))]
        [(fx< code #x800)
         (bytevector-u8-set! scratch fill (fxior #xc0 (fxsrl code 6)))
         (bytevector-u8-set! scratch (fx+ fill 1) (fxior #x80 (fxand code #x3f)))
         (tokenizer-fill-set! tz (fx+ fill 2))]
        [(fx< code #x10000)
         (bytevector-u8-set! scratch fill (fxior #xe0 (fxsrl code 12)))
         (bytevector-u8-set! scratch (fx+ fill 1) (fxior #x80 (fxand (fxsrl code 6) #x3f)))
         (bytevector-u8-set! scratch (fx+ fill 2) (fxior #x80 (fxand code #x3f)))
         (tokenizer-fill-set! tz (fx+ fill 3))]
        [else
         (bytevector-u8-set! scratch fill (fxior #xf0 (fxsrl code 18)))
         (bytevector-u8-set! scratch (fx+ fill 1) (fxior #x80 (fxand (fxsrl code 12) #x3f)))
         (bytevector-u8-set! scratch (fx+ fill 2) (fxior #x80 (fxand (fxsrl code 6) #x3f)))
         (bytevector-u8-set! scratch (fx+ fill 3) (fxior #x80 (fxand code #x3f)))
         (tokenizer-fill-set! tz (fx+ fill 4))])))

  (define (scratch->string tz well-formed?)
    (if well-formed?
        (well-formed-range->string (tokenizer-scratch tz) 0 (tokenizer-fill tz))
        (decode-replacing (tokenizer-scratch tz) 0 (tokenizer-fill tz))))

  ;; Copies buf[seg, j) to the scratch, emptying it first when the current
  ;; run has not been rewritten yet.
  (define (rewrite-segment! tz rewritten? buf seg j)
    (unless rewritten? (tokenizer-fill-set! tz 0))
    (scratch-append! tz buf seg j))

  ;; The string of buf[s, e) after input preprocessing (CR and CR LF as LF),
  ;; with NUL as U+FFFD when replace-nul?.
  (define (span-string tz buf s e replace-nul?)
    (let scan ([k s] [ascii? #t])
      (cond
        [(fx= k e)
         (if ascii? (well-formed-range->string buf s e) (utf8-range->string buf s e))]
        [(let ([b (bytevector-u8-ref buf k)])
           (or (fx= b (ascii #\return)) (and replace-nul? (fx= b 0))))
         (tokenizer-fill-set! tz 0)
         (let loop ([seg s] [j k])
           (if (fx< j e)
               (let ([b (bytevector-u8-ref buf j)])
                 (cond
                   [(fx= b (ascii #\return))
                    (scratch-append! tz buf seg j)
                    (scratch-append-byte! tz (ascii #\newline))
                    (let ([next (fxmin (after-cr buf j) e)])
                      (loop next next))]
                   [(and replace-nul? (fx= b 0))
                    (scratch-append! tz buf seg j)
                    (scratch-append-code-point! tz #xfffd)
                    (loop (fx+ j 1) (fx+ j 1))]
                   [else (loop seg (fx+ j 1))]))
               (begin
                 (scratch-append! tz buf seg e)
                 (scratch->string tz (well-formed? buf s e)))))]
        [else (scan (fx+ k 1) (and ascii? (fx< (bytevector-u8-ref buf k) #x80)))])))

  ;; Names: ASCII upper case folds to lower case and NUL becomes U+FFFD, one
  ;; character for one, so the string is fixed in place.
  ;; A known name is the string (html names) holds for it, shared by every
  ;; token that names it.
  (define (name-string buf s e fold? ascii?)
    (let ([atom (if ascii? (bytes-atom buf s e) 0)])
      (if (fx> atom 0)
          (atom-name atom)
          (fresh-name-string buf s e fold? ascii?))))

  (define (fresh-name-string buf s e fold? ascii?)
    (let ([str (if ascii? (well-formed-range->string buf s e) (utf8-range->string buf s e))])
      (when fold?
        (let ([n (string-length str)])
          (let loop ([k 0])
            (when (fx< k n)
              (let ([c (string-ref str k)])
                (cond
                  [(char<=? #\A c #\Z)
                   (string-set! str k (integer->char (fx+ (char->integer c) #x20)))]
                  [(char=? c #\nul) (string-set! str k #\xfffd)]))
              (loop (fx+ k 1))))))
      str))

  ;; Index of the byte that ends the name from k: a stop of table, or the end
  ;; of input; whether the name needs folding; and whether it is ASCII.
  (define (scan-name buf end k table)
    (let loop ([k k] [fold? #f] [ascii? #t])
      (let ([c (bytevector-u8-ref table (bytevector-u8-ref buf k))])
        (cond
          [(fx= c name-plain) (loop (fx+ k 1) fold? ascii?)]
          [(fx= c name-upper) (loop (fx+ k 1) #t ascii?)]
          [(fx= c name-high) (loop (fx+ k 1) fold? #f)]
          [(and (fx= c name-nul) (fx< k end)) (loop (fx+ k 1) #t ascii?)]
          [else (values k fold? ascii?)]))))

  ;; character references

  (define windows-1252-c1
    '#vfx(#x20ac #x81 #x201a #x0192 #x201e #x2026 #x2020 #x2021 #x02c6 #x2030 #x0160
          #x2039 #x0152 #x8d #x017d #x8f #x90 #x2018 #x2019 #x201c #x201d #x2022 #x2013
          #x2014 #x02dc #x2122 #x0161 #x203a #x0153 #x9d #x017e #x0178))

  (define (numeric-reference-code code)
    (cond
      [(or (fx= code 0) (fx> code #x10ffff)) #xfffd]
      [(and (fx>= code #xd800) (fx<= code #xdfff)) #xfffd]
      [(and (fx>= code #x80) (fx<= code #x9f)) (fxvector-ref windows-1252-c1 (fx- code #x80))]
      [else code]))

  (define (hex-digit-value b)
    (cond
      [(digit? b) (fx- b (ascii #\0))]
      [(and (fx>= b (ascii #\a)) (fx<= b (ascii #\f))) (fx- b (fx- (ascii #\a) 10))]
      [(and (fx>= b (ascii #\A)) (fx<= b (ascii #\F))) (fx- b (fx- (ascii #\A) 10))]
      [else -1]))

  ;; From k, after &#: the index after the reference and its code point, or
  ;; -1 when it has no digits.
  (define (match-numeric-reference buf k)
    (let* ([b (bytevector-u8-ref buf k)]
           [hex? (or (fx= b (ascii #\x)) (fx= b (ascii #\X)))]
           [start (if hex? (fx+ k 1) k)])
      (let loop ([j start] [code 0])
        (let* ([b (bytevector-u8-ref buf j)]
               [digit (if hex? (hex-digit-value b) (if (digit? b) (fx- b (ascii #\0)) -1))])
          (cond
            [(fx>= digit 0)
             ;; past U+10FFFF the value only needs to stay past it, and must
             ;; stay a fixnum
             (loop (fx+ j 1)
               (if (fx> code #x10ffff) code (fx+ (fx* code (if hex? 16 10)) digit)))]
            [(fx= j start) (values -1 0)]
            [else
             (values (if (fx= b (ascii #\;)) (fx+ j 1) j) (numeric-reference-code code))])))))

  (define (trie-child node b)
    (let ([e (fxvector-ref entity-edge-start (fx+ node 1))])
      (let scan ([k (fxvector-ref entity-edge-start node)])
        (if (fx< k e)
            (let ([edge (bytevector-u8-ref entity-edge-byte k)])
              (cond
                [(fx= edge b) (fxvector-ref entity-edge-target k)]
                [(fx> edge b) 0]
                [else (scan (fx+ k 1))]))
            0))))

  ;; From k, after &: the index after the longest named reference and the
  ;; negated number of its value, or -1 when the & is text.
  (define (match-named-reference buf k attribute?)
    (let ([b (bytevector-u8-ref buf k)])
      (let ([node (if (fx< b 128) (fxvector-ref entity-root-child b) 0)])
        (if (fx= node 0)
            (values -1 0)
            (let loop ([node node] [k (fx+ k 1)] [best-end -1] [best-value 0])
              (let* ([v (fxvector-ref entity-node-value node)]
                     [best-end (if (fx> v 0) k best-end)]
                     [best-value (if (fx> v 0) v best-value)]
                     [child (trie-child node (bytevector-u8-ref buf k))])
                (cond
                  [(fx> child 0) (loop child (fx+ k 1) best-end best-value)]
                  [(fx< best-end 0) (values -1 0)]
                  ;; for historical reasons, an attribute keeps &name= and
                  ;; &namex as text when name has no ;
                  [(and attribute?
                        (not (fx= (bytevector-u8-ref buf (fx- best-end 1)) (ascii #\;)))
                        (let ([next (bytevector-u8-ref buf best-end)])
                          (or (fx= next (ascii #\=)) (alphanumeric? next))))
                   (values -1 0)]
                  [else (values best-end (fx- 0 best-value))])))))))

  ;; The character reference at j, an &: the index after it and its value, a
  ;; code point or a negated value number; or -1 when the & is text.
  (define (match-reference buf j attribute?)
    (if (fx= (bytevector-u8-ref buf (fx+ j 1)) (ascii #\#))
        (match-numeric-reference buf (fx+ j 2))
        (match-named-reference buf (fx+ j 1) attribute?)))

  (define (scratch-append-reference! tz reference)
    (if (fx>= reference 0)
        (scratch-append-code-point! tz reference)
        (let ([k (fx- -1 reference)])
          (scratch-append! tz entity-value-bytes
            (fxvector-ref entity-value-start k)
            (fxvector-ref entity-value-start (fx+ k 1))))))

  ;; text

  (define text-data 0)
  (define text-rcdata 1)
  (define text-rawtext 2)
  (define text-plaintext 3)

  (define (emit-text! tz buf s seg e rewritten? well-formed?)
    (emit-characters! tz (finish-value tz buf s seg e rewritten? well-formed?))
    e)

  (define (tag-open-at? buf k)
    (let ([b (bytevector-u8-ref buf k)])
      (or (alpha? b) (fx= b (ascii #\/)) (fx= b (ascii #\!)) (fx= b (ascii #\?)))))

  ;; The index after the name of the end tag at j, a <, when it is an
  ;; appropriate end tag (its name, ASCII letters, is the last start tag's,
  ;; followed by whitespace, / or >); otherwise -1.
  (define (appropriate-end-tag tz buf j)
    (let ([name (tokenizer-last-start-tag tz)])
      (if (or (not name) (not (fx= (bytevector-u8-ref buf (fx+ j 1)) (ascii #\/))))
          -1
          (let ([n (string-length name)]
                [s (fx+ j 2)])
            (let loop ([k 0])
              (if (fx< k n)
                  (let ([b (bytevector-u8-ref buf (fx+ s k))])
                    (if (and (alpha? b)
                             (fx= (fxior b #x20) (char->integer (string-ref name k))))
                        (loop (fx+ k 1))
                        -1))
                  (let ([b (bytevector-u8-ref buf (fx+ s n))])
                    (if (or (space? b) (fx= b (ascii #\/)) (fx= b (ascii #\>)))
                        (fx+ s n)
                        -1))))))))

  ;; A character token from i, which starts no tag of the state: character
  ;; references are decoded in data and RCDATA, NUL ends data text (it is a
  ;; token of its own) and becomes U+FFFD in the others.
  (define (scan-text tz i mode table)
    (let ([buf (tokenizer-buf tz)]
          [end (tokenizer-end tz)])
      (let loop ([j i] [seg i] [rewritten? #f] [well-formed? #t])
        (let* ([j (skip-plain buf table j)]
               [c (bytevector-u8-ref table (bytevector-u8-ref buf j))])
          (cond
            [(fx= c class-high)
             (let-values ([(next ok?) (sequence-well-formed? buf j end)])
               (loop next seg rewritten? (and well-formed? ok?)))]
            [(fx= c class-lt)
             (if (if (fx= mode text-data)
                     (tag-open-at? buf (fx+ j 1))
                     (fx>= (appropriate-end-tag tz buf j) 0))
                 (emit-text! tz buf i seg j rewritten? well-formed?)
                 (loop (fx+ j 1) seg rewritten? well-formed?))]
            [(fx= c class-amp)
             (let-values ([(next reference) (match-reference buf j #f)])
               (if (fx< next 0)
                   (loop (fx+ j 1) seg rewritten? well-formed?)
                   (begin
                     (rewrite-segment! tz rewritten? buf seg j)
                     (scratch-append-reference! tz reference)
                     (loop next next #t well-formed?))))]
            [(fx= c class-cr)
             (rewrite-segment! tz rewritten? buf seg j)
             (scratch-append-byte! tz (ascii #\newline))
             (let ([next (after-cr buf j)])
               (loop next next #t well-formed?))]
            [(or (fx>= j end) (fx= mode text-data))
             (emit-text! tz buf i seg j rewritten? well-formed?)]
            [else
             (rewrite-segment! tz rewritten? buf seg j)
             (scratch-append-code-point! tz #xfffd)
             (loop (fx+ j 1) (fx+ j 1) #t well-formed?)])))))

  ;; script data

  (define script-plain 0)
  (define script-escaped 1)
  (define script-escaped-dash 2)
  (define script-escaped-dash-dash 3)
  (define script-double 4)
  (define script-double-dash 5)
  (define script-double-dash-dash 6)

  (define (skip-letters buf k)
    (if (alpha? (bytevector-u8-ref buf k)) (skip-letters buf (fx+ k 1)) k))

  ;; buf[s, e) is "script", ASCII case-insensitively, followed by whitespace,
  ;; / or >.
  (define (script-tag-at? buf s e)
    (and (fx= (fx- e s) 6)
         (bytes-match-ci? buf s "script")
         (let ([b (bytevector-u8-ref buf e)])
           (or (space? b) (fx= b (ascii #\/)) (fx= b (ascii #\>))))))

  ;; The state after a character with no meaning of its own in state: dash
  ;; runs end.
  (define (script-other state)
    (cond
      [(fx<= state script-escaped) state]
      [(fx<= state script-escaped-dash-dash) script-escaped]
      [else script-double]))

  ;; A script data character token from i up to an appropriate end tag that
  ;; is not double escaped, or the end of input. The escape states are
  ;; tracked only to find that end tag.
  (define (scan-script tz i)
    (let ([buf (tokenizer-buf tz)]
          [end (tokenizer-end tz)])
      (let loop ([j i] [state script-plain])
        (let* ([j (if (fx= state script-plain) (skip-plain buf rawtext-class j) j)]
               [b (bytevector-u8-ref buf j)])
          (cond
            [(fx= b (ascii #\<))
             (cond
               [(fx>= state script-double)
                (if (fx= (bytevector-u8-ref buf (fx+ j 1)) (ascii #\/))
                    (let ([e (skip-letters buf (fx+ j 2))])
                      (loop e (if (script-tag-at? buf (fx+ j 2) e) script-escaped script-double)))
                    (loop (fx+ j 1) script-double))]
               [(fx>= (appropriate-end-tag tz buf j) 0)
                (emit-characters! tz (span-string tz buf i j #t))
                j]
               [(fx= state script-plain)
                (if (bytes-match? buf j "<!--")
                    (loop (fx+ j 4) script-escaped-dash-dash)
                    (loop (fx+ j 1) script-plain))]
               [(alpha? (bytevector-u8-ref buf (fx+ j 1)))
                (let ([e (skip-letters buf (fx+ j 1))])
                  (loop e (if (script-tag-at? buf (fx+ j 1) e) script-double script-escaped)))]
               [else (loop (fx+ j 1) script-escaped)])]
            [(fx= b (ascii #\-))
             (loop (fx+ j 1)
               (cond
                 [(fx= state script-plain) script-plain]
                 [(fx= state script-escaped) script-escaped-dash]
                 [(fx<= state script-escaped-dash-dash) script-escaped-dash-dash]
                 [(fx= state script-double) script-double-dash]
                 [else script-double-dash-dash]))]
            [(fx= b (ascii #\>))
             (loop (fx+ j 1)
               (if (or (fx= state script-escaped-dash-dash) (fx= state script-double-dash-dash))
                   script-plain
                   (script-other state)))]
            [(and (fx= b 0) (fx>= j end))
             (emit-characters! tz (span-string tz buf i j #t))
             j]
            [else (loop (fx+ j 1) (script-other state))])))))

  ;; CDATA section: a character token up to ]]>, NUL or the end of input.
  (define (scan-cdata tz i)
    (let ([buf (tokenizer-buf tz)])
      (let loop ([j i])
        (let* ([j (skip-plain buf cdata-class j)]
               [c (bytevector-u8-ref cdata-class (bytevector-u8-ref buf j))])
          (cond
            [(fx= c class-bracket)
             (if (bytes-match? buf j "]]>")
                 (begin
                   (emit-characters! tz (span-string tz buf i j #f))
                   j)
                 (loop (fx+ j 1)))]
            [(or (fx= c class-cr) (fx= c class-high)) (loop (fx+ j 1))]
            [else
             (emit-characters! tz (span-string tz buf i j #f))
             j])))))

  ;; tags

  ;; attributes, newest first, hold duplicate names only when there are more
  ;; than pairwise-attribute-limit (scan-attributes).
  (define (emit-tag! tz name attributes count self-closing? start?)
    (if start?
        (begin
          (tokenizer-last-start-tag-set! tz name)
          (token-kind-set! tz 'start-tag)
          (token-attributes-set! tz
            (if (fx> count pairwise-attribute-limit)
                (unique-by-name (reverse attributes) html-attribute-name)
                (reverse attributes))))
        (begin
          (token-kind-set! tz 'end-tag)
          (token-attributes-set! tz '())))
    (token-name-set! tz name)
    (token-self-closing?-set! tz self-closing?))

  ;; The string of buf[s, e), or of the scratch and buf[seg, e) when
  ;; rewritten?.
  (define (finish-value tz buf s seg e rewritten? well-formed?)
    (cond
      [rewritten?
       (scratch-append! tz buf seg e)
       (scratch->string tz well-formed?)]
      [well-formed? (well-formed-range->string buf s e)]
      [else (decode-replacing buf s e)]))

  ;; The attribute value from i, after its opening quote, through the closing
  ;; quote table classes as class-quote: the index after it and the value (#f
  ;; unless keep?); or -1 at the end of input.
  (define (scan-quoted-value tz buf end i table keep?)
    (let loop ([j i] [seg i] [rewritten? #f] [well-formed? #t])
      (let* ([j (skip-plain buf table j)]
             [c (bytevector-u8-ref table (bytevector-u8-ref buf j))])
        (cond
          [(fx= c class-quote)
           (values (fx+ j 1)
             (and keep? (finish-value tz buf i seg j rewritten? well-formed?)))]
          [(fx= c class-high)
           (let-values ([(next ok?) (sequence-well-formed? buf j end)])
             (loop next seg rewritten? (and well-formed? ok?)))]
          [(fx= c class-amp)
           (let-values ([(next reference) (match-reference buf j #t)])
             (if (fx< next 0)
                 (loop (fx+ j 1) seg rewritten? well-formed?)
                 (begin
                   (rewrite-segment! tz rewritten? buf seg j)
                   (scratch-append-reference! tz reference)
                   (loop next next #t well-formed?))))]
          [(fx= c class-cr)
           (rewrite-segment! tz rewritten? buf seg j)
           (scratch-append-byte! tz (ascii #\newline))
           (let ([next (after-cr buf j)])
             (loop next next #t well-formed?))]
          [(fx>= j end) (values -1 #f)]
          [else
           (rewrite-segment! tz rewritten? buf seg j)
           (scratch-append-code-point! tz #xfffd)
           (loop (fx+ j 1) (fx+ j 1) #t well-formed?)]))))

  ;; The unquoted attribute value from i: the index of the whitespace or >
  ;; that ends it and the value (#f unless keep?); or -1 at the end of input.
  (define (scan-unquoted-value tz buf end i keep?)
    (let loop ([j i] [seg i] [rewritten? #f] [well-formed? #t])
      (let* ([j (skip-plain buf unquoted-class j)]
             [c (bytevector-u8-ref unquoted-class (bytevector-u8-ref buf j))])
        (cond
          [(or (fx= c class-space) (fx= c class-gt))
           (values j (and keep? (finish-value tz buf i seg j rewritten? well-formed?)))]
          [(fx= c class-high)
           (let-values ([(next ok?) (sequence-well-formed? buf j end)])
             (loop next seg rewritten? (and well-formed? ok?)))]
          [(fx= c class-amp)
           (let-values ([(next reference) (match-reference buf j #t)])
             (if (fx< next 0)
                 (loop (fx+ j 1) seg rewritten? well-formed?)
                 (begin
                   (rewrite-segment! tz rewritten? buf seg j)
                   (scratch-append-reference! tz reference)
                   (loop next next #t well-formed?))))]
          [(fx>= j end) (values -1 #f)]
          [else
           (rewrite-segment! tz rewritten? buf seg j)
           (scratch-append-code-point! tz #xfffd)
           (loop (fx+ j 1) (fx+ j 1) #t well-formed?)]))))

  (define (attribute-named? name attributes)
    (and (pair? attributes)
         (or (string=? (html-attribute-name (car attributes)) name)
             (attribute-named? name (cdr attributes)))))

  ;; The attributes of the tag named name from i, after its name, through its
  ;; >; returns the index after it, or the end of input, where the tag is
  ;; dropped. The first of attributes with one name is kept; end tags keep
  ;; none. Names are compared as they are read up to pairwise-attribute-limit
  ;; attributes, which bounds that cost; the rest are compared when the tag
  ;; is emitted.
  (define (scan-attributes tz i name start?)
    (let ([buf (tokenizer-buf tz)]
          [end (tokenizer-end tz)])
      (let loop ([i i] [attributes '()] [count 0])
        (let* ([j (skip-space buf i)]
               [b (bytevector-u8-ref buf j)])
          (cond
            [(fx= b (ascii #\>))
             (emit-tag! tz name attributes count #f start?)
             (fx+ j 1)]
            [(fx= b (ascii #\/))
             (if (fx= (bytevector-u8-ref buf (fx+ j 1)) (ascii #\>))
                 (begin
                   (emit-tag! tz name attributes count #t start?)
                   (fx+ j 2))
                 (loop (fx+ j 1) attributes count))]
            [(fx>= j end) end]
            [else
             ;; an attribute name can start with =
             (let-values ([(e fold? ascii?)
                           (scan-name buf end (if (fx= b (ascii #\=)) (fx+ j 1) j)
                             attribute-name-class)])
               (let* ([attribute-name (and start? (name-string buf j e fold? ascii?))]
                      [keep? (and start?
                                  (or (fx>= count pairwise-attribute-limit)
                                      (not (attribute-named? attribute-name attributes))))]
                      [k (skip-space buf e)])
                 ;; a missing value is the empty string, and the > after
                 ;; the = ends the tag on the next turn
                 (let-values ([(next value)
                               (if (fx= (bytevector-u8-ref buf k) (ascii #\=))
                                   (let* ([v (skip-space buf (fx+ k 1))]
                                          [q (bytevector-u8-ref buf v)])
                                     (cond
                                       [(fx= q (ascii #\>)) (values v "")]
                                       [(fx= q (ascii #\"))
                                        (scan-quoted-value tz buf end (fx+ v 1)
                                          double-quoted-class keep?)]
                                       [(fx= q (ascii #\'))
                                        (scan-quoted-value tz buf end (fx+ v 1)
                                          single-quoted-class keep?)]
                                       [else (scan-unquoted-value tz buf end v keep?)]))
                                   (values k ""))])
                   (cond
                     [(fx< next 0) end]
                     [keep?
                      (loop next (cons (make-html-attribute #f attribute-name value) attributes)
                        (fx+ count 1))]
                     [else (loop next attributes count)]))))])))))

  ;; The tag whose name starts at i.
  (define (scan-tag tz i start?)
    (let ([buf (tokenizer-buf tz)]
          [end (tokenizer-end tz)])
      (let-values ([(e fold? ascii?) (scan-name buf end i tag-name-class)])
        (if (fx>= e end)
            end
            (scan-attributes tz e (name-string buf i e fold? ascii?) start?)))))

  ;; comments

  (define (emit-comment! tz buf s e next)
    (emit-comment-data! tz (span-string tz buf s e #t))
    next)

  (define (scan-bogus-comment tz s)
    (let* ([buf (tokenizer-buf tz)]
           [end (tokenizer-end tz)]
           [k (let loop ([k s])
                (let ([k (skip-plain buf bogus-comment-class k)])
                  (if (or (fx= (bytevector-u8-ref buf k) (ascii #\>)) (fx>= k end))
                      k
                      (loop (fx+ k 1)))))])
      (emit-comment! tz buf s k (if (fx>= k end) end (fx+ k 1)))))

  ;; Comment end states: the count of dashes, or of -- and !, held back from
  ;; the comment's data.
  (define held-none 0)
  (define held-dash 1)
  (define held-dash-dash 2)
  (define held-dash-dash-bang 3)

  ;; The comment from s, after <!--, through its end or the end of input.
  (define (scan-comment tz s)
    (let ([buf (tokenizer-buf tz)]
          [end (tokenizer-end tz)])
      (cond
        [(fx= (bytevector-u8-ref buf s) (ascii #\>)) (emit-comment! tz buf s s (fx+ s 1))]
        [(bytes-match? buf s "->") (emit-comment! tz buf s s (fx+ s 2))]
        [else
         (let loop ([k s] [held held-none])
           (let* ([k (if (fx= held held-none) (skip-plain buf comment-class k) k)]
                  [b (bytevector-u8-ref buf k)])
             (cond
               [(fx= b (ascii #\-))
                (loop (fx+ k 1)
                  (if (or (fx= held held-dash) (fx= held held-dash-dash))
                      held-dash-dash
                      held-dash))]
               [(fx= b (ascii #\>))
                (if (fx>= held held-dash-dash)
                    (emit-comment! tz buf s (fx- k held) (fx+ k 1))
                    (loop (fx+ k 1) held-none))]
               [(fx= b (ascii #\!))
                (loop (fx+ k 1) (if (fx= held held-dash-dash) held-dash-dash-bang held-none))]
               [(fx>= k end) (emit-comment! tz buf s (fx- k held) k)]
               [else (loop (fx+ k 1) held-none)])))])))

  ;; DOCTYPE

  ;; The DOCTYPE from i, after <!DOCTYPE, through > or the end of input.
  (define (scan-doctype tz i)
    (let ([buf (tokenizer-buf tz)]
          [end (tokenizer-end tz)]
          [name #f]
          [public-id #f]
          [system-id #f])
      (define (emit quirks? next)
        (token-kind-set! tz 'doctype)
        (token-name-set! tz name)
        (token-public-id-set! tz public-id)
        (token-system-id-set! tz system-id)
        (token-force-quirks?-set! tz quirks?)
        next)
      ;; bogus DOCTYPE: the rest up to > is ignored
      (define (bogus quirks? k)
        (let loop ([e k])
          (cond
            [(fx= (bytevector-u8-ref buf e) (ascii #\>)) (emit quirks? (fx+ e 1))]
            [(fx>= e end) (emit quirks? e)]
            [else (loop (fx+ e 1))])))
      (define (set-identifier! public? k e)
        (let ([id (span-string tz buf k e #t)])
          (if public? (set! public-id id) (set! system-id id))))
      (define (identifier k q public?)
        (let loop ([e k])
          (let ([b (bytevector-u8-ref buf e)])
            (cond
              [(fx= b q)
               (set-identifier! public? k e)
               (after-identifier (fx+ e 1) public?)]
              [(fx= b (ascii #\>))
               (set-identifier! public? k e)
               (emit #t (fx+ e 1))]
              [(fx>= e end)
               (set-identifier! public? k e)
               (emit #t e)]
              [else (loop (fx+ e 1))]))))
      (define (before-identifier k public?)
        (let* ([k (skip-space buf k)]
               [b (bytevector-u8-ref buf k)])
          (cond
            [(or (fx= b (ascii #\")) (fx= b (ascii #\'))) (identifier (fx+ k 1) b public?)]
            [(fx= b (ascii #\>)) (emit #t (fx+ k 1))]
            [(fx>= k end) (emit #t k)]
            [else (bogus #t k)])))
      (define (after-identifier k public?)
        (let* ([k (skip-space buf k)]
               [b (bytevector-u8-ref buf k)])
          (cond
            [(fx= b (ascii #\>)) (emit #f (fx+ k 1))]
            [(fx>= k end) (emit #t k)]
            [(and public? (or (fx= b (ascii #\")) (fx= b (ascii #\'))))
             (identifier (fx+ k 1) b #f)]
            [else (bogus public? k)])))
      (let* ([k (skip-space buf i)]
             [b (bytevector-u8-ref buf k)])
        (cond
          [(fx>= k end) (emit #t k)]
          [(fx= b (ascii #\>)) (emit #t (fx+ k 1))]
          [else
           (let* ([e (let loop ([e (fx+ k 1)])
                       (let ([b (bytevector-u8-ref buf e)])
                         (if (or (space? b) (fx= b (ascii #\>)) (fx>= e end))
                             e
                             (loop (fx+ e 1)))))]
                  [k (begin
                       (set! name (name-string buf k e #t #f))
                       (skip-space buf e))])
             (cond
               [(fx= (bytevector-u8-ref buf k) (ascii #\>)) (emit #f (fx+ k 1))]
               [(fx>= k end) (emit #t k)]
               [(bytes-match-ci? buf k "public") (before-identifier (fx+ k 6) #t)]
               [(bytes-match-ci? buf k "system") (before-identifier (fx+ k 6) #f)]
               [else (bogus #t k)]))]))))

  ;; processing instructions

  (define (target-start? b)
    (or (alpha? b) (fx= b (ascii #\_))))

  (define (target-part? b)
    (or (alphanumeric? b) (fx= b (ascii #\_)) (fx= b (ascii #\-))))

  ;; The processing instruction from i, after <?; an invalid or reserved
  ;; target makes it a bogus comment that starts at the ?.
  (define (scan-processing-instruction tz i)
    (let* ([buf (tokenizer-buf tz)]
           [end (tokenizer-end tz)]
           [b (bytevector-u8-ref buf i)])
      (cond
        [(fx>= i end) end]
        [(not (target-start? b)) (scan-bogus-comment tz (fx- i 1))]
        [else
         (let* ([e (let loop ([e (fx+ i 1)])
                     (if (target-part? (bytevector-u8-ref buf e)) (loop (fx+ e 1)) e))]
                [c (bytevector-u8-ref buf e)])
           (cond
             [(fx>= e end) end]
             [(and (or (space? c) (fx= c (ascii #\?)) (fx= c (ascii #\>)))
                   (not (and (fx= (fx- e i) 3) (bytes-match-ci? buf i "xml")))
                   (not (and (fx= (fx- e i) 14) (bytes-match-ci? buf i "xml-stylesheet"))))
              (scan-processing-instruction-data tz (well-formed-range->string buf i e)
                (skip-space buf e))]
             [else (scan-bogus-comment tz (fx- i 1))]))])))

  ;; Processing instruction data from s through >; a ? just before the > is
  ;; not data. At the end of input the instruction is dropped.
  (define (scan-processing-instruction-data tz target s)
    (let ([buf (tokenizer-buf tz)]
          [end (tokenizer-end tz)])
      (let loop ([k s])
        (let ([b (bytevector-u8-ref buf k)])
          (cond
            [(fx= b (ascii #\>))
             (let ([e (if (and (fx> k s) (fx= (bytevector-u8-ref buf (fx- k 1)) (ascii #\?)))
                          (fx- k 1)
                          k)])
               (token-kind-set! tz 'processing-instruction)
               (token-name-set! tz target)
               (token-data-set! tz (span-string tz buf s e #f))
               (fx+ k 1))]
            [(fx>= k end) end]
            [else (loop (fx+ k 1))])))))

  ;; states

  ;; Markup declaration open state, at i after <!.
  (define (scan-markup-declaration tz i)
    (let ([buf (tokenizer-buf tz)])
      (cond
        [(bytes-match? buf i "--") (scan-comment tz (fx+ i 2))]
        [(bytes-match-ci? buf i "doctype") (scan-doctype tz (fx+ i 7))]
        [(and (tokenizer-cdata-allowed? tz) (bytes-match? buf i "[CDATA["))
         (tokenizer-state-set! tz state-cdata-section)
         (fx+ i 7)]
        [else (scan-bogus-comment tz i)])))

  (define (next-data tz i)
    (let* ([buf (tokenizer-buf tz)]
           [b (bytevector-u8-ref buf i)])
      (cond
        [(fx= b (ascii #\<))
         (let ([c (bytevector-u8-ref buf (fx+ i 1))])
           (cond
             [(alpha? c) (scan-tag tz (fx+ i 1) #t)]
             [(fx= c (ascii #\/))
              (let ([d (bytevector-u8-ref buf (fx+ i 2))])
                (cond
                  [(alpha? d) (scan-tag tz (fx+ i 2) #f)]
                  [(fx= d (ascii #\>)) (fx+ i 3)]
                  [(fx>= (fx+ i 2) (tokenizer-end tz))
                   (emit-characters! tz (string #\< #\/))
                   (fx+ i 2)]
                  [else (scan-bogus-comment tz (fx+ i 2))]))]
             [(fx= c (ascii #\!)) (scan-markup-declaration tz (fx+ i 2))]
             [(fx= c (ascii #\?)) (scan-processing-instruction tz (fx+ i 2))]
             [else (scan-text tz i text-data data-class)]))]
        [(fx= b 0)
         (emit-characters! tz (string #\nul))
         (fx+ i 1)]
        [else (scan-text tz i text-data data-class)])))

  ;; RCDATA, RAWTEXT and script data: an appropriate end tag, or text.
  (define (next-raw tz i state)
    (let* ([buf (tokenizer-buf tz)]
           [e (if (fx= (bytevector-u8-ref buf i) (ascii #\<)) (appropriate-end-tag tz buf i) -1)])
      (cond
        [(fx>= e 0)
         (tokenizer-state-set! tz state-data)
         (scan-attributes tz e (name-string buf (fx+ i 2) e #t #t) #f)]
        [(fx= state state-rcdata) (scan-text tz i text-rcdata data-class)]
        [(fx= state state-rawtext) (scan-text tz i text-rawtext rawtext-class)]
        [else (scan-script tz i)])))

  (define (next-cdata tz i)
    (let ([buf (tokenizer-buf tz)])
      (cond
        [(fx= (bytevector-u8-ref buf i) 0)
         (emit-characters! tz (string #\nul))
         (fx+ i 1)]
        [(bytes-match? buf i "]]>")
         (tokenizer-state-set! tz state-data)
         (fx+ i 3)]
        [else (scan-cdata tz i)])))

  ;; Each step emits at most one token, so a tree builder that changes the
  ;; state or the last start tag after a token affects the token after it.
  (define (html-tokenizer-next! tz)
    (unless (html-tokenizer? tz)
      (assertion-violationf 'html-tokenizer-next! "~s is not an HTML tokenizer" tz))
    (token-kind-set! tz #f)
    (let ([end (tokenizer-end tz)])
      (let loop ()
        (let ([i (tokenizer-position tz)])
          (token-start-set! tz i)
          (if (fx>= i end)
              (begin
                (token-kind-set! tz 'end-of-file)
                'end-of-file)
              (let ([next (let ([state (tokenizer-state tz)])
                            (cond
                              [(fx= state state-data) (next-data tz i)]
                              [(fx= state state-plaintext)
                               (scan-text tz i text-plaintext plaintext-class)]
                              [(fx= state state-cdata-section) (next-cdata tz i)]
                              [else (next-raw tz i state)]))])
                (tokenizer-position-set! tz next)
                (or (html-token-kind tz) (loop)))))))))
