(import (chezscheme) (test) (html read) (html tree))

(define (repeat n str)
  (call-with-string-output-port
    (lambda (port) (do ([k 0 (fx+ k 1)]) ((fx= k n)) (put-string port str)))))

;; CPU time outside the collector, whose share grows with the heap and
;; would hide whether the parser's own work is linear; the fastest of three
;; runs.
(define (best-seconds thunk)
  (define (seconds time) (+ (time-second time) (/ (time-nanosecond time) 1e9)))
  (let loop ([k 0] [best #f])
    (if (fx= k 3)
        best
        (begin
          (collect (collect-maximum-generation))
          (let ([before (statistics)])
            (thunk)
            (let* ([used (sstats-difference (statistics) before)]
                   [t (- (seconds (sstats-cpu used)) (seconds (sstats-gc-cpu used)))])
              (loop (fx+ k 1) (if best (min best t) t))))))))

(define (plain-document size)
  (let ([bytes (make-bytevector size (char->integer #\space))]
        [unit (string->utf8 "<p>The quick brown fox jumps over the lazy dog.</p>\n")])
    (do ([k 0 (fx+ k (bytevector-length unit))])
        ((fx> (fx+ k (bytevector-length unit)) size) bytes)
      (bytevector-copy! unit 0 bytes k (bytevector-length unit)))))

(define (tree-bytes input)
  (collect (collect-maximum-generation))
  (let* ([before (bytes-allocated)]
         [tree (read-html input)])
    (collect (collect-maximum-generation))
    (let ([after (bytes-allocated)])
      (keep-live tree)
      (- after before))))

;; Input eight times as large takes less than three times eight times as
;; long: time linear in the size passes with room for noise, while
;; quadratic time takes about 64 times as long. The large input also takes
;; at most ten times as long as a plain document of its size, and its tree
;; at most 64 bytes for each byte of it.
(define (check-linear name make-input n)
  (let* ([small (string->utf8 (make-input n))]
         [large (string->utf8 (make-input (* 8 n)))]
         [small-seconds (best-seconds (lambda () (read-html small)))]
         [large-seconds (best-seconds (lambda () (read-html large)))]
         [plain (plain-document (bytevector-length large))]
         [plain-seconds (best-seconds (lambda () (read-html plain)))]
         [ratio (/ large-seconds (max small-seconds 1e-6))]
         [slowdown (/ large-seconds (max plain-seconds 1e-6))]
         [memory (/ (tree-bytes large) (bytevector-length large))])
    (unless (and (< ratio 24) (< slowdown 10) (< memory 64))
      (printf "~a: ~a bytes in ~,4f s, ~a bytes in ~,4f s, a plain document in ~,4f s, ~,1f tree bytes a byte\n"
        name (bytevector-length small) small-seconds (bytevector-length large) large-seconds
        plain-seconds memory))
    (check (< ratio 24))
    (check (< slowdown 10))
    (check (< memory 64))))

(test "nesting past 512 open elements raises at the element that would open"
  (let ([c (guard (c [#t c]) (read-html (repeat 600 "<div>")))])
    (check (html-nesting-limit-condition? c))
    (check (error? c))
    (check-equal? 'read-html (condition-who c))
    ;; html and body take two entries of the 512
    (check-equal? (* 5 510) (html-nesting-limit-offset c)))
  (check-equal? 510
    (let loop ([node (cadr (html-element-children
                            (car (html-document-children (read-html (repeat 510 "<div>"))))))]
               [depth 0])
      (let ([children (html-element-children node)])
        (if (null? children) depth (loop (car children) (+ depth 1))))))
  (check-raises html-nesting-limit-condition?
    (read-html-fragment (repeat 600 "<span>") "div"))
  (check-raises html-nesting-limit-condition? (read-html (repeat 600 "<b>")))
  (check-raises html-nesting-limit-condition? (read-html (repeat 600 "<table><object>"))))

(test "an offset in string input counts characters"
  (let ([c (guard (c [#t c]) (read-html (string-append "\x20ac;" (repeat 600 "<div>"))))])
    (check-equal? (+ 1 (* 5 510)) (html-nesting-limit-offset c))))

(test "deep nesting, repeated"
  (check-linear "nested divs"
    (lambda (n) (repeat n (string-append (repeat 500 "<div>") "x" (repeat 500 "</div>"))))
    100)
  (check-linear "p in button scope under deep nesting"
    (lambda (n) (string-append (repeat 500 "<span>") (repeat n "<p>x</p>")))
    50000))

(define (attributes n name)
  (call-with-string-output-port
    (lambda (port)
      (put-string port "<p")
      (do ([k 0 (fx+ k 1)]) ((fx= k n))
        (put-string port " ")
        (put-string port (name k))
        (put-string port "=v"))
      (put-string port ">x"))))

;; Chez's string-hash reads the first and last five characters of a string
;; longer than 16 and then every (length / 16)th from the sixth: for 40
;; characters, the odd indexes. These names differ only at even indexes
;; between 6 and 34.
(define (colliding-name k)
  (let ([name (make-string 40 #\a)])
    (let loop ([k k] [index 6])
      (unless (fx= k 0)
        (string-set! name index (integer->char (+ (char->integer #\a) (mod k 26))))
        (loop (div k 26) (fx+ index 2))))
    name))

(test "many attributes on one element"
  (check-linear "distinct attributes"
    (lambda (n) (attributes n (lambda (k) (format "a~a" k))))
    50000)
  (check-linear "one attribute repeated"
    (lambda (n) (attributes n (lambda (k) "a")))
    100000)
  (check-equal? (string-hash (colliding-name 1)) (string-hash (colliding-name 12345)))
  (check-linear "attribute names that collide in string-hash"
    (lambda (n) (attributes n colliding-name))
    4000)
  (check-linear "html and body start tags adding attributes"
    (lambda (n)
      (call-with-string-output-port
        (lambda (port)
          (do ([k 0 (fx+ k 1)]) ((fx= k n))
            (put-string port (format "<body ~a=1><html ~a=1>" (colliding-name k) (colliding-name k)))))))
    2000))

;; 500 formatting elements closed by a p end tag are reopened before each
;; later div, so each 12 bytes of input would create 501 elements.
(define (reconstructions n)
  (string-append "<p>" (apply string-append (map (lambda (k) (format "<b id=~a>" k)) (iota 500)))
    "</p>" (repeat n "<div>x</div>")))

(test "elements past the input's allowance raise, in bounded memory"
  (for-each
    (lambda (n)
      (let ([input (string->utf8 (reconstructions n))])
        (collect (collect-maximum-generation))
        (reset-maximum-memory-bytes!)
        (let* ([base (current-memory-bytes)]
               [c (guard (c [#t c]) (read-html input) #f)]
               [peak (- (maximum-memory-bytes) base)])
          (check (html-element-limit-condition? c))
          (check (error? c))
          (check (< 0 (html-element-limit-offset c) (bytevector-length input)))
          (unless (< peak (+ (* 256 (bytevector-length input)) (expt 2 25)))
            (printf "~a bytes of input took ~a bytes of memory\n" (bytevector-length input) peak))
          (check (< peak (+ (* 256 (bytevector-length input)) (expt 2 25)))))))
    '(10000 80000))
  (let ([c (guard (c [#t c]) (read-html (reconstructions 10000)))])
    (check (html-element-limit-condition? c))
    (check (< 0 (html-element-limit-offset c) (string-length (reconstructions 10000)))))
  (check (html-document? (read-html (reconstructions 100)))))

(define (long-name k)
  (string-append (make-string 200 #\a) (number->string k)))

(define (formatting-tag k name value)
  (call-with-string-output-port
    (lambda (port)
      (put-string port "<b")
      (do ([j 0 (fx+ j 1)]) ((fx= j 16))
        (put-string port (format " ~a=\"~a\"" (name j) (if (fx= j 15) k value))))
      (put-string port ">"))))

;; Below 505 open formatting elements, each new one is compared with them all.
(define (noahs-ark n name value)
  (call-with-string-output-port
    (lambda (port)
      (do ([k 0 (fx+ k 1)]) ((fx= k 505))
        (put-string port (formatting-tag k name value)))
      (do ([k 0 (fx+ k 1)]) ((fx= k n))
        (put-string port (formatting-tag (+ k 505) name value))
        (put-string port "</b>")))))

(test "Noah's Ark with long names and values"
  (check-linear "long attribute names"
    (lambda (n) (noahs-ark n long-name "same"))
    300)
  (check-linear "long attribute values"
    (lambda (n) (noahs-ark n (lambda (j) (format "a~a" j)) (make-string 200 #\v)))
    300))

(test "end tags with long unknown names below many open elements"
  (let ([name (make-string 2000 #\x)])
    (check-linear "long end tag names"
      (lambda (n)
        (string-append (repeat 505 (string-append "<" name "a>"))
          (repeat n (string-append "</" name "b>"))))
      600)))

(test "the first of duplicate attributes is kept, in source order"
  (let* ([names (append (map (lambda (k) (format "a~a" k)) (iota 40))
                        (map (lambda (k) (format "a~a" k)) (iota 40)))]
         [p (car (html-element-children
                   (cadr (html-element-children
                           (car (html-document-children
                                  (read-html
                                    (call-with-string-output-port
                                      (lambda (port)
                                        (put-string port "<p")
                                        (let loop ([names names] [k 0])
                                          (unless (null? names)
                                            (put-string port (format " ~a=~a" (car names) k))
                                            (loop (cdr names) (+ k 1))))
                                        (put-string port ">"))))))))))])
    (check-equal? (map (lambda (k) (cons (format "a~a" k) (number->string k))) (iota 40))
      (map (lambda (a) (cons (html-attribute-name a) (html-attribute-value a)))
           (html-element-attributes p)))))

(test "long runs of character references"
  (check-linear "named references" (lambda (n) (repeat n "&amp;&notin;&ampx&#x41;&#65")) 50000)
  (check-linear "references in attributes"
    (lambda (n) (string-append "<p title=\"" (repeat n "&amp;&notin;&ampx&#x41;&#65") "\">"))
    50000)
  (check-linear "unterminated references" (lambda (n) (repeat n "&notit&#x110000;&;&#")) 50000))

(test "misnesting that drives the adoption agency"
  (check-linear "formatting across a block" (lambda (n) (repeat n "<b><p>x</b>y</p>")) 20000)
  (check-linear "anchors in blocks" (lambda (n) (repeat n "<a>1<div>2<a>3</div>4</a>")) 20000)
  (check-linear "many formatting elements closed out of order"
    (lambda (n) (repeat n "<b><i><u><s><em><div>x</b></i></u></s></em></div>")) 5000)
  (check-linear "formatting elements reopened in a table"
    (lambda (n) (string-append (repeat 100 "<b>") "<table>" (repeat n "x<td>y")))
    20000)
  (check-linear "misnested formatting in tables"
    (lambda (n) (repeat n "<table><b><tr><td>x</b></td></tr></table>")) 10000))

(define sample
  (string-append
    "<!DOCTYPE html><html><head><title>t &amp; u</title><style>p{}</style>"
    "<script>if (a < b) { x = '</scr' + 'ipt>'; }</script></head><body>"
    "<table><tr><td>a<b>b<i>c</td></b><td>d</table><p>e<svg viewBox='0 0 1 1'>"
    "<foreignObject><p>f</p></foreignObject><path d=M0/></svg><math><mi>g</mi>"
    "<annotation-xml encoding=text/html><div>h</div></annotation-xml></math>"
    "<template><tr><td>i</template><select><option>j<option>k</select>"
    "<textarea>\nl</textarea><pre>\nm</pre><!-- n --><?o p?><![CDATA[q]]>"
    "<frameset><noscript><p>r</noscript></body></html>"))

(test "every prefix of a document parses"
  (let ([bytes (string->utf8 sample)])
    (do ([k 0 (fx+ k 1)]) ((fx> k (bytevector-length bytes)))
      (let ([prefix (make-bytevector k)])
        (bytevector-copy! bytes 0 prefix 0 k)
        (check (html-document? (read-html prefix)))
        (check (list? (read-html-fragment prefix "td")))))))

(define alphabet
  (list->vector
    (append (bytevector->u8-list (string->utf8 "<>/!-?&#;=\"' \n\tabpdivtrsvgmathlemplatx[]CDATA"))
            '(0 13 #x80 #xbf #xc3 #xe2 #xed #xf0 #xff))))

(define (random-input length)
  (let ([bytes (make-bytevector length)])
    (do ([k 0 (fx+ k 1)]) ((fx= k length) bytes)
      (bytevector-u8-set! bytes k (vector-ref alphabet (random (vector-length alphabet)))))))

(test "random bytes give a tree"
  (random-seed 20261207)
  (do ([k 0 (fx+ k 1)]) ((fx= k 3000))
    (let ([input (random-input (random 300))])
      (check (html-document? (read-html input)))
      (check (list? (read-html-fragment input "select" (html-read-options scripting)))))))
