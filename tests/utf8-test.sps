(import (chezscheme) (test) (html read) (html tree))

;; Expected decodings are Python's errors="replace" decoder, which reads
;; ill-formed UTF-8 as the WHATWG decoder does: one U+FFFD for each maximal
;; subpart of an ill-formed sequence.
(define cases
  '((#vu8(#xed #xa0 #x80) . (#xfffd #xfffd #xfffd))
    (#vu8(#xf0 #x80 #x80) . (#xfffd #xfffd #xfffd))
    (#vu8(#xe0 #x80) . (#xfffd #xfffd))
    (#vu8(#xc0 #xaf) . (#xfffd #xfffd))
    (#vu8(#xf4 #x90 #x80 #x80) . (#xfffd #xfffd #xfffd #xfffd))
    (#vu8(#xe2 #x82) . (#xfffd))
    (#vu8(#xff) . (#xfffd))
    (#vu8(#x80 #x80) . (#xfffd #xfffd))
    (#vu8(#x61 #xc3) . (#x61 #xfffd))
    (#vu8(#xf0 #x9f #x98 #x80) . (#x1f600))
    (#vu8(#xf0 #x9f #x98) . (#xfffd))
    (#vu8(#xe2 #x82 #xac #xe2 #x82) . (#x20ac #xfffd))))

(define (expected-string codes)
  (list->string (map integer->char codes)))

(define (bytes-append . parts)
  (call-with-bytevector-output-port
    (lambda (port) (for-each (lambda (part) (put-bytevector port part)) parts))))

(define (body-children document)
  (let* ([html (car (html-document-children document))]
         [body (cadr (html-element-children html))])
    (html-element-children body)))

(define (only-element document)
  (car (body-children document)))

(test "ill-formed UTF-8 in text"
  (for-each
    (lambda (c)
      (let ([p (only-element (read-html (bytes-append (string->utf8 "<p>") (car c) (string->utf8 "<!-- -->"))))])
        (check-equal? (expected-string (cdr c)) (html-text-data (car (html-element-children p))))))
    cases))

(test "ill-formed UTF-8 at the end of input"
  (for-each
    (lambda (c)
      (let ([p (only-element (read-html (bytes-append (string->utf8 "<p>") (car c))))])
        (check-equal? (expected-string (cdr c)) (html-text-data (car (html-element-children p))))))
    cases))

(test "ill-formed UTF-8 in attribute values"
  (for-each
    (lambda (quote-bytes)
      (for-each
        (lambda (c)
          (let ([p (only-element
                     (read-html (bytes-append (string->utf8 "<p title=") quote-bytes (car c)
                                  quote-bytes (string->utf8 " id=x>"))))])
            (check-equal? (expected-string (cdr c))
              (html-attribute-value (car (html-element-attributes p))))))
        cases))
    (list (string->utf8 "\"") (string->utf8 "'") (string->utf8 ""))))

(test "ill-formed UTF-8 in comments and names"
  (for-each
    (lambda (c)
      (let* ([document (read-html (bytes-append (string->utf8 "<body><!--") (car c)
                                    (string->utf8 "--><x") (car c) (string->utf8 " a")
                                    (car c) (string->utf8 "=1>")))]
             [children (body-children document)]
             [element (cadr children)])
        (check-equal? (expected-string (cdr c)) (html-comment-data (car children)))
        (check-equal? (string-append "x" (expected-string (cdr c))) (html-element-name element))
        (check-equal? (string-append "a" (expected-string (cdr c)))
          (html-attribute-name (car (html-element-attributes element))))))
    cases))

(test "a byte order mark leading bytes is not text; one in a string is"
  (check-equal? '()
    (body-children (read-html (bytevector #xef #xbb #xbf))))
  (check-equal? "\xfeff;a"
    (html-text-data (car (body-children (read-html (bytevector #xef #xbb #xbf #xef #xbb #xbf #x61))))))
  (check-equal? "\xfeff;a"
    (html-text-data (car (body-children (read-html "\xfeff;a"))))))
