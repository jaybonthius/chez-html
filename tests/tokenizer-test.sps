(import (chezscheme) (test) (html tokenizer) (html tree))

(define (token-list tz)
  (let loop ([out '()])
    (let ([kind (html-tokenizer-next! tz)])
      (if (eq? kind 'end-of-file)
          (reverse (cons (list kind (html-token-start tz)) out))
          (loop (cons (case kind
                        [(start-tag end-tag) (list kind (html-token-start tz) (html-token-name tz))]
                        [(characters comment) (list kind (html-token-start tz) (html-token-data tz))]
                        [else (list kind (html-token-start tz))])
                      out))))))

(define (bytevector-append . parts)
  (call-with-bytevector-output-port
    (lambda (port) (for-each (lambda (part) (put-bytevector port part)) parts))))

(test "tokens and where they start"
  (check-equal?
    '((start-tag 0 "p") (characters 3 "a") (characters 4 "\x0;") (characters 5 "b")
      (comment 6 "c") (end-tag 14 "p") (end-of-file 18))
    (token-list (make-html-tokenizer (bytevector-append (string->utf8 "<p>a") #vu8(0)
                                       (string->utf8 "b<!--c--></p>"))))))

(test "the start index counts from the start of the bytevector"
  (check-equal? '((start-tag 3 "b") (end-of-file 6))
    (token-list (make-html-tokenizer (string->utf8 "xyz<b>") 3))))

(test "states set between tokens"
  (let ([tz (make-html-tokenizer (string->utf8 "<title><b></title><b>"))])
    (check-equal? 'start-tag (html-tokenizer-next! tz))
    (html-tokenizer-state-set! tz (html-tokenizer-state rcdata))
    (check-equal? 'characters (html-tokenizer-next! tz))
    (check-equal? "<b>" (html-token-data tz))
    (check-equal? 'end-tag (html-tokenizer-next! tz))
    (check-equal? 'start-tag (html-tokenizer-next! tz))
    (check-equal? "b" (html-token-name tz))
    (check-equal? 'end-of-file (html-tokenizer-next! tz))
    (check-equal? 'end-of-file (html-tokenizer-next! tz))))

(test "CDATA sections only where a tree builder allows them"
  (let ([tz (make-html-tokenizer (string->utf8 "<![CDATA[x]]>"))])
    (check-equal? 'comment (html-tokenizer-next! tz)))
  (let ([tz (make-html-tokenizer (string->utf8 "<![CDATA[x]]>"))])
    (html-tokenizer-cdata-allowed-set! tz #t)
    (check-equal? 'characters (html-tokenizer-next! tz))
    (check-equal? "x" (html-token-data tz))))

(test "a DOCTYPE"
  (let ([tz (make-html-tokenizer (string->utf8 "<!DOCTYPE HTML PUBLIC \"p\" 's'>"))])
    (check-equal? 'doctype (html-tokenizer-next! tz))
    (check-equal? '("html" "p" "s" #f)
      (list (html-token-name tz) (html-token-public-id tz) (html-token-system-id tz)
            (html-token-force-quirks? tz)))))

(test "attributes: the first of duplicates, in source order, also past 16"
  (let ([tz (make-html-tokenizer
              (string->utf8
                (call-with-string-output-port
                  (lambda (port)
                    (put-string port "<p")
                    (do ([k 0 (+ k 1)]) ((= k 30)) (put-string port (format " n~a='~a'" (mod (- 29 k) 20) k)))
                    (put-string port "/>")))))])
    (check-equal? 'start-tag (html-tokenizer-next! tz))
    (check (html-token-self-closing? tz))
    (check-equal? (map (lambda (k) (cons (format "n~a" (mod (- 29 k) 20)) (number->string k))) (iota 20))
      (map (lambda (a) (cons (html-attribute-name a) (html-attribute-value a)))
           (html-token-attributes tz)))))

(test "arguments are checked"
  (check-raises assertion-violation? (make-html-tokenizer "<p>"))
  (check-raises assertion-violation? (make-html-tokenizer (bytevector 1 2) 3))
  (check-raises assertion-violation? (html-tokenizer-next! 'x))
  (let ([tz (make-html-tokenizer (bytevector))])
    (check-raises assertion-violation? (html-tokenizer-state-set! tz 'cdata))
    (check-raises assertion-violation? (html-tokenizer-last-start-tag-set! tz "P"))
    (check-raises assertion-violation? (html-tokenizer-cdata-allowed-set! tz 'yes))))
