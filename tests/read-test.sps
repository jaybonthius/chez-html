#!chezscheme
(import (chezscheme) (test) (html read) (html tree))

(define (html-of document)
  (find html-element? (html-document-children document)))

(define (body document)
  (cadr (html-element-children (html-of document))))

(define (attribute-triples element)
  (map (lambda (a) (list (html-attribute-namespace a) (html-attribute-name a) (html-attribute-value a)))
       (html-element-attributes element)))

(test "a document"
  (let* ([document (read-html "<!DOCTYPE html><title>T</title><p class=a>x<!--c--><?pi d?>")]
         [children (html-document-children document)]
         [html (cadr children)]
         [head (car (html-element-children html))]
         [p (car (html-element-children (body document)))])
    (check (html-doctype? (car children)))
    (check-equal? "html" (html-doctype-name (car children)))
    (check-equal? #f (html-doctype-public-id (car children)))
    (check-equal? '(html "html") (list (html-element-namespace html) (html-element-name html)))
    (check-equal? "T" (html-text-data (car (html-element-children (car (html-element-children head))))))
    (check-equal? '((#f "class" "a")) (attribute-triples p))
    (let ([nodes (html-element-children p)])
      (check-equal? "x" (html-text-data (car nodes)))
      (check-equal? "c" (html-comment-data (cadr nodes)))
      (check-equal? '("pi" "d")
        (list (html-processing-instruction-target (caddr nodes))
              (html-processing-instruction-data (caddr nodes)))))))

(test "bytes and strings read alike"
  (let ([text "<p>caf\xe9; &euro;</p>"])
    (check-equal?
      (html-text-data (car (html-element-children (car (html-element-children (body (read-html text)))))))
      (html-text-data
        (car (html-element-children
               (car (html-element-children (body (read-html (string->utf8 text))))))))))
  (check-equal? "caf\xe9; \x20ac;"
    (html-text-data
      (car (html-element-children (car (html-element-children (body (read-html "<p>caf\xe9; &euro;")))))))))

(test "scripting decides how noscript is read"
  (let ([source "<body><noscript><p>x</p></noscript>"])
    (check (html-element?
             (car (html-element-children
                    (car (html-element-children (body (read-html source))))))))
    (check (html-text?
             (car (html-element-children
                    (car (html-element-children
                           (body (read-html source (html-read-options scripting)))))))))))

(test "SVG and MathML names and attributes"
  (let* ([svg (car (html-element-children
                     (body (read-html "<svg viewbox='0 0 1 1' xlink:href=a><clippath/></svg>"))))]
         [clip-path (car (html-element-children svg))])
    (check-equal? '(svg "svg") (list (html-element-namespace svg) (html-element-name svg)))
    (check-equal? '((#f "viewBox" "0 0 1 1") (xlink "href" "a")) (attribute-triples svg))
    (check-equal? "clipPath" (html-element-name clip-path)))
  (let ([math (car (html-element-children (body (read-html "<math definitionurl=u><mi>x"))))])
    (check-equal? 'mathml (html-element-namespace math))
    (check-equal? '((#f "definitionURL" "u")) (attribute-triples math))))

(test "a template's contents"
  (let* ([template (car (html-element-children
                          (car (html-element-children
                                 (car (html-document-children
                                        (read-html "<template><tr><td>x</td></tr></template>")))))))]
         [children (html-element-children template)])
    (check-equal? 1 (length children))
    (check (html-template-contents? (car children)))
    (check-equal? "tr" (html-element-name (car (html-template-contents-children (car children)))))))

(test "fragments"
  (let ([nodes (read-html-fragment "<td>a</td><td>b" "tr")])
    (check-equal? '("td" "td") (map html-element-name nodes)))
  (check-equal? '("x</title>")
    (map html-text-data (read-html-fragment "x</title>" "title")))
  (let ([nodes (read-html-fragment "<p>a</p>" (make-html-element 'svg "foreignObject" '() '()))])
    (check-equal? '(html) (map html-element-namespace nodes)))
  (let ([nodes (read-html-fragment "<p>a" (make-html-element 'svg "g" '() '()))])
    (check-equal? '(html) (map html-element-namespace nodes)))
  (let ([nodes (read-html-fragment "<g>a" (make-html-element 'svg "g" '() '()))])
    (check-equal? '(svg) (map html-element-namespace nodes))))

(test "attribute merging from later html and body start tags"
  (let ([html (car (html-document-children (read-html "<html a=1><body b=2><body b=3 c=4><html a=5 d=6>")))])
    (check-equal? '((#f "a" "1") (#f "d" "6")) (attribute-triples html))
    (check-equal? '((#f "b" "2") (#f "c" "4")) (attribute-triples (cadr (html-element-children html))))))

(test "names the parser knows are shared and immutable"
  (let* ([document (read-html "<div class=a></div><div class=b></div>")]
         [divs (html-element-children (body document))])
    (check (eq? (html-element-name (car divs)) (html-element-name (cadr divs))))
    (check-raises assertion-violation? (#2%string-set! (html-element-name (car divs)) 0 #\x))))

(test "the tree's records do not expose their fields to record-rtd"
  (let ([p (car (html-element-children (body (read-html "<p>x"))))])
    (check (not (record? p)))
    (check (not (record? (car (html-element-children p)))))
    (check (not (record? (read-html "x"))))))

(test "arguments are checked"
  (check-raises assertion-violation? (read-html 'x))
  (check-raises assertion-violation? (read-html "x" '(scripting)))
  (check-raises assertion-violation? (read-html-fragment "x" ""))
  (check-raises assertion-violation? (read-html-fragment "x" 'div))
  (check-raises assertion-violation? (make-html-element 'xlink "p" '() '()))
  (check-raises assertion-violation? (make-html-element 'html "p" '(("a" . "b")) '()))
  (check-raises assertion-violation? (make-html-element 'html "p" '() '("text")))
  (check-raises assertion-violation? (make-html-attribute 'svg "a" "b"))
  (check-raises assertion-violation? (make-html-doctype "html" 1 #f))
  (check-raises assertion-violation? (make-html-document (list (make-html-attribute #f "a" "b")))))
