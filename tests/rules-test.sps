(import (chezscheme) (test) (html rules) (html names))

(define tables
  `((elements . ,html-element-names)
    (obsolete-elements . ,html-obsolete-element-names)
    (attributes . ,html-attribute-names)
    (event-handler-attributes . ,html-event-handler-attribute-names)))

(define (names-of table) (vector->list (cdr (assq table tables))))

(define (in? table name) (and (member name (names-of table)) #t))

(define (ascii-lower-case-name? name)
  (for-all (lambda (c) (or (char<=? #\a c #\z) (char<=? #\0 c #\9) (char=? c #\-)))
    (string->list name)))

(test "each table holds distinct lower-case names in order"
  (for-each
    (lambda (t)
      (let ([names (vector->list (cdr t))])
        (check-equal? '() (filter (lambda (n) (not (ascii-lower-case-name? n))) names))
        (check-equal? names (list-sort string<? names))
        (check-equal? (length names)
          (length
            (fold-left (lambda (seen n) (if (member n seen) seen (cons n seen))) '() names)))))
    tables))

(test "the tables cannot be changed"
  (for-each
    (lambda (t)
      (check (immutable-vector? (cdr t)))
      (check (for-all immutable-string? (vector->list (cdr t)))))
    tables))

(test "the index of elements and the obsolete elements are apart"
  (check-equal? '() (filter (lambda (n) (in? 'elements n)) (names-of 'obsolete-elements)))
  (check (in? 'elements "math"))
  (check (in? 'elements "svg"))
  (check (in? 'elements "selectedcontent"))
  (check (in? 'obsolete-elements "center"))
  (check (not (in? 'elements "center")))
  (check (not (in? 'elements "image"))))

(test "the index of attributes holds no event handler or obsolete attribute"
  (check-equal? '()
    (filter (lambda (n) (in? 'attributes n)) (names-of 'event-handler-attributes)))
  (check (for-all (lambda (n) (string=? "on" (substring n 0 2)))
           (names-of 'event-handler-attributes)))
  (check (not (in? 'attributes "align")))
  (check (not (in? 'attributes "role")))
  (check (in? 'attributes "switch"))
  (check (in? 'attributes "customelementregistry"))
  (check (in? 'attributes "headingoffset"))
  (check (in? 'event-handler-attributes "onscrollend")))

(test "every name in the tables has an atom, and so do the common names outside them"
  (for-each
    (lambda (t)
      (check-equal? '() (filter (lambda (n) (fx= 0 (name-atom n))) (vector->list (cdr t)))))
    tables)
  (check-equal? '()
    (filter (lambda (n) (fx= 0 (name-atom n)))
      '("image" "param" "annotation-xml" "foreignobject" "encoding" "role" "xmlns" "align"
        "bgcolor" "onabort"))))
