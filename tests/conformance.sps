;;; The counts and the skip lists hold for the suites at these commits:
;;;   https://github.com/html5lib/html5lib-tests c777c408b61078ea2eb4acefc2535f54dbc8b28a
;;;   https://github.com/web-platform-tests/wpt 260bb4c1d97dd0d582164952bea9b31dbe56a60a

(import (chezscheme) (json) (html tokenizer) (html tree) (html read))

(define tokenizer-skips
  '(("xmlViolationTests: they expect the infoset coercion of the standard's section 13.2.9, not tokens"
     "xmlViolation.test#x1" "xmlViolation.test#x2" "xmlViolation.test#x3"
     "xmlViolation.test#x4")
    ("the input holds a lone surrogate (U+D800, U+DFFF), which no Chez string holds"
     "unicodeCharsProblematic.test#1" "unicodeCharsProblematic.test#2"
     "unicodeCharsProblematic.test#3" "unicodeCharsProblematic.test#4")))

;; The data is kept with each id, so that a test that moves within its file
;; fails instead of being skipped. A test that sets no scripting mode runs
;; in both.
(define tree-skips
  '(("selectedcontent takes a clone of the selected option in the DOM's insertion steps, which are not part of tree construction"
     ("webkit02.dat#45" "<select><button><selectedcontent></button><option>X")
     ("webkit02.dat#46" "<select><button><selectedcontent></button><option>x<i>i<b>ib</i>b")
     ("webkit02.dat#47" "<select><button><selectedcontent></button><option>X<option>Y")
     ("webkit02.dat#48" "<select><button><selectedcontent></button><option>X<option selected>Y")
     ("webkit02.dat#45 scripting off" "<select><button><selectedcontent></button><option>X")
     ("webkit02.dat#46 scripting off" "<select><button><selectedcontent></button><option>x<i>i<b>ib</i>b")
     ("webkit02.dat#47 scripting off" "<select><button><selectedcontent></button><option>X<option>Y")
     ("webkit02.dat#48 scripting off" "<select><button><selectedcontent></button><option>X<option selected>Y"))))

(define (skip-ids skips)
  (apply append
    (map (lambda (group) (map (lambda (entry) (if (pair? entry) (car entry) entry)) (cdr group)))
         skips)))

(define (check-skips label skips skipped)
  (let* ([expected (skip-ids skips)]
         [unexpected (filter (lambda (id) (not (member id expected))) skipped)]
         [missing (filter (lambda (id) (not (member id skipped))) expected)])
    (for-each (lambda (id) (printf "~a: skipped, but not listed: ~a\n" label id)) unexpected)
    (for-each (lambda (id) (printf "~a: listed, but not skipped: ~a\n" label id)) missing)
    (for-each
      (lambda (group)
        (printf "~a: skipped: ~a\n" label (car group))
        (for-each (lambda (entry) (printf "  ~a\n" (if (pair? entry) (car entry) entry)))
          (cdr group)))
      skips)
    (and (null? unexpected) (null? missing))))

(define-record-type file-results
  (sealed #t)
  (fields file passed skipped failures))

(define (report label results limit show)
  (let ([skipped (apply append (map file-results-skipped results))]
        [failures (apply append (map file-results-failures results))])
    (for-each
      (lambda (r)
        (printf "~a: ~a passed, ~a failed, ~a skipped\n" (file-results-file r)
          (file-results-passed r) (length (file-results-failures r))
          (length (file-results-skipped r))))
      results)
    (printf "~a: ~a passed, ~a failed, ~a skipped\n" label
      (apply + (map file-results-passed results)) (length failures) (length skipped))
    (let loop ([failures failures] [k 0])
      (when (and (pair? failures) (< k limit))
        (show (car failures))
        (loop (cdr failures) (+ k 1))))
    (values skipped (length failures))))

(define (sorted-files dir extension keep?)
  (list-sort string<?
    (filter (lambda (file) (and (equal? (path-extension file) extension) (keep? file)))
            (directory-list dir))))

(define (condition->string e)
  (call-with-string-output-port
    (lambda (port) (if (condition? e) (display-condition e port) (write e port)))))

(define initial-states
  '(("Data state" . data)
    ("PLAINTEXT state" . plaintext)
    ("RCDATA state" . rcdata)
    ("RAWTEXT state" . rawtext)
    ("Script data state" . script-data)
    ("CDATA section state" . cdata-section)))

(define (tokens input state last-start-tag)
  (let ([tz (make-html-tokenizer (string->utf8 input))])
    (html-tokenizer-state-set! tz state)
    (html-tokenizer-last-start-tag-set! tz last-start-tag)
    (let loop ([out '()])
      (case (html-tokenizer-next! tz)
        [(end-of-file) (reverse out)]
        [(characters)
         (let ([text (html-token-data tz)])
           (loop (if (and (pair? out) (equal? (caar out) "Character"))
                     (cons (list "Character" (string-append (cadar out) text)) (cdr out))
                     (cons (list "Character" text) out))))]
        [(start-tag)
         (loop (cons (append (list "StartTag" (html-token-name tz)
                               (map (lambda (a) (cons (html-attribute-name a) (html-attribute-value a)))
                                    (html-token-attributes tz)))
                             (if (html-token-self-closing? tz) '(#t) '()))
                     out))]
        [(end-tag) (loop (cons (list "EndTag" (html-token-name tz)) out))]
        [(comment) (loop (cons (list "Comment" (html-token-data tz)) out))]
        [(processing-instruction)
         (loop (cons (list "ProcessingInstruction" (html-token-name tz) (html-token-data tz)) out))]
        [(doctype)
         (loop (cons (list "DOCTYPE" (html-token-name tz) (html-token-public-id tz)
                       (html-token-system-id tz) (not (html-token-force-quirks? tz)))
                     out))]))))

;; #f when an escape is a lone surrogate, which no string holds.
(define (unescape str)
  (let ([n (string-length str)])
    (let loop ([k 0] [out '()])
      (cond
        [(fx>= k n) (list->string (reverse out))]
        [(and (char=? (string-ref str k) #\\)
              (fx<= (fx+ k 6) n)
              (char=? (string-ref str (fx+ k 1)) #\u))
         (let ([code (string->number (substring str (fx+ k 2) (fx+ k 6)) 16)])
           (and (not (and (fx>= code #xd800) (fx<= code #xdfff)))
                (loop (fx+ k 6) (cons (integer->char code) out))))]
        [else (loop (fx+ k 1) (cons (string-ref str k) out))]))))

(define (json-null->false x)
  (if (eq? x 'null) #f x))

(define (expected-token token escape)
  (let ([items (vector->list token)])
    (cond
      [(equal? (car items) "StartTag")
       (append
         (list "StartTag" (escape (cadr items))
           (map (lambda (pair) (cons (escape (car pair)) (escape (cdr pair)))) (caddr items)))
         (if (and (pair? (cdddr items)) (eq? (cadddr items) #t)) '(#t) '()))]
      [(equal? (car items) "DOCTYPE")
       (list "DOCTYPE" (json-null->false (cadr items)) (json-null->false (caddr items))
         (json-null->false (cadddr items)) (car (cddddr items)))]
      [else (cons (car items) (map escape (cdr items)))])))

(define (normalize tokens)
  (map (lambda (token)
         (if (equal? (car token) "StartTag")
             (cons* (car token) (cadr token)
               (list-sort (lambda (a b) (string<? (car a) (car b))) (caddr token))
               (cdddr token))
             token))
       tokens))

(define (merge-characters tokens)
  (let loop ([rest tokens] [out '()])
    (cond
      [(null? rest) (reverse out)]
      [(and (equal? (caar rest) "Character") (pair? out) (equal? (caar out) "Character"))
       (loop (cdr rest)
         (cons (list "Character" (string-append (cadar out) (cadar rest))) (cdr out)))]
      [else (loop (cdr rest) (cons (car rest) out))])))

(define (field object key default)
  (cond [(assoc key object) => cdr] [else default]))

(define (run-tokenizer-file dir file)
  (let* ([json (call-with-port (open-file-input-port (string-append dir "/" file)) json-read)]
         [tests (vector->list (field json "tests" '#()))]
         [skipped (map (lambda (k) (format "~a#x~a" file (fx+ k 1)))
                       (iota (vector-length (field json "xmlViolationTests" '#()))))]
         [passed 0]
         [failures '()])
    (let loop ([tests tests] [k 1])
      (unless (null? tests)
        (let* ([test (car tests)]
               [escape (if (eq? (field test "doubleEscaped" #f) #t) unescape values)]
               [input (escape (field test "input" #f))]
               [expected (and input
                              (let ([expected (map (lambda (token) (expected-token token escape))
                                                   (vector->list (field test "output" '#())))])
                                (and (not (exists (lambda (token)
                                                    (and (not (equal? (car token) "DOCTYPE"))
                                                         (memq #f token)))
                                                  expected))
                                     expected)))]
               [states (vector->list (field test "initialStates" '#("Data state")))]
               [id (format "~a#~a" file k)])
          (for-each
            (lambda (state-name)
              (let ([id (if (pair? (cdr states)) (string-append id " " state-name) id)])
                (if (not expected)
                    (set! skipped (append skipped (list id)))
                    (let ([actual (guard (e [#t (string-append "raised: " (condition->string e))])
                                    (tokens input (cdr (assoc state-name initial-states))
                                      (field test "lastStartTag" #f)))])
                      (if (equal? (and (list? actual) (normalize actual))
                                  (normalize (merge-characters expected)))
                          (set! passed (fx+ passed 1))
                          (set! failures
                            (cons (list id (field test "description" "") input actual expected)
                                  failures)))))))
            states)
          (loop (cdr tests) (fx+ k 1)))))
    (make-file-results file passed skipped (reverse failures))))

(define (run-tokenizer-tests html5lib-dir)
  (let ([dir (string-append html5lib-dir "/tokenizer")])
    (let-values ([(skipped failed)
                  (report "html5lib tokenizer tests"
                    (map (lambda (file) (run-tokenizer-file dir file))
                         (sorted-files dir "test" (lambda (file) #t)))
                    20
                    (lambda (failure) (write failure) (newline)))])
      (and (check-skips "html5lib tokenizer tests" tokenizer-skips skipped)
           (zero? failed)))))

(define (namespace-prefix namespace)
  (case namespace
    [(svg) "svg "]
    [(mathml) "math "]
    [(xlink) "xlink "]
    [(xml) "xml "]
    [(xmlns) "xmlns "]
    [else ""]))

(define (tree-dump nodes)
  (call-with-string-output-port
    (lambda (out)
      (define (line level . strings)
        (put-string out "| ")
        (put-string out (make-string (* 2 level) #\space))
        (for-each (lambda (s) (put-string out s)) strings)
        (newline out))
      (define (dump node level)
        (cond
          [(html-element? node)
           (line level "<" (namespace-prefix (html-element-namespace node))
             (html-element-name node) ">")
           (for-each
             (lambda (attribute) (line (+ level 1) (car attribute) "=\"" (cdr attribute) "\""))
             (list-sort (lambda (a b) (string<? (car a) (car b)))
               (map (lambda (a)
                      (cons (string-append (namespace-prefix (html-attribute-namespace a))
                              (html-attribute-name a))
                            (html-attribute-value a)))
                    (html-element-attributes node))))
           (for-each (lambda (child) (dump child (+ level 1))) (html-element-children node))]
          [(html-template-contents? node)
           (line level "content")
           (for-each (lambda (child) (dump child (+ level 1)))
             (html-template-contents-children node))]
          [(html-text? node) (line level "\"" (html-text-data node) "\"")]
          [(html-comment? node) (line level "<!-- " (html-comment-data node) " -->")]
          [(html-processing-instruction? node)
           (line level "<?" (html-processing-instruction-target node) " "
             (html-processing-instruction-data node) "?>")]
          [(html-doctype? node)
           (let ([public (or (html-doctype-public-id node) "")]
                 [system (or (html-doctype-system-id node) "")])
             (if (and (string=? public "") (string=? system ""))
                 (line level "<!DOCTYPE " (html-doctype-name node) ">")
                 (line level "<!DOCTYPE " (html-doctype-name node) " \"" public "\" \"" system
                   "\">")))]
          [else (line level "?" (format "~s" node))]))
      (for-each (lambda (node) (dump node 0)) nodes))))

(define-record-type dat-test
  (sealed #t)
  (fields id data context scripting? expected))

(define (read-lines path)
  (call-with-input-file path
    (lambda (port)
      (let loop ([out '()])
        (let ([line (get-line port)])
          (if (eof-object? line) (reverse out) (loop (cons line out))))))))

(define (string-join strings separator)
  (if (null? strings)
      ""
      (apply string-append (car strings)
        (map (lambda (s) (string-append separator s)) (cdr strings)))))

(define (heading? line)
  (and (fx> (string-length line) 0) (char=? (string-ref line 0) #\#)))

(define (take-section lines)
  (let loop ([lines lines] [out '()])
    (if (or (null? lines) (heading? (car lines)))
        (values (reverse out) lines)
        (loop (cdr lines) (cons (car lines) out)))))

(define (string-trim s)
  (let* ([n (string-length s)]
         [start (let loop ([k 0])
                  (if (and (< k n) (char-whitespace? (string-ref s k))) (loop (+ k 1)) k))]
         [end (let loop ([k n])
                (if (and (> k start) (char-whitespace? (string-ref s (- k 1)))) (loop (- k 1)) k))])
    (substring s start end)))

(define (read-options lines context scripting)
  (let ([head (car lines)])
    (cond
      [(equal? head "#document") (values context scripting (cdr lines))]
      [(equal? head "#document-fragment")
       (read-options (cddr lines) (string-trim (cadr lines)) scripting)]
      [(equal? head "#script-on")
       (let-values ([(ignored rest) (take-section (cdr lines))])
         (read-options rest context #t))]
      [(equal? head "#script-off")
       (let-values ([(ignored rest) (take-section (cdr lines))])
         (read-options rest context #f))]
      [else
       (let-values ([(ignored rest) (take-section (cdr lines))])
         (read-options rest context scripting))])))

(define (take-document lines)
  (let loop ([lines lines] [out '()] [quote? #f])
    (if (or (null? lines) (and (not quote?) (string=? (car lines) "")))
        (values (apply string-append (map (lambda (line) (string-append line "\n")) (reverse out)))
                lines)
        (let* ([line (car lines)]
               [bar? (and (fx> (string-length line) 0) (char=? (string-ref line 0) #\|))]
               [trimmed (string-trim (if bar? (substring line 1 (string-length line)) line))]
               [n (string-length trimmed)]
               [quote? (if (fx= n 0)
                           quote?
                           (let ([open? (or quote? (and bar? (char=? (string-ref trimmed 0) #\")))])
                             (if (and (char=? (string-ref trimmed (fx- n 1)) #\")
                                      (not (and bar? (fx= n 1))))
                                 #f
                                 open?)))])
          (loop (cdr lines) (cons line out) quote?)))))

(define (read-dat-file dir file)
  (let loop ([lines (read-lines (string-append dir "/" file))] [tests '()] [k 1])
    (cond
      [(null? lines) (reverse tests)]
      [(not (equal? (car lines) "#data")) (loop (cdr lines) tests k)]
      [else
       (let*-values ([(data rest) (take-section (cdr lines))]
                     [(context scripting rest) (read-options rest #f 'both)]
                     [(expected rest) (take-document rest)])
         (let ([id (format "~a#~a" file k)]
               [data (string-join data "\n")])
           (loop rest
             (case scripting
               [(both)
                (cons* (make-dat-test (string-append id " scripting off") data context #f expected)
                       (make-dat-test id data context #t expected)
                       tests)]
               [else (cons (make-dat-test id data context scripting expected) tests)])
             (fx+ k 1))))])))

(define (context-element context)
  (let loop ([k 0])
    (cond
      [(= k (string-length context)) context]
      [(char=? (string-ref context k) #\space)
       (make-html-element
         (if (string=? (substring context 0 k) "svg") 'svg 'mathml)
         (substring context (+ k 1) (string-length context))
         '() '())]
      [else (loop (+ k 1))])))

(define (actual-dump test)
  (let ([options (if (dat-test-scripting? test) (html-read-options scripting) (html-read-options))])
    (tree-dump
      (if (dat-test-context test)
          (read-html-fragment (dat-test-data test) (context-element (dat-test-context test))
            options)
          (html-document-children (read-html (dat-test-data test) options))))))

(define (run-dat-file file tests)
  (let ([listed-entries (apply append (map cdr tree-skips))])
    (let loop ([tests tests] [passed 0] [skipped '()] [failures '()])
      (if (null? tests)
          (make-file-results file passed (reverse skipped) (reverse failures))
          (let* ([test (car tests)]
                 [listed (assoc (dat-test-id test) listed-entries)])
            (cond
              [(and listed (equal? (cadr listed) (dat-test-data test)))
               (loop (cdr tests) passed (cons (dat-test-id test) skipped) failures)]
              [listed
               (loop (cdr tests) passed skipped
                 (cons (list test "listed as skipped with other data") failures))]
              [else
               (let ([actual (guard (e [#t (string-append "raised: " (condition->string e))])
                               (actual-dump test))])
                 (if (equal? actual (dat-test-expected test))
                     (loop (cdr tests) (fx+ passed 1) skipped failures)
                     (loop (cdr tests) passed skipped (cons (list test actual) failures))))]))))))

(define (show-tree-failure failure)
  (let ([test (car failure)])
    (printf "--- ~a context ~a scripting ~a\n" (dat-test-id test) (dat-test-context test)
      (dat-test-scripting? test))
    (write (dat-test-data test))
    (newline)
    (printf "expected:\n~aactual:\n~a\n" (dat-test-expected test) (cadr failure))))

;; scripted_*.dat need a script engine.
(define (run-tree-tests wpt-dir)
  (let ([dir (string-append wpt-dir "/html/syntax/parsing/resources")])
    (let-values ([(skipped failed)
                  (report "tree construction tests"
                    (map (lambda (file) (run-dat-file file (read-dat-file dir file)))
                         (sorted-files dir "dat"
                           (lambda (file)
                             (not (and (>= (string-length file) 9)
                                       (string=? (substring file 0 9) "scripted_"))))))
                    20 show-tree-failure)])
      (and (check-skips "tree construction tests" tree-skips skipped)
           (zero? failed)))))

(let ([args (command-line-arguments)])
  (unless (= (length args) 2)
    (errorf 'conformance "usage: conformance.sps HTML5LIB-TESTS-DIR WPT-DIR"))
  (let* ([tokenizer-ok? (run-tokenizer-tests (car args))]
         [tree-ok? (run-tree-tests (cadr args))])
    (exit (if (and tokenizer-ok? tree-ok?) 0 1))))
