(define arguments (command-line-arguments))
(define level (string->number (car arguments)))
(define mode (cadr arguments))
(define files (cddr arguments))
(define object-root (format "build/bench/o~a" level))

(define (ensure-directory d)
  (unless (or (string=? d "") (file-directory? d))
    (ensure-directory (path-parent d))
    (mkdir d)))

(ensure-directory (string-append object-root "/src"))
(optimize-level level)
(library-directories (list (cons "src" (string-append object-root "/src"))))
(compile-imported-libraries #t)
(compile-file-message #f)

(import (html read) (html tree))

(define (file-bytes path)
  (call-with-port (open-file-input-port path) get-bytevector-all))

(define (now-ms)
  (let ([t (current-time 'time-monotonic)])
    (+ (* 1000.0 (time-second t)) (/ (time-nanosecond t) 1e6))))

(define (allocated)
  (+ (bytes-allocated) (bytes-deallocated)))

(define (median xs)
  (let ([sorted (list-sort < xs)] [n (length xs)])
    (if (odd? n)
        (list-ref sorted (quotient n 2))
        (/ (+ (list-ref sorted (- (quotient n 2) 1)) (list-ref sorted (quotient n 2))) 2))))

;; Elements, attributes, text characters, comments and DOCTYPEs, as the
;; comparison with other parsers counts them.
(define (tree-counts document)
  (let ([elements 0] [attributes 0] [characters 0] [comments 0] [doctypes 0])
    (define (walk node)
      (cond
        [(html-element? node)
         (set! elements (+ elements 1))
         (set! attributes (+ attributes (length (html-element-attributes node))))
         (for-each walk (html-element-children node))]
        [(html-template-contents? node) (for-each walk (html-template-contents-children node))]
        [(html-text? node) (set! characters (+ characters (string-length (html-text-data node))))]
        [(html-comment? node) (set! comments (+ comments 1))]
        [(html-doctype? node) (set! doctypes (+ doctypes 1))]))
    (for-each walk (html-document-children document))
    (list elements attributes characters comments doctypes)))

;; Bytes in memory; a full collection, three warm-up runs and another full
;; collection; then runs until there are at least 10 and they took at least
;; 1 s. Collections during runs count.
(define (time-file path)
  (let ([bytes (file-bytes path)])
    (collect (collect-maximum-generation))
    (do ([k 0 (+ k 1)]) ((= k 3)) (read-html bytes))
    (collect (collect-maximum-generation))
    (let loop ([times '()] [allocations '()] [total 0.0])
      (if (and (>= (length times) 10) (>= total 1000.0))
          (printf "~a\t~a\t~a\t~a\t~a\t~{~a~^\t~}\n" (path-last path) (bytevector-length bytes)
            (median times) (apply max times) (median allocations)
            (tree-counts (read-html bytes)))
          (let* ([a0 (allocated)]
                 [t0 (now-ms)])
            (read-html bytes)
            (let ([t (- (now-ms) t0)]
                  [a (- (allocated) a0)])
              (loop (cons t times) (cons a allocations) (+ total t))))))))

;; Peak resident set size in kB after one parse, from Linux's /proc; "-"
;; elsewhere.
(define (peak-rss path)
  (read-html (file-bytes path))
  (let ([status "/proc/self/status"])
    (if (file-exists? status)
        (call-with-input-file status
          (lambda (port)
            (let loop ()
              (let ([line (get-line port)])
                (cond
                  [(eof-object? line) "-"]
                  [(and (> (string-length line) 6) (string=? (substring line 0 6) "VmHWM:"))
                   (list->string (filter char-numeric? (string->list line)))]
                  [else (loop)])))))
        "-")))

(cond
  [(string=? mode "time") (for-each time-file files)]
  [(string=? mode "rss") (printf "~a\n" (peak-rss (car files)))]
  [else (errorf 'measure "unknown mode ~a" mode)])
