(define arguments (command-line-arguments))
(define scheme (car arguments))
(define corpus (cadr arguments))

(define files
  (map (lambda (f) (string-append corpus "/" f))
       (list-sort string<?
         (filter (lambda (f) (equal? (path-extension f) "html")) (directory-list corpus)))))

;; Each level runs in a process of its own, as optimize-level applies to the
;; libraries a process compiles.
(define (measure level mode files)
  (let-values ([(to-stdin from-stdout from-stderr pid)
                (open-process-ports
                  (format "~a -q --script bench/measure.ss ~a ~a~{ '~a'~}" scheme level mode files)
                  (buffer-mode block) (native-transcoder))])
    (close-port to-stdin)
    (let loop ([lines '()])
      (let ([line (get-line from-stdout)])
        (if (eof-object? line)
            (let ([errors (get-string-all from-stderr)])
              (unless (eof-object? errors) (display errors (current-error-port)))
              (reverse lines))
            (loop (cons line lines)))))))

(define (split-tabs line)
  (let loop ([chars (string->list line)] [field '()] [out '()])
    (cond
      [(null? chars) (reverse (cons (list->string (reverse field)) out))]
      [(char=? (car chars) #\tab) (loop (cdr chars) '() (cons (list->string (reverse field)) out))]
      [else (loop (cdr chars) (cons (car chars) field) out)])))

(define (timings level)
  (map (lambda (line)
         (let ([fields (split-tabs line)])
           (cons (car fields) (map string->number (cdr fields)))))
       (measure level "time" files)))

(define (peak-rss level file)
  (let ([out (measure level "rss" (list file))])
    (if (and (pair? out) (string->number (car out)))
        (format "~,1f" (/ (string->number (car out)) 1024.0))
        "-")))

(define (ms x) (if (< x 10) (format "~,3f" x) (format "~,1f" x)))

(define o2 (timings 2))
(define o3 (timings 3))

(printf "| file | KB | o2 median ms | o2 max ms | o2 MB/s | o2 alloc MB | o2 RSS MB | o3 median ms | o3 max ms | o3 MB/s | o3 alloc MB | o3 RSS MB |\n")
(printf "|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|\n")
(for-each
  (lambda (file a b)
    (define (columns row level)
      (let ([bytes (list-ref row 1)] [median (list-ref row 2)] [max (list-ref row 3)]
            [alloc (list-ref row 4)])
        (format "~a | ~a | ~a | ~,1f | ~a" (ms median) (ms max) (exact (round (/ bytes median 1000.0)))
          (/ alloc 1e6) (peak-rss level file))))
    (printf "| ~a | ~a | ~a | ~a |\n" (path-root (car a)) (exact (round (/ (list-ref a 1) 1000.0)))
      (columns a 2) (columns b 3)))
  files o2 o3)
(let ([bytes (apply + (map cadr o2))])
  (printf "\nAll files: ~a MB/s at optimize-level 2, ~a MB/s at 3 (total bytes over the sum of medians).\n"
    (exact (round (/ bytes (apply + (map caddr o2)) 1000.0)))
    (exact (round (/ bytes (apply + (map caddr o3)) 1000.0)))))
(printf "\n| file | elements | attributes | text chars | comments | doctypes |\n|---|--:|--:|--:|--:|--:|\n")
(for-each
  (lambda (row)
    (printf "| ~a |~{ ~a |~}\n" (path-root (car row)) (list-tail row 5)))
  o2)
