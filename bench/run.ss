(define scheme (car (command-line-arguments)))
(define dependencies (cadr (command-line-arguments)))
(define rounds (string->number (caddr (command-line-arguments))))

(define (lines-of command)
  (let-values ([(to from errors pid) (open-process-ports command (buffer-mode block) (native-transcoder))])
    (close-port to)
    (let loop ([lines '()])
      (let ([line (get-line from)])
        (if (eof-object? line)
            (let ([problems (get-string-all errors)])
              (close-port from)
              (close-port errors)
              (unless (eof-object? problems) (display problems (current-error-port)))
              (reverse lines))
            (loop (cons line lines)))))))

(define (chez level program . arguments)
  (format "~a --libdirs 'src::build/o~a/src:~a' --program build/o~a/bench/~a.so~{ ~a~}"
    scheme level dependencies level program arguments))

(define (words line)
  (let loop ([chars (string->list line)] [word '()] [words '()])
    (define (flush) (if (null? word) words (cons (list->string (reverse word)) words)))
    (cond
      [(null? chars) (reverse (flush))]
      [(char=? (car chars) #\space) (loop (cdr chars) '() (flush))]
      [else (loop (cdr chars) (cons (car chars) word) words)])))

;; A calls line is a label, which may hold spaces, then nanoseconds.
(define (label-and-number line)
  (let loop ([i (- (string-length line) 1)])
    (if (char=? (string-ref line i) #\space)
        (values (substring line 0 i) (string->number (substring line (+ i 1) (string-length line))))
        (loop (- i 1)))))

(define workloads
  (list
    (list "C, the same SQLite" (lambda (level) "build/bench/workload") #f)
    (list "Chez, statements" (lambda (level) (chez level "workload")) #t)
    (list "Chez, whole results" (lambda (level) (chez level "workload" "whole-results")) #t)))

(define checksums '("4000004000000" "250000250000.0" "22000000" "3500025500000"))

(define workload-samples (make-hashtable equal-hash equal?))
(define call-samples (make-hashtable equal-hash equal?))
(define call-order '())

(define (record! table key value)
  (hashtable-update! table key (lambda (samples) (cons value samples)) '()))

(define (run-round!)
  (for-each
    (lambda (w)
      (for-each
        (lambda (level)
          (let ([fields (words (car (lines-of ((cadr w) level))))])
            (unless (equal? (list-tail fields 3) checksums)
              (errorf 'bench "~a gave checksums ~s" (car w) (list-tail fields 3)))
            (do ([phase 0 (+ phase 1)]) ((= phase 3))
              (record! workload-samples (list (car w) level phase) (string->number (list-ref fields phase))))))
        (if (caddr w) '(2 3) '(c))))
    workloads)
  (for-each
    (lambda (level)
      (for-each
        (lambda (line)
          (let-values ([(label ns) (label-and-number line)])
            (unless (member label call-order) (set! call-order (append call-order (list label))))
            (record! call-samples (list label level) ns)))
        (lines-of (if (eq? level 'c) "build/bench/calls" (chez level "calls")))))
    '(2 3 c)))

(define (median-and-range samples)
  (let* ([v (list->vector (sort < samples))] [n (vector-length v)])
    (values (vector-ref v (quotient n 2)) (vector-ref v 0) (vector-ref v (- n 1)))))

(define (number->text x digits)
  (if (= digits 0)
      (number->string (exact (round x)))
      (format "~,vf" digits x)))

(define (cell table key digits)
  (let ([samples (hashtable-ref table key #f)])
    (if samples
        (let-values ([(median low high) (median-and-range samples)])
          (format "~a (~a-~a)" (number->text median digits) (number->text low digits)
            (number->text high digits)))
        "")))

(define (load-average)
  (if (file-exists? "/proc/loadavg")
      (car (words (call-with-input-file "/proc/loadavg" get-line)))
      "?"))

(let ([loads (let loop ([r 0] [loads '()])
               (if (= r rounds)
                   (reverse loads)
                   (let ([load (load-average)])
                     (run-round!)
                     (loop (+ r 1) (cons load loads)))))])
  (printf "~a rounds; load averages at their starts: ~{~a~^ ~}\n\n" rounds loads))

(printf "| Implementation | Insert, ms | Scan, ms | Lookup, ms |\n|---|---|---|---|\n")
(for-each
  (lambda (w)
    (for-each
      (lambda (level)
        (printf "| ~a~a | ~a | ~a | ~a |\n" (car w) (if (eq? level 'c) "" (format ", O~a" level))
          (cell workload-samples (list (car w) level 0) 0)
          (cell workload-samples (list (car w) level 1) 0)
          (cell workload-samples (list (car w) level 2) 0)))
      (if (caddr w) '(2 3) '(c))))
  workloads)

(printf "\n| Call | O2, ns | O3, ns | C, ns |\n|---|---|---|---|\n")
(for-each
  (lambda (label)
    (printf "| ~a | ~a | ~a | ~a |\n" label
      (cell call-samples (list label 2) 1) (cell call-samples (list label 3) 1) (cell call-samples (list label 'c) 1)))
  call-order)
