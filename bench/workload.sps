(import (chezscheme) (sqlite))

(define n 1000000)

(define names
  (let ([v (make-vector 1000)])
    (do ([k 0 (fx+ k 1)]) ((fx= k 1000) v)
      (vector-set! v k (format "entry-~4,'0d lorem ipsum" k)))))

(define (now)
  (let ([t (current-time 'time-monotonic)])
    (+ (* 1e3 (time-second t)) (/ (time-nanosecond t) 1e6))))

(define (key i) (fx+ (fxmod (fx* i 7919) n) 1))

(define (statements db)
  (let ([insert (sqlite-prepare db "INSERT INTO t VALUES (?1, ?2, ?3, ?4)")]
        [scan (sqlite-prepare db "SELECT id, n, x, s FROM t")]
        [lookup (sqlite-prepare db "SELECT n, s FROM t WHERE id = ?1")])
    (values
      (lambda ()
        (sqlite-call-with-transaction db
          (lambda ()
            (do ([i 1 (fx+ i 1)]) ((fx> i n))
              (sqlite-bind! insert i (fx* i 7) (fl* (fixnum->flonum i) 0.5) (vector-ref names (fxmod i 1000)))
              (sqlite-step insert)))))
      (lambda ()
        (let loop ([sum 0] [xs 0.0] [chars 0])
          (if (sqlite-step scan)
              (loop (+ sum (sqlite-column-integer scan 0) (sqlite-column-integer scan 1))
                    (fl+ xs (sqlite-column-real scan 2))
                    (fx+ chars (string-length (sqlite-column-text scan 3))))
              (values sum xs chars))))
      (lambda ()
        (let loop ([i 0] [sum 0])
          (if (fx= i n)
              sum
              (begin
                (sqlite-bind! lookup (key i))
                (loop (fx+ i 1)
                      (if (sqlite-step lookup)
                          (+ sum (sqlite-column-integer lookup 0) (string-length (sqlite-column-text lookup 1)))
                          sum)))))))))

(define (whole-results db)
  (values
    (lambda ()
      (sqlite-call-with-transaction db
        (lambda ()
          (do ([i 1 (fx+ i 1)]) ((fx> i n))
            (sqlite-execute db "INSERT INTO t VALUES (?1, ?2, ?3, ?4)"
              i (fx* i 7) (fl* (fixnum->flonum i) 0.5) (vector-ref names (fxmod i 1000)))))))
    (lambda ()
      (let ([totals (sqlite-fold
                      (lambda (totals id k x s)
                        (vector (+ (vector-ref totals 0) id k) (fl+ (vector-ref totals 1) x)
                                (fx+ (vector-ref totals 2) (string-length s))))
                      (vector 0 0.0 0) db "SELECT id, n, x, s FROM t")])
        (values (vector-ref totals 0) (vector-ref totals 1) (vector-ref totals 2))))
    (lambda ()
      (let loop ([i 0] [sum 0])
        (if (fx= i n)
            sum
            (loop (fx+ i 1)
                  (let ([row (sqlite-row db "SELECT n, s FROM t WHERE id = ?1" (key i))])
                    (if row (+ sum (vector-ref row 0) (string-length (vector-ref row 1))) sum))))))))

(define db (sqlite-open ":memory:"))
(sqlite-execute db "CREATE TABLE t(id INTEGER PRIMARY KEY, n INTEGER NOT NULL, x REAL NOT NULL, s TEXT NOT NULL)")
(let-values ([(insert! scan lookup)
              (if (equal? (command-line-arguments) '("whole-results")) (whole-results db) (statements db))])
  (collect (collect-maximum-generation))
  (let ([t0 (now)])
    (insert!)
    (let ([t1 (now)])
      (let-values ([(sum xs chars) (scan)])
        (let* ([t2 (now)] [lookups (lookup)] [t3 (now)])
          (printf "~,1f ~,1f ~,1f ~a ~,1f ~a ~a\n" (- t1 t0) (- t2 t1) (- t3 t2) sum xs chars lookups))))))
(sqlite-close db)
