(import (chezscheme) (sqlite))

(define (now)
  (let ([t (current-time 'time-monotonic)])
    (+ (* 1e9 (time-second t)) (time-nanosecond t))))

(define sink #f)

(define-syntax per-call
  (syntax-rules ()
    [(_ label count body) (per-call label count 1 body)]
    [(_ label count calls-per-body body)
     (begin
       (collect (collect-maximum-generation))
       (let ([t0 (now)])
         (do ([k 0 (fx+ k 1)]) ((fx= k count)) (set! sink body))
         (printf "~a ~,1f\n" label (/ (- (now) t0) (* count calls-per-body)))))]))

(define m 5000000)
(define db (sqlite-open ":memory:"))
(sqlite-execute-script db "
  CREATE TABLE t(i INTEGER, x REAL, s TEXT, u TEXT, l TEXT, b BLOB);
  INSERT INTO t VALUES (42, 0.5, 'entry-0042 lorem ipsum', 'entrée-0042 café ☕', printf('%.*c', 1000, 'x'), zeroblob(21));
  CREATE TABLE r(x);
  WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c WHERE x < 1000) INSERT INTO r SELECT x FROM c;")
(define row (sqlite-prepare db "SELECT i, x, s, u, l, b FROM t"))
(sqlite-step row)
(define one (sqlite-prepare db "SELECT 1"))
(define parameter (sqlite-prepare db "SELECT ?1"))
(define text "entry-0042 lorem ipsum")
(sqlite-create-function! db "identity" 1 (lambda (x) x))

(per-call "empty loop" m (void))
(per-call "sqlite-column-integer" m (sqlite-column-integer row 0))
(per-call "sqlite-column-real" m (sqlite-column-real row 1))
(per-call "sqlite-column-type" m (sqlite-column-type row 0))
(per-call "sqlite-column-ref, integer" m (sqlite-column-ref row 0))
(per-call "sqlite-column-text, 21 ASCII bytes" m (sqlite-column-text row 2))
(per-call "sqlite-column-text, 24 bytes not ASCII" m (sqlite-column-text row 3))
(per-call "sqlite-column-text, 1,000 bytes" (quotient m 10) (sqlite-column-text row 4))
(per-call "sqlite-column-blob, 21 bytes" m (sqlite-column-blob row 5))
(per-call "sqlite-bind!, one integer" m (sqlite-bind! parameter 7))
(per-call "sqlite-bind!, one 21-character string" m (sqlite-bind! parameter text))
(per-call "sqlite-step and sqlite-reset!, SELECT 1" m (begin (sqlite-step one) (sqlite-reset! one)))
(per-call "sqlite-value, SELECT 1" m (sqlite-value db "SELECT 1"))
(per-call "sqlite-value, SELECT ?1 with an integer" m (sqlite-value db "SELECT ?1" 42))
(per-call "sqlite-row, SELECT of 6 columns" m (sqlite-row db "SELECT i, x, s, u, NULL, b FROM t"))
(per-call "sqlite-prepare and sqlite-finalize, SELECT 1" (quotient m 10)
  (sqlite-finalize (sqlite-prepare db "SELECT 1")))
(let ([texts (make-vector (quotient m 25))] [next 0])
  (do ([i 0 (fx+ i 1)]) ((fx= i (vector-length texts)))
    (vector-set! texts i (format "SELECT ~a" i)))
  (per-call "sqlite-value, SELECT of a constant not in the cache" (vector-length texts)
    (let ([text (vector-ref texts next)])
      (set! next (fx+ next 1))
      (sqlite-value db text))))
(per-call "a Scheme function called from SQL, per row" (quotient m 1000) 1000
  (sqlite-value db "SELECT sum(identity(x)) FROM r"))
(per-call "the same query calling SQL's abs, per row" (quotient m 1000) 1000
  (sqlite-value db "SELECT sum(abs(x)) FROM r"))
(sqlite-close db)
