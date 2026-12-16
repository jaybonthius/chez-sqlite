(import (chezscheme) (test) (sqlite) (support))

(define db (sqlite-open ":memory:"))
(sqlite-execute-script db "CREATE TABLE t(a, s); INSERT INTO t VALUES (1, 'b'), (2, 'A'), (3, 'c'), (NULL, NULL);")

(test "a scalar function receives SQL values and returns one"
  (sqlite-create-function! db "describe" 1
    (lambda (x)
      (cond
        [(not x) "null"]
        [(and (integer? x) (exact? x)) (format "integer ~a" x)]
        [(flonum? x) (format "real ~a" x)]
        [(string? x) (format "text ~a" x)]
        [else (format "blob ~a" (bytevector-length x))])))
  (check-equal? '#("null" "integer 7" "real 1.5" "text é" "blob 2")
    (sqlite-row db "SELECT describe(NULL), describe(7), describe(1.5), describe('é'), describe(x'0102')"))
  (sqlite-create-function! db "echo" 1 (lambda (x) x))
  (for-each
    (lambda (v) (check-equal? v (sqlite-value db "SELECT echo(?)" v)))
    (list #f 0 (- (expt 2 63)) (- (expt 2 63) 1) 2.5 "" "a\x0;b" #vu8() #vu8(1 2))))

(test "a function's arity is fixed, or any number with -1"
  (sqlite-create-function! db "total" -1 (lambda args (apply + args)))
  (check-equal? 0 (sqlite-value db "SELECT total()"))
  (check-equal? 6 (sqlite-value db "SELECT total(1, 2, 3)"))
  (sqlite-create-function! db "pair" 2 (lambda (a b) (+ (* 10 a) b)))
  (check-equal? 12 (sqlite-value db "SELECT pair(1, 2)"))
  (check-raises sqlite-error? (sqlite-value db "SELECT pair(1)"))
  (check-raises assertion-violation? (sqlite-create-function! db "bad" 128 (lambda args 0)))
  (check-raises assertion-violation? (sqlite-create-function! db "bad" -2 (lambda args 0))))

(test "a function registered again under its name and arity replaces the first"
  (sqlite-create-function! db "version_of" 0 (lambda () 1))
  (check-equal? 1 (sqlite-value db "SELECT version_of()" ))
  (sqlite-create-function! db "Version_Of" 0 (lambda () 2))
  (check-equal? 2 (sqlite-value db "SELECT version_of()")))

(test "names that differ in letters outside ASCII name different functions, as in SQLite"
  (sqlite-create-function! db "\xE4;" 0 (lambda () 1))
  (sqlite-create-function! db "\xC4;" 0 (lambda () 2))
  (full-collect)
  (check-equal? '#(1 2) (sqlite-row db "SELECT \xE4;(), \xC4;()")))

(test "a removed function is gone"
  (sqlite-create-function! db "gone" 0 (lambda () 1))
  (sqlite-remove-function! db "gone" 0)
  (check-raises sqlite-error? (sqlite-value db "SELECT gone()")))

(test "a function's condition reaches the caller of the query, and the connection stays usable"
  (sqlite-create-function! db "fail" 1 (lambda (x) (raise (list 'failed x))))
  (check-raises (lambda (c) (equal? c '(failed 5))) (sqlite-value db "SELECT fail(5)"))
  (check-raises error? (sqlite-value db "SELECT describe(1, 2)"))
  (sqlite-create-function! db "divide" 1 (lambda (x) (/ 1 x)))
  (check-raises assertion-violation? (sqlite-value db "SELECT divide(0)"))
  (check-equal? 1 (sqlite-value db "SELECT echo(1)")))

(test "a function returning what SQL cannot hold raises"
  (sqlite-create-function! db "wrong" 0 (lambda () 'symbol))
  (check-raises assertion-violation? (sqlite-value db "SELECT wrong()"))
  (sqlite-create-function! db "huge" 0 (lambda () (expt 2 64)))
  (check-raises assertion-violation? (sqlite-value db "SELECT huge()")))

(test "a function given text that is not UTF-8 raises"
  (check-raises sqlite-decoding-error? (sqlite-value db "SELECT echo(CAST(x'ff' AS TEXT))")))

(test "a continuation that would leave a function is refused, and the query fails"
  (let ([escapes 0])
    (sqlite-create-function! db "leave" 0 (lambda () (call/cc (lambda (k) (set! escapes (+ escapes 1)) (k 1)))))
    (check-equal? 1 (sqlite-value db "SELECT leave()"))
    (let ([c (call/cc
               (lambda (outside)
                 (sqlite-create-function! db "jump" 0 (lambda () (outside 'jumped)))
                 (guard (c [#t c]) (sqlite-value db "SELECT jump()"))))])
      (check (violation? c))
      (check (not (eq? c 'jumped))))
    (check-equal? 1 (sqlite-value db "SELECT echo(1)"))))

(test "an engine whose ticks run out inside a function finishes the function"
  (sqlite-create-function! db "busy" 0
    (lambda () (let loop ([i 0] [n 0]) (if (fx= i 100000) n (loop (fx+ i 1) (+ n i))))))
  (let loop ([e (make-engine (lambda () (sqlite-value db "SELECT busy()")))] [n 0])
    (e 100
       (lambda (ticks v) (check-equal? (/ (* 99999 100000) 2) v))
       (lambda (e) (loop e (+ n 1))))))

(test "a function may run queries on its own connection"
  (sqlite-create-function! db "count_above" 1
    (lambda (x) (sqlite-value db "SELECT count(*) FROM t WHERE a > ?" x)))
  (check-equal? '(#(1 2) #(2 1) #(3 0))
    (sqlite-rows db "SELECT a, count_above(a) FROM t WHERE a IS NOT NULL ORDER BY a")))

(test "a function may not close its connection or touch the statement running it"
  (define (poke-with thunk)
    (sqlite-create-function! db "poke" 1 (lambda (x) (thunk) x)))
  (poke-with void)
  (let ([s (sqlite-prepare db "SELECT poke(a) FROM t WHERE a = 1")])
    (for-each
      (lambda (thunk)
        (poke-with thunk)
        (check-raises assertion-violation? (sqlite-step s))
        (sqlite-reset! s))
      (list (lambda () (sqlite-close db))
            (lambda () (sqlite-finalize s))
            (lambda () (sqlite-reset! s))
            (lambda () (sqlite-step s))
            (lambda () (sqlite-bind! s))
            (lambda () (sqlite-column-integer s 0))))
    (poke-with void)
    (check (sqlite-step s))
    (sqlite-finalize s))
  (check-equal? 1 (sqlite-value db "SELECT 1")))

(test "an aggregate folds each group from its initial state"
  (sqlite-create-aggregate! db "product" 1 1 (lambda (acc x) (if x (* acc x) acc)) (lambda (acc) acc))
  (check-equal? 6 (sqlite-value db "SELECT product(a) FROM t"))
  (check-equal? 1 (sqlite-value db "SELECT product(a) FROM t WHERE a > 10"))
  (check-equal? '(#(0 2) #(1 3))
    (sqlite-rows db "SELECT a % 2, product(a) FROM t WHERE a IS NOT NULL GROUP BY a % 2 ORDER BY 1"))
  (sqlite-create-aggregate! db "gather" -1 '()
    (lambda (acc . xs) (append acc xs))
    (lambda (acc) (format "~s" acc)))
  (check-equal? "(1 \"b\" 2 \"A\" 3 \"c\" #f #f)" (sqlite-value db "SELECT gather(a, s) FROM t")))

(test "an aggregate's raise in a step or at the end reaches the caller"
  (sqlite-create-aggregate! db "fail_step" 1 0 (lambda (acc x) (raise 'step)) (lambda (acc) acc))
  (check-raises (lambda (c) (eq? c 'step)) (sqlite-value db "SELECT fail_step(a) FROM t"))
  (sqlite-create-aggregate! db "fail_final" 1 0 (lambda (acc x) acc) (lambda (acc) (raise 'final)))
  (check-raises (lambda (c) (eq? c 'final)) (sqlite-value db "SELECT fail_final(a) FROM t"))
  (check-equal? 6 (sqlite-value db "SELECT product(a) FROM t")))

(test "a statement reset in the middle of an aggregate leaves no state behind"
  (let ([finals 0])
    (sqlite-create-aggregate! db "counted" 1 0 (lambda (acc x) (+ acc 1))
      (lambda (acc) (set! finals (+ finals 1)) acc))
    (let ([s (sqlite-prepare db "SELECT a, counted(a) FROM t GROUP BY a")])
      (check (sqlite-step s))
      (sqlite-reset! s)
      (sqlite-finalize s))
    (check-equal? 4 (sqlite-value db "SELECT counted(1) FROM t"))))

(test "a collation orders text by the procedure's comparison"
  (sqlite-create-collation! db "nocase-reversed"
    (lambda (a b)
      (let ([a (string-foldcase a)] [b (string-foldcase b)])
        (cond [(string<? a b) 1] [(string>? a b) -1] [else 0]))))
  (check-equal? '(#("c") #("b") #("A"))
    (sqlite-rows db "SELECT s FROM t WHERE s IS NOT NULL ORDER BY s COLLATE \"nocase-reversed\""))
  (check-equal? 1 (sqlite-value db "SELECT 'abc' = 'ABC' COLLATE \"nocase-reversed\""))
  (sqlite-remove-collation! db "nocase-reversed")
  (check-raises sqlite-error? (sqlite-rows db "SELECT s FROM t ORDER BY s COLLATE \"nocase-reversed\"")))

(test "a collation that raises compares equal and its condition reaches the caller"
  (sqlite-create-collation! db "broken" (lambda (a b) (raise 'collation)))
  (check-raises (lambda (c) (eq? c 'collation)) (sqlite-rows db "SELECT s FROM t ORDER BY s COLLATE broken"))
  (sqlite-create-collation! db "wrong" (lambda (a b) 'less))
  (check-raises assertion-violation? (sqlite-rows db "SELECT s FROM t ORDER BY s COLLATE wrong"))
  (check-equal? 4 (sqlite-value db "SELECT count(*) FROM t")))

(test "a collation may not use its connection"
  (sqlite-create-collation! db "nosy" (lambda (a b) (sqlite-value db "SELECT 1") 0))
  (check-raises assertion-violation? (sqlite-rows db "SELECT s FROM t ORDER BY s COLLATE nosy")))

(test "function options are checked"
  (sqlite-create-function! db "pure" 1 (lambda (x) x) (sqlite-function-options deterministic innocuous))
  (sqlite-create-function! db "direct" 1 (lambda (x) x) (sqlite-function-options direct-only))
  (check-equal? 3 (sqlite-value db "SELECT pure(3)"))
  (check-raises sqlite-error?
    (sqlite-execute-script db "CREATE VIEW v AS SELECT direct(1) AS d; SELECT * FROM v;"))
  (check-raises assertion-violation? (sqlite-create-function! db "x" 1 (lambda (x) x) '(deterministic))))

(test "names and procedures are checked"
  (check-raises assertion-violation? (sqlite-create-function! db 'name 1 (lambda (x) x)))
  (check-raises assertion-violation? (sqlite-create-function! db "a\x0;b" 1 (lambda (x) x)))
  (check-raises assertion-violation? (sqlite-create-function! db "f" 1 "not a procedure"))
  (check-raises sqlite-error? (sqlite-create-function! db (make-string 256 #\f) 1 (lambda (x) x)))
  (check-raises assertion-violation? (sqlite-create-collation! db "c" 'compare)))

(sqlite-close db)
