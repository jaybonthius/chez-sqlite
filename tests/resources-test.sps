(import (chezscheme) (test) (sqlite) (support))

(define (drain!)
  (full-collect)
  (sqlite-close (sqlite-open ":memory:")))

(test "a connection closes with statements still open, which then refuse use but finalize"
  (let* ([db (sqlite-open ":memory:")]
         [s (sqlite-prepare db "SELECT 1")]
         [t (sqlite-prepare db "SELECT 2")])
    (check (sqlite-step t))
    (sqlite-close db)
    (check-raises assertion-violation? (sqlite-step s))
    (check-raises assertion-violation? (sqlite-column-integer t 0))
    (check-raises assertion-violation? (sqlite-bind! s))
    (sqlite-finalize s)
    (sqlite-finalize t)
    (sqlite-finalize t)))

(test "a finalized statement refuses use"
  (let* ([db (sqlite-open ":memory:")] [s (sqlite-prepare db "SELECT ?")])
    (sqlite-finalize s)
    (for-each
      (lambda (thunk) (check-raises assertion-violation? (thunk)))
      (list (lambda () (sqlite-step s)) (lambda () (sqlite-bind! s 1)) (lambda () (sqlite-reset! s))
            (lambda () (sqlite-column-count s)) (lambda () (sqlite-rows db s 1))))
    (sqlite-close db)))

(test "a statement runs only on its own connection"
  (let* ([a (sqlite-open ":memory:")] [b (sqlite-open ":memory:")] [s (sqlite-prepare a "SELECT 1")])
    (check-raises assertion-violation? (sqlite-rows b s))
    (check-raises assertion-violation? (sqlite-value b s))
    (check-equal? 1 (sqlite-value a s))
    (sqlite-close a)
    (sqlite-close b)))

(test "a lost connection is closed, releasing its locks"
  (let ([path (scratch-file "resources-lost.db")])
    (let ([db (sqlite-open path)])
      (sqlite-execute db "CREATE TABLE t(a)")
      (sqlite-begin db (sqlite-transaction-mode immediate))
      (sqlite-execute db "INSERT INTO t VALUES (1)"))
    (let ([other (sqlite-open path)])
      (sqlite-set-busy-timeout! other 0)
      (check-raises sqlite-busy-error? (sqlite-execute other "INSERT INTO t VALUES (2)"))
      (drain!)
      (sqlite-execute other "INSERT INTO t VALUES (2)")
      (check-equal? '(#(2)) (sqlite-rows other "SELECT a FROM t"))
      (sqlite-close other))))

(test "a lost statement in the middle of its rows is finalized, ending its read"
  (let* ([path (scratch-file "resources-reader.db")] [db (sqlite-open path)] [writer (sqlite-open path)])
    (sqlite-execute-script db "CREATE TABLE t(a); INSERT INTO t VALUES (1), (2);")
    (let ([s (sqlite-prepare db "SELECT a FROM t")])
      (check (sqlite-step s)))
    (sqlite-set-busy-timeout! writer 0)
    (check-raises sqlite-busy-error? (sqlite-execute writer "INSERT INTO t VALUES (3)"))
    (drain!)
    (sqlite-execute writer "INSERT INTO t VALUES (3)")
    (sqlite-close writer)
    (sqlite-close db)))

(test "a query whose procedure raises gives its statement back, ending its read"
  (let* ([path (scratch-file "resources-raise.db")] [db (sqlite-open path)] [writer (sqlite-open path)])
    (sqlite-execute-script db "CREATE TABLE t(a); INSERT INTO t VALUES (1), (2);")
    (sqlite-set-busy-timeout! writer 0)
    (check-raises (lambda (c) (eq? c 'stop))
      (sqlite-for-each (lambda (a) (raise 'stop)) db "SELECT a FROM t"))
    (sqlite-execute writer "INSERT INTO t VALUES (3)")
    (check-equal? 3 (sqlite-fold (lambda (n a) (+ n 1)) 0 db "SELECT a FROM t"))
    (sqlite-close writer)
    (sqlite-close db)))

(test "a continuation that leaves a query's procedure leaves its statement to be released once lost"
  (let* ([path (scratch-file "resources-escape.db")] [db (sqlite-open path)] [writer (sqlite-open path)])
    (define (statement-memory)
      (let-values ([(current highest) (sqlite-status db (sqlite-status-name statement-used))]) current))
    (sqlite-execute-script db "CREATE TABLE t(a); INSERT INTO t VALUES (1), (2);")
    (sqlite-set-busy-timeout! writer 0)
    (check-equal? 1 (call/cc (lambda (k) (sqlite-for-each (lambda (a) (k a)) db "SELECT a FROM t"))))
    (check-raises sqlite-busy-error? (sqlite-execute writer "INSERT INTO t VALUES (3)"))
    (drain!)
    (sqlite-execute writer "INSERT INTO t VALUES (3)")
    (let ([before (statement-memory)])
      (check-equal? 3 (sqlite-fold (lambda (n a) (+ n 1)) 0 db "SELECT a FROM t"))
      (check (> (statement-memory) before)))
    (sqlite-close writer)
    (sqlite-close db)))

(test "a query run from inside another's procedure, on the same SQL, has a statement of its own"
  (let ([db (sqlite-open ":memory:")])
    (sqlite-execute-script db "CREATE TABLE t(a); INSERT INTO t VALUES (1), (2), (3);")
    (check-equal? 21
      (sqlite-fold
        (lambda (n a) (+ n (sqlite-fold (lambda (m b) (+ m 1 (* 0 b))) 0 db "SELECT a FROM t") (* 2 a)))
        0 db "SELECT a FROM t"))
    (sqlite-close db)))

(test "the statement cache keeps the most recently used statements and finalizes the rest"
  (let ([db (sqlite-open ":memory:")])
    (define (statement-memory) (let-values ([(current highest) (sqlite-status db (sqlite-status-name statement-used))]) current))
    (sqlite-value db "SELECT 0")
    (let ([one (statement-memory)])
      (do ([i 1 (fx+ i 1)]) ((fx= i 100)) (sqlite-value db (format "SELECT ~a" i)))
      (let ([hundred (statement-memory)])
        (do ([i 100 (fx+ i 1)]) ((fx= i 1000)) (sqlite-value db (format "SELECT ~a" i)))
        (check (<= (statement-memory) (+ hundred (* 2 one))))))
    (sqlite-close db)
    (sqlite-close db)))
