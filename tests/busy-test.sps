(import (chezscheme) (test) (sqlite) (support))

(define path (scratch-file "busy.db"))
(define holder (sqlite-open path))
(define waiter (sqlite-open path))
(sqlite-execute holder "CREATE TABLE t(a)")

(test "a wait for a lock lasts the busy timeout, then fails as busy"
  (sqlite-begin holder (sqlite-transaction-mode immediate))
  (sqlite-set-busy-timeout! waiter 300)
  (let* ([start (now)]
         [c (guard (c [(sqlite-error? c) c]) (sqlite-execute waiter "INSERT INTO t VALUES (1)"))])
    (check (sqlite-busy-error? c))
    (check-equal? 5 (sqlite-error-code c))
    (check (<= 290 (milliseconds-since start) 2000)))
  (sqlite-rollback holder))

(test "with no timeout a lock held elsewhere fails at once"
  (sqlite-begin holder (sqlite-transaction-mode immediate))
  (sqlite-set-busy-timeout! waiter 0)
  (let ([start (now)])
    (check-raises sqlite-busy-error? (sqlite-execute waiter "INSERT INTO t VALUES (1)"))
    (check (< (milliseconds-since start) 100)))
  (sqlite-rollback holder))

(test "a lock released during the wait is taken"
  (sqlite-begin holder (sqlite-transaction-mode immediate))
  (sqlite-set-busy-timeout! waiter 5000)
  (let ([release (spawn (lambda () (sleep-milliseconds 200) (sqlite-rollback holder)))]
        [start (now)])
    (sqlite-execute waiter "INSERT INTO t VALUES (1)")
    (check (<= 150 (milliseconds-since start) 2000))
    (release))
  (check-equal? 1 (sqlite-value holder "SELECT count(*) FROM t")))

(test "the default timeout waits for a lock held briefly"
  (let ([fresh (sqlite-open path)])
    (sqlite-begin holder (sqlite-transaction-mode immediate))
    (let ([release (spawn (lambda () (sleep-milliseconds 300) (sqlite-rollback holder)))])
      (sqlite-execute fresh "INSERT INTO t VALUES (2)")
      (release))
    (sqlite-close fresh)))

(test "a busy timeout is a non-negative number of milliseconds"
  (check-raises assertion-violation? (sqlite-set-busy-timeout! waiter -1))
  (check-raises assertion-violation? (sqlite-set-busy-timeout! waiter 1.5)))

(sqlite-close waiter)
(sqlite-close holder)
