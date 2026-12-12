(import (chezscheme) (test) (sqlite) (support))

(define long-query
  "WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c) SELECT count(*) FROM c")

(test "an interrupt ends a running query from another thread"
  (let* ([db (sqlite-open ":memory:")]
         [ended #f]
         [wait (spawn (lambda ()
                        (guard (c [(sqlite-interrupt-error? c) (set! ended (now)) c])
                          (sqlite-value db long-query))))])
    (sleep-milliseconds 100)
    (let ([start (now)])
      (sqlite-interrupt db)
      (let ([c (wait)])
        (check (sqlite-interrupt-error? c))
        (check-equal? 9 (sqlite-error-code c))
        (check-equal? "interrupted" (condition-message c))
        (check (< (milliseconds-since start) 200))))
    (check-equal? 1 (sqlite-value db "SELECT 1"))
    (sqlite-close db)))

(test "an interrupt ends a wait for another connection's lock"
  (let* ([path (scratch-file "interrupt-lock.db")]
         [holder (sqlite-open path)]
         [waiter (sqlite-open path)])
    (sqlite-execute holder "CREATE TABLE t(a)")
    (sqlite-begin holder (sqlite-transaction-mode immediate))
    (sqlite-set-busy-timeout! waiter 10000)
    (let ([wait (spawn (lambda ()
                         (guard (c [(sqlite-error? c) c])
                           (sqlite-begin waiter (sqlite-transaction-mode immediate)))))])
      (sleep-milliseconds 100)
      (let ([start (now)])
        (sqlite-interrupt waiter)
        (let ([c (wait)])
          (check (sqlite-interrupt-error? c))
          (check (< (milliseconds-since start) 200)))))
    (check (sqlite-autocommit? waiter))
    (sqlite-rollback holder)
    (sqlite-begin waiter (sqlite-transaction-mode immediate))
    (sqlite-rollback waiter)
    (sqlite-close waiter)
    (sqlite-close holder)))

(test "an interrupt with nothing running is forgotten"
  (let ([db (sqlite-open ":memory:")])
    (sqlite-interrupt db)
    (check-equal? 1 (sqlite-value db "SELECT 1"))
    (sqlite-close db)))

(test "an interrupted write inside a transaction rolls the transaction back"
  (let* ([db (sqlite-open ":memory:")])
    (sqlite-execute db "CREATE TABLE t(a)")
    (let ([wait (spawn (lambda ()
                         (guard (c [(sqlite-error? c) c])
                           (sqlite-call-with-transaction db
                             (lambda ()
                               (sqlite-execute db "INSERT INTO t VALUES (0)")
                               (sqlite-execute db
                                 "INSERT INTO t WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c) SELECT x FROM c"))))))])
      (sleep-milliseconds 100)
      (sqlite-interrupt db)
      (check (sqlite-interrupt-error? (wait))))
    (check (sqlite-autocommit? db))
    (check-equal? 0 (sqlite-value db "SELECT count(*) FROM t"))
    (sqlite-close db)))

(test "interrupts racing a close neither crash nor raise"
  (do ([i 0 (fx+ i 1)]) ((fx= i 200))
    (let* ([db (sqlite-open ":memory:")]
           [stop? #f]
           [wait (spawn (lambda () (let loop () (sqlite-interrupt db) (unless stop? (loop)))))])
      (guard (c [(sqlite-interrupt-error? c) #t]) (sqlite-value db "SELECT 1"))
      (sqlite-close db)
      (sqlite-interrupt db)
      (set! stop? #t)
      (wait))))
