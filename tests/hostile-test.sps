(import (chezscheme) (test) (sqlite) (support))

(define long-query
  "WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c WHERE x < 3000000) SELECT count(*) FROM c")

(test "a close from another thread waits for the step that is running"
  (let* ([db (sqlite-open ":memory:")] [query (spawn (lambda () (sqlite-value db long-query)))])
    (sleep-milliseconds 50)
    (sqlite-close db)
    (check-equal? 3000000 (query))
    (check-raises assertion-violation? (sqlite-value db "SELECT 1"))))

(test "an interrupt and then a close end a running query at once"
  (let* ([db (sqlite-open ":memory:")]
         [query (spawn (lambda () (guard (c [(sqlite-interrupt-error? c) 'interrupted]) (sqlite-value db long-query))))])
    (sleep-milliseconds 50)
    (let ([start (now)])
      (sqlite-interrupt db)
      (sqlite-close db)
      (check (< (milliseconds-since start) 200)))
    (check-equal? 'interrupted (query))))

(test "a close between the rows of another thread's query fails that query's next step"
  (let* ([db (sqlite-open ":memory:")] [closed (make-condition)] [m (make-mutex)] [closed? #f])
    (sqlite-execute-script db "CREATE TABLE t(a); INSERT INTO t VALUES (1), (2), (3);")
    (let ([query (spawn
                   (lambda ()
                     (guard (c [(assertion-violation? c) 'refused])
                       (sqlite-for-each
                         (lambda (a)
                           (with-mutex m (let loop () (unless closed? (condition-wait closed m) (loop)))))
                         db "SELECT a FROM t"))))])
      (sleep-milliseconds 50)
      (sqlite-close db)
      (with-mutex m (set! closed? #t) (condition-broadcast closed))
      (check-equal? 'refused (query)))))

(test "a statement finalized by another thread between steps refuses the next"
  (let* ([db (sqlite-open ":memory:")] [s (sqlite-prepare db long-query)])
    (let ([step (spawn (lambda () (sqlite-step s)))])
      (sleep-milliseconds 50)
      (sqlite-finalize s)
      (check-equal? #t (step)))
    (check-raises assertion-violation? (sqlite-step s))
    (sqlite-close db)))

(test "a procedure SQLite called may interrupt its own query while another thread closes"
  (let* ([db (sqlite-open ":memory:")] [m (make-mutex)] [called (make-condition)] [called? #f])
    (sqlite-create-function! db "interrupt_after_close_starts" 0
      (lambda ()
        (with-mutex m (set! called? #t) (condition-broadcast called))
        (sleep-milliseconds 100)
        (sqlite-interrupt db)
        1))
    (let ([query (spawn (lambda ()
                          (guard (c [(sqlite-interrupt-error? c) 'interrupted])
                            (sqlite-value db
                              "WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c) SELECT count(*) FROM c WHERE x = interrupt_after_close_starts()"))))])
      (with-mutex m (let loop () (unless called? (condition-wait called m) (loop))))
      (sqlite-close db)
      (check-equal? 'interrupted (query)))))

(test "every procedure checks its arguments"
  (let ([db (sqlite-open ":memory:")])
    (for-each
      (lambda (thunk) (check-raises assertion-violation? (thunk)))
      (list (lambda () (sqlite-close 'db))
            (lambda () (sqlite-prepare db 'sql))
            (lambda () (sqlite-step "statement"))
            (lambda () (sqlite-finalize db))
            (lambda () (sqlite-rows 'db "SELECT 1"))
            (lambda () (sqlite-rows db 42))
            (lambda () (sqlite-fold 'proc 0 db "SELECT 1"))
            (lambda () (sqlite-for-each (lambda (x) x) db "SELECT 1" 'value))
            (lambda () (sqlite-interrupt 'db))
            (lambda () (sqlite-column-integer db 0))
            (lambda () (sqlite-blob-read db 0 1))
            (lambda () (sqlite-backup-step! db 1))
            (lambda () (sqlite-backup-step! (make-sqlite-backup db (sqlite-open ":memory:")) 'all))
            (lambda () (sqlite-call-with-transaction db 'thunk))
            (lambda () (sqlite-set-update-hook! 'db #f))))
    (sqlite-close db)))
