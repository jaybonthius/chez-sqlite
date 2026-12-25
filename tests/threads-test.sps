(import (chezscheme) (test) (sqlite) (support))

(define long-query
  "WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c WHERE x < 5000000) SELECT count(*) FROM c")

;; A collection waits for every running thread, so a call that holds
;; collections up lets hardly any finish before it returns. The bytevector
;; is written to because the compiler drops an allocation nothing uses.
(define (collections-during thunk)
  (let* ([done? #f] [before (collections)]
         [wait (spawn (lambda () (let ([r (thunk)]) (set! done? #t) r)))])
    (let loop ()
      (if done?
          (let ([count (- (collections) before)]) (wait) count)
          (begin (bytevector-u8-set! (make-bytevector 1000000) 0 1) (loop))))))

(test "threads may share one connection"
  (let ([db (sqlite-open ":memory:")])
    (sqlite-execute db "CREATE TABLE t(thread, i)")
    (let ([waits (map (lambda (k)
                        (spawn (lambda ()
                                 (do ([i 0 (fx+ i 1)]) ((fx= i 2000))
                                   (sqlite-execute db "INSERT INTO t VALUES (?, ?)" k i)
                                   (sqlite-value db "SELECT count(*) FROM t WHERE thread = ?" k))
                                 (sqlite-fold (lambda (n i) (+ n i)) 0 db "SELECT i FROM t WHERE thread = ?" k))))
                      '(0 1 2 3))])
      (check-equal? (make-list 4 (/ (* 1999 2000) 2)) (map (lambda (w) (w)) waits)))
    (check-equal? 8000 (sqlite-value db "SELECT count(*) FROM t"))
    (sqlite-close db)))

(test "threads may share one statement, one step at a time"
  (let* ([db (sqlite-open ":memory:")]
         [s (sqlite-prepare db "WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c WHERE x < 100000) SELECT x FROM c")]
         [counts (map (lambda (k)
                        (spawn (lambda ()
                                 (let loop ([n 0])
                                   (if (guard (c [(assertion-violation? c) #t]) (sqlite-step s))
                                       (begin
                                         (guard (c [(assertion-violation? c) #f]) (sqlite-column-text s 0))
                                         (loop (+ n 1)))
                                       n)))))
                      '(0 1 2 3))])
    (check (> (apply + (map (lambda (w) (w)) counts)) 0))
    (sqlite-finalize s)
    (sqlite-close db)))

(test "other threads collect while a query runs"
  (let ([db (sqlite-open ":memory:")])
    (check (> (collections-during (lambda () (sqlite-value db long-query))) 5))
    (sqlite-close db)))

(test "other threads collect while a thread waits for a connection a query holds"
  (let ([db (sqlite-open ":memory:")])
    (let ([query (spawn (lambda () (sqlite-value db long-query)))])
      (sleep-milliseconds 50)
      (check (> (collections-during (lambda () (sqlite-changes db) (sqlite-value db "SELECT 1"))) 5))
      (query))
    (sqlite-close db)))

(test "other threads collect while a thread waits for a lock"
  (let* ([path (scratch-file "threads-lock.db")] [holder (sqlite-open path)] [waiter (sqlite-open path)])
    (sqlite-execute holder "CREATE TABLE t(a)")
    (sqlite-begin holder (sqlite-transaction-mode immediate))
    (sqlite-set-busy-timeout! waiter 1000)
    (check (> (collections-during
                (lambda () (guard (c [(sqlite-busy-error? c) #t]) (sqlite-execute waiter "INSERT INTO t VALUES (1)"))))
              5))
    (sqlite-rollback holder)
    (sqlite-close waiter)
    (sqlite-close holder)))

(test "other threads collect while the last statement of a closed connection is finalized"
  (let* ([path (scratch-file "threads-zombie.db")] [db (sqlite-open path)])
    (sqlite-value db "PRAGMA journal_mode = WAL")
    (sqlite-execute db "PRAGMA wal_autocheckpoint = 0")
    (sqlite-execute db "CREATE TABLE t(b)")
    (do ([i 0 (fx+ i 1)]) ((fx= i 64)) (sqlite-execute db "INSERT INTO t VALUES (randomblob(1048576))"))
    (let ([s (sqlite-prepare db "SELECT 1")])
      (sqlite-close db)
      (check (> (collections-during (lambda () (sqlite-finalize s))) 5)))
    (check (not (file-exists? (string-append path "-wal"))))
    (delete-file path)))

(test "statements made in one thread and lost are finalized from another"
  (let ([db (sqlite-open ":memory:")])
    (define (statement-memory) (let-values ([(current highest) (sqlite-status db (sqlite-status-name statement-used))]) current))
    (let ([before (statement-memory)])
      ((spawn (lambda ()
                (do ([i 0 (fx+ i 1)]) ((fx= i 100))
                  (let ([s (sqlite-prepare db (format "SELECT ~a" i))])
                    (sqlite-step s))))))
      (check (> (statement-memory) before))
      (full-collect)
      (sqlite-close (sqlite-open ":memory:"))
      (check-equal? before (statement-memory)))
    (sqlite-close db)))
