(import (chezscheme) (test) (sqlite) (support))

(define db (sqlite-open ":memory:"))

(test "limits are read and lowered"
  (check-equal? 1000000000 (sqlite-limit db (sqlite-limit-name length)))
  (check-equal? 32766 (sqlite-limit db (sqlite-limit-name variable-number)))
  (sqlite-set-limit! db (sqlite-limit-name sql-length) 20)
  (check-equal? 20 (sqlite-limit db (sqlite-limit-name sql-length)))
  (check-raises (sqlite-error-with-code? 18) (sqlite-value db "SELECT 1 + 1 + 1 + 1 + 1 + 1"))
  (sqlite-set-limit! db (sqlite-limit-name sql-length) 1000000000)
  (for-each
    (lambda (name) (check (fixnum? (sqlite-limit db name))))
    '(length sql-length column expr-depth compound-select vdbe-op function-arg attached
      like-pattern-length variable-number trigger-depth worker-threads parser-depth schema
      trigger-steps ctes)))

(test "a limit cannot be raised past SQLite's compiled maximum"
  (sqlite-set-limit! db (sqlite-limit-name attached) 1000)
  (check-equal? 10 (sqlite-limit db (sqlite-limit-name attached))))

(test "limit names and values are checked"
  (check-raises assertion-violation? (sqlite-limit db 'size))
  (check-raises assertion-violation? (sqlite-set-limit! db (sqlite-limit-name length) -1))
  (check-raises assertion-violation? (sqlite-set-limit! db (sqlite-limit-name length) (expt 2 31))))

(test "status counters give a current value and a highest, and reset"
  (sqlite-execute-script db "CREATE TABLE t(a); INSERT INTO t VALUES (1);")
  (sqlite-rows db "SELECT * FROM t")
  (let-values ([(current highest) (sqlite-status db (sqlite-status-name cache-used))])
    (check (> current 0)))
  (let-values ([(current highest) (sqlite-status db (sqlite-status-name cache-hit))])
    (check (> current 0)))
  (sqlite-reset-status! db (sqlite-status-name cache-hit))
  (let-values ([(current highest) (sqlite-status db (sqlite-status-name cache-hit))])
    (check-equal? 0 current))
  (for-each
    (lambda (name) (sqlite-status db name))
    '(lookaside-used cache-used schema-used statement-used lookaside-hit lookaside-miss-size
      lookaside-miss-full cache-hit cache-miss cache-write deferred-foreign-keys
      cache-used-shared cache-spill temporary-spill))
  (check-raises assertion-violation? (sqlite-status db 'memory)))

(sqlite-close db)
