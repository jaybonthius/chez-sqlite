(import (chezscheme) (test) (sqlite) (support))

(define db (sqlite-open ":memory:"))
(sqlite-execute db "CREATE TABLE t(a UNIQUE)")

(define (values-in-t) (map (lambda (row) (vector-ref row 0)) (sqlite-rows db "SELECT a FROM t ORDER BY a")))
(define (clear!) (sqlite-execute db "DELETE FROM t"))

(test "a transaction commits when its thunk returns, giving the thunk's values"
  (clear!)
  (let-values ([(a b) (sqlite-call-with-transaction db
                        (lambda ()
                          (check (not (sqlite-autocommit? db)))
                          (sqlite-execute db "INSERT INTO t VALUES (1)")
                          (values 'x 'y)))])
    (check-equal? '(x y) (list a b)))
  (check (sqlite-autocommit? db))
  (check-equal? '(1) (values-in-t)))

(test "a raised condition rolls the transaction back and is raised again"
  (clear!)
  (let ([c (guard (c [#t c])
             (sqlite-call-with-transaction db
               (lambda ()
                 (sqlite-execute db "INSERT INTO t VALUES (1)")
                 (raise 'stop))))])
    (check-equal? 'stop c))
  (check (sqlite-autocommit? db))
  (check-equal? '() (values-in-t)))

(test "a warning raised continuably passes through without a rollback"
  (clear!)
  (sqlite-call-with-transaction db
    (lambda ()
      (sqlite-execute db "INSERT INTO t VALUES (1)")
      (with-exception-handler
        (lambda (c) 'carry-on)
        (lambda () (warning 'test "only a warning")))
      (sqlite-execute db "INSERT INTO t VALUES (2)")))
  (check-equal? '(1 2) (values-in-t)))

(test "a warning that a guard outside catches rolls the transaction back"
  (clear!)
  (check-equal? 'caught
    (guard (c [(warning? c) 'caught])
      (sqlite-call-with-transaction db
        (lambda ()
          (sqlite-execute db "INSERT INTO t VALUES (1)")
          (warning 'import "row 1 looks odd")
          (sqlite-execute db "INSERT INTO t VALUES (2)")))))
  (check (sqlite-autocommit? db))
  (check-equal? '() (values-in-t))
  (sqlite-call-with-transaction db (lambda () (sqlite-execute db "INSERT INTO t VALUES (3)")))
  (check (sqlite-autocommit? db))
  (check-equal? '(3) (values-in-t)))

(test "a warning that reaches the transaction through a guard that does not catch it rolls back"
  (clear!)
  (check-equal? 'non-continuable
    (guard (c [(non-continuable-violation? c) 'non-continuable])
      (with-exception-handler
        (lambda (c) (if (warning? c) 'ignored (raise-continuable c)))
        (lambda ()
          (guard (c [(sqlite-error? c) 'sqlite])
            (sqlite-call-with-transaction db
              (lambda ()
                (sqlite-execute db "INSERT INTO t VALUES (1)")
                (warning 'import "row 1 looks odd")
                (sqlite-execute db "INSERT INTO t VALUES (2)")
                'thunk-returned)))))))
  (check (sqlite-autocommit? db))
  (check-equal? '() (values-in-t)))

(test "a nested transaction is a savepoint: its rollback leaves the outer one open"
  (clear!)
  (sqlite-call-with-transaction db
    (lambda ()
      (sqlite-execute db "INSERT INTO t VALUES (1)")
      (guard (c [(eq? c 'inner) #t])
        (sqlite-call-with-transaction db
          (lambda ()
            (sqlite-execute db "INSERT INTO t VALUES (2)")
            (raise 'inner))))
      (check (not (sqlite-autocommit? db)))
      (sqlite-call-with-transaction db
        (lambda () (sqlite-execute db "INSERT INTO t VALUES (3)")))
      (check (not (sqlite-autocommit? db)))))
  (check-equal? '(1 3) (values-in-t)))

(test "a raise through nested transactions rolls back all of them"
  (clear!)
  (guard (c [(eq? c 'outer) #t])
    (sqlite-call-with-transaction db
      (lambda ()
        (sqlite-execute db "INSERT INTO t VALUES (1)")
        (sqlite-call-with-transaction db
          (lambda ()
            (sqlite-execute db "INSERT INTO t VALUES (2)")
            (raise 'outer))))))
  (check (sqlite-autocommit? db))
  (check-equal? '() (values-in-t)))

(test "when SQLite has rolled back by itself, the raise is passed on and nothing more is undone"
  (clear!)
  (sqlite-execute db "INSERT INTO t VALUES (1)")
  (let ([c (guard (c [(sqlite-error? c) c])
             (sqlite-call-with-transaction db
               (lambda ()
                 (sqlite-execute db "INSERT INTO t VALUES (2)")
                 (sqlite-execute db "INSERT OR ROLLBACK INTO t VALUES (1)"))))])
    (check (sqlite-constraint-error? c)))
  (check (sqlite-autocommit? db))
  (check-equal? '(1) (values-in-t))
  (let ([c (guard (c [(sqlite-error? c) c])
             (sqlite-call-with-transaction db
               (lambda ()
                 (sqlite-call-with-transaction db
                   (lambda ()
                     (sqlite-execute db "INSERT INTO t VALUES (2)")
                     (sqlite-execute db "INSERT OR ROLLBACK INTO t VALUES (1)"))))))])
    (check (sqlite-constraint-error? c)))
  (check (sqlite-autocommit? db))
  (check-equal? '(1) (values-in-t)))

(test "a mode sets how the outer transaction begins"
  (for-each
    (lambda (mode)
      (clear!)
      (sqlite-call-with-transaction db (lambda () (sqlite-execute db "INSERT INTO t VALUES (1)")) mode)
      (check-equal? '(1) (values-in-t)))
    (list (sqlite-transaction-mode deferred) (sqlite-transaction-mode immediate)
          (sqlite-transaction-mode exclusive)))
  (check-raises assertion-violation? (sqlite-call-with-transaction db (lambda () 1) 'eventually))
  (check-raises assertion-violation?
    (sqlite-call-with-transaction db
      (lambda () (sqlite-call-with-transaction db (lambda () 1) (sqlite-transaction-mode immediate)))))
  (check (sqlite-autocommit? db)))

(test "a continuation that leaves the thunk leaves the transaction open"
  (clear!)
  (call/cc
    (lambda (k)
      (sqlite-call-with-transaction db
        (lambda ()
          (sqlite-execute db "INSERT INTO t VALUES (1)")
          (k 'left)))))
  (check (not (sqlite-autocommit? db)))
  (sqlite-rollback db)
  (check-equal? '() (values-in-t)))

(test "an engine that suspends the thunk does not end the transaction"
  (clear!)
  (let loop ([e (make-engine
                  (lambda ()
                    (sqlite-call-with-transaction db
                      (lambda ()
                        (do ([i 0 (fx+ i 1)]) ((fx= i 200)) (sqlite-execute db "INSERT INTO t VALUES (?)" i))
                        (sqlite-autocommit? db)))))]
             [suspensions 0])
    (e 50
       (lambda (ticks autocommit?)
         (check (> suspensions 0))
         (check (not autocommit?)))
       (lambda (e)
         (check (not (sqlite-autocommit? db)))
         (loop e (+ suspensions 1)))))
  (check (sqlite-autocommit? db))
  (check-equal? 200 (length (values-in-t))))

(test "begin, commit and rollback are there for a caller's own handling"
  (clear!)
  (sqlite-begin db (sqlite-transaction-mode immediate))
  (sqlite-execute db "INSERT INTO t VALUES (1)")
  (sqlite-rollback db)
  (sqlite-begin db)
  (sqlite-execute db "INSERT INTO t VALUES (2)")
  (sqlite-commit db)
  (check-equal? '(2) (values-in-t))
  (check-raises sqlite-error? (sqlite-commit db))
  (check-raises assertion-violation? (sqlite-begin db 'later)))

(test "a commit that fails rolls back and raises"
  (sqlite-execute-script db "
    PRAGMA foreign_keys = ON;
    CREATE TABLE parent(id INTEGER PRIMARY KEY);
    CREATE TABLE child(p REFERENCES parent(id) DEFERRABLE INITIALLY DEFERRED);")
  (check-raises (sqlite-error-with-code? 787)
    (sqlite-call-with-transaction db
      (lambda () (sqlite-execute db "INSERT INTO child VALUES (5)"))))
  (check (sqlite-autocommit? db))
  (check-equal? 0 (sqlite-value db "SELECT count(*) FROM child")))

(sqlite-close db)
