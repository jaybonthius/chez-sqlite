(import (chezscheme) (test) (sqlite) (support))

(define db (sqlite-open ":memory:"))
(sqlite-execute db "CREATE TABLE t(a)")

(test "the update hook sees each changed row"
  (let ([seen '()])
    (sqlite-set-update-hook! db
      (lambda (operation database table rowid) (set! seen (cons (list operation database table rowid) seen))))
    (sqlite-execute db "INSERT INTO t VALUES (1), (2)")
    (sqlite-execute db "UPDATE t SET a = 3 WHERE a = 1")
    (sqlite-execute db "DELETE FROM t WHERE a = 2")
    (check-equal? '((insert "main" "t" 1) (insert "main" "t" 2) (update "main" "t" 1) (delete "main" "t" 2))
      (reverse seen))
    (sqlite-set-update-hook! db #f)
    (sqlite-execute db "DELETE FROM t")
    (check-equal? 4 (length seen))))

(test "the commit hook is called at each commit, and returning #f turns it into a rollback"
  (let ([commits 0] [allow? #t])
    (sqlite-set-commit-hook! db (lambda () (set! commits (+ commits 1)) allow?))
    (sqlite-execute db "INSERT INTO t VALUES (1)")
    (sqlite-call-with-transaction db (lambda () (sqlite-execute db "INSERT INTO t VALUES (2)")))
    (check-equal? 2 commits)
    (set! allow? #f)
    (check-raises (sqlite-error-with-code? 531) (sqlite-execute db "INSERT INTO t VALUES (3)"))
    (check-equal? 2 (sqlite-value db "SELECT count(*) FROM t"))
    (sqlite-set-commit-hook! db #f)
    (sqlite-execute db "INSERT INTO t VALUES (3)")
    (check-equal? 3 commits)
    (sqlite-execute db "DELETE FROM t")))

(test "a commit hook that raises rolls back and its condition reaches the caller"
  (sqlite-set-commit-hook! db (lambda () (raise 'no-commit)))
  (check-raises (lambda (c) (eq? c 'no-commit)) (sqlite-execute db "INSERT INTO t VALUES (1)"))
  (check-equal? 0 (sqlite-value db "SELECT count(*) FROM t"))
  (check (sqlite-autocommit? db))
  (sqlite-set-commit-hook! db #f))

(test "the rollback hook is called at each rollback"
  (let ([rollbacks 0])
    (sqlite-set-rollback-hook! db (lambda () (set! rollbacks (+ rollbacks 1))))
    (sqlite-begin db)
    (sqlite-rollback db)
    (guard (c [(eq? c 'stop) #t])
      (sqlite-call-with-transaction db (lambda () (sqlite-execute db "INSERT INTO t VALUES (1)") (raise 'stop))))
    (check-equal? 2 rollbacks)
    (sqlite-set-rollback-hook! db #f)
    (sqlite-begin db)
    (sqlite-rollback db)
    (check-equal? 2 rollbacks)))

(test "a hook may not use its connection, and a raise in one reaches the caller"
  (sqlite-set-update-hook! db (lambda args (sqlite-value db "SELECT 1")))
  (check-raises assertion-violation? (sqlite-execute db "INSERT INTO t VALUES (1)"))
  (sqlite-set-update-hook! db (lambda args (sqlite-close db)))
  (check-raises assertion-violation? (sqlite-execute db "INSERT INTO t VALUES (1)"))
  (sqlite-set-update-hook! db (lambda args (raise 'update)))
  (check-raises (lambda (c) (eq? c 'update)) (sqlite-execute db "INSERT INTO t VALUES (1)"))
  (sqlite-set-update-hook! db #f)
  (sqlite-set-rollback-hook! db (lambda () (raise 'rollback)))
  (sqlite-begin db)
  (check-raises (lambda (c) (eq? c 'rollback)) (sqlite-rollback db))
  (check (sqlite-autocommit? db))
  (sqlite-set-rollback-hook! db #f)
  (check-equal? 1 (sqlite-value db "SELECT 1")))

(test "a hook is a procedure or #f"
  (check-raises assertion-violation? (sqlite-set-commit-hook! db 'hook))
  (check-raises assertion-violation? (sqlite-set-update-hook! db "hook")))

(sqlite-close db)
